open Grain_typed;
open Grain_middle_end;
open Mashtree;
open Linkedtree;
open Value_tags;
open Binaryen;
open Concatlist; /* NOTE: This import shadows (@) and introduces (@+) and (+@) */
open Grain_utils;
open Comp_utils;
open Comp_wasm_prim;

// Our compiler generates code that should never trap, so enabling this allows
// Binaryen to perform more aggressive optimizations
let _ = Binaryen.Settings.set_traps_never_happen(true);
// Grain does not permit external edits to GC objects or function references
// not directly exposed via imports or exports
let _ = Binaryen.Settings.set_closed_world(true);

let sources: ref(list((Expression.t, Grain_parsing.Location.t))) = ref([]);

let gensym_counter = ref(0);
let gensym_label = s => {
  gensym_counter := gensym_counter^ + 1;
  Printf.sprintf("%s.%d", s, gensym_counter^);
};
let reset_labels = () => gensym_counter := 0;

let data_segments: ref(list(Memory.segment)) = ref([]);
let push_data_segment = segment => {
  data_segments := [segment, ...data_segments^];
};
let construct_data_segment = (data: bytes, data_size: int, label: string) => {
  let stored_segment =
    List.find_opt(
      (s: Memory.segment) => {
        s.kind == Passive && Bytes.equal(s.data, data) && s.size == data_size
      },
      data_segments^,
    );
  switch (stored_segment) {
  | Some(segment) => segment.name
  | None =>
    let segment =
      Memory.{
        name: gensym_label(label),
        data,
        kind: Passive,
        size: data_size,
      };
    data_segments := [segment, ...data_segments^];
    segment.name;
  };
};
let reset_data_segments = () => data_segments := [];

let minimum_memory_pages = ref(1);
let reset_minimum_memory_pages = () => minimum_memory_pages := 1;

/* Number of swap variables to allocate */
let swap_slots_ptr = [|ref_any(), ref_any(), ref_any()|];
let swap_slots_i32 = [|Type.int32, Type.int32, Type.int32|];
let swap_slots_i64 = [|Type.int64|];
let swap_slots_f32 = [|Type.float32|];
let swap_slots_f64 = [|Type.float64|];
let swap_ptr_offset = 0;
let swap_i32_offset = Array.length(swap_slots_ptr);
let swap_i64_offset = swap_i32_offset + Array.length(swap_slots_i32);
let swap_f32_offset = swap_i64_offset + Array.length(swap_slots_i64);
let swap_f64_offset = swap_f32_offset + Array.length(swap_slots_f32);
let swap_slots =
  Array.concat([
    swap_slots_ptr,
    swap_slots_i32,
    swap_slots_i64,
    swap_slots_f32,
    swap_slots_f64,
  ]);

/* The Grain environment */
let heap_start_name =
  Ident.unique_name(Ident.create_persistent("heapStart"));
let heap_next_ptr_name =
  Ident.unique_name(Ident.create_persistent("heapNextPtr"));
let metadata_ptr_name =
  Ident.unique_name(Ident.create_persistent("metadataPtr"));

/* Exceptions */
let panic_with_exception_name =
  Ident.unique_name(Ident.create_persistent("panicWithException"));
let current_exn_name =
  Ident.unique_name(Ident.create_persistent("currentExn"));
let throw_exception_name =
  Ident.unique_name(Ident.create_persistent("throwException"));
let panic_uncaught_name =
  Ident.unique_name(Ident.create_persistent("panicUncaught"));
let active_tries_name =
  Ident.unique_name(Ident.create_persistent("activeTries"));

let predef_exn_names =
  List.map(
    Ident.name,
    Builtin_types.[
      ident_assertion_error,
      ident_index_out_of_bounds,
      ident_index_non_integer,
      ident_match_failure,
    ],
  );
let predef_exn_tag_names = List.map(predef_exn_tag_name, predef_exn_names);

/* Equality checking */
let equal_name = Ident.unique_name(Ident.create_persistent("equal"));

let init_codegen_env =
    (
      ~global_import_resolutions,
      ~func_import_resolutions,
      ~tag_import_resolutions,
      ~exceptions,
      wasm_mod,
      name,
    ) => {
  {
    name,
    dep_id: 0,
    func_debug_idx: 0,
    num_args: 0,
    num_closure_args: 0,
    stack_size: {
      stack_size_ref: 0,
      stack_size_i32: 0,
      stack_size_i64: 0,
      stack_size_f32: 0,
      stack_size_f64: 0,
    },
    backpatches: ref([]),
    foreign_import_resolutions: ref(StringSet.empty),
    global_import_resolutions,
    func_import_resolutions,
    tag_import_resolutions,
    exceptions,
    compilation_mode: Normal,
    types: Data_representations.build_core_data_representations(wasm_mod),
  };
};

// Generates the name for the linked symbol. Symbols are scoped using the
// dependency ID for that module.
let linked_name = (~env, id) => {
  Printf.sprintf("%s_%d", id, env.dep_id);
};

let rec resolve_global = (~env, name) => {
  switch (Hashtbl.find_opt(env.global_import_resolutions, name)) {
  | Some(resolution) => resolve_global(~env, resolution)
  | _ => name
  };
};

let rec resolve_func = (~env, name) => {
  switch (Hashtbl.find_opt(env.func_import_resolutions, name)) {
  | Some(resolution) => resolve_func(~env, resolution)
  | _ => name
  };
};

let rec resolve_tag = (~env, name) => {
  switch (Hashtbl.find_opt(env.tag_import_resolutions, name)) {
  | Some(resolution) => resolve_tag(~env, resolution)
  | _ => name
  };
};

let linked_tag = (~env, name) =>
  if (List.mem(name, predef_exn_tag_names)) {
    name;
  } else {
    resolve_tag(~env, linked_name(~env, name));
  };

let exception_id = (~env, tag_name) => {
  let tag = linked_tag(~env, tag_name);
  switch (Hashtbl.find_opt(env.exceptions.ids, tag)) {
  | Some(id) => id
  | None =>
    let id = Hashtbl.length(env.exceptions.ids);
    Hashtbl.add(env.exceptions.ids, tag, id);
    id;
  };
};

let reset = () => {
  reset_labels();
  reset_data_segments();
  reset_minimum_memory_pages();
};

let get_heap_start = wasm_mod =>
  Expression.Global_get.make(wasm_mod, heap_start_name, Type.int32);

let get_metadata_ptr = wasm_mod =>
  Expression.Global_get.make(wasm_mod, metadata_ptr_name, Type.int32);

let get_grain_imported_name = (mod_, name) => Ident.unique_name(name);

let call_panic_handler = (wasm_mod, env, args) => {
  switch (env.compilation_mode) {
  | Runtime => Expression.Unreachable.make(wasm_mod)
  | _ =>
    let args = [
      Expression.Global_get.make(
        wasm_mod,
        resolve_global(~env, panic_with_exception_name),
        ref_any(),
      ),
      ...args,
    ];
    Expression.Call.make(
      wasm_mod,
      resolve_func(~env, panic_with_exception_name),
      args,
      ref_any(),
    );
  };
};

let call_equal = (wasm_mod, env, args) =>
  Expression.Call.make(
    wasm_mod,
    resolve_func(~env, equal_name),
    [
      Expression.Global_get.make(
        wasm_mod,
        resolve_global(~env, equal_name),
        ref_any(),
      ),
      ...args,
    ],
    ref_any(),
  );

/** Untags the number */

let untag_number = (wasm_mod, value) =>
  Expression.Binary.make(
    wasm_mod,
    Op.shr_s_int32,
    Expression.I31.get(
      wasm_mod,
      Expression.Ref.cast(wasm_mod, value, ref_i31()),
      true,
    ),
    Expression.Const.make(wasm_mod, const_int32(1)),
  );

let tag_number = (wasm_mod, value) =>
  Expression.I31.make(
    wasm_mod,
    Expression.Binary.make(
      wasm_mod,
      Op.or_int32,
      Expression.Binary.make(
        wasm_mod,
        Op.shl_int32,
        value,
        Expression.Const.make(wasm_mod, const_int32(1)),
      ),
      Expression.Const.make(wasm_mod, const_int32(1)),
    ),
  );

let encode_bool = (wasm_mod, value) =>
  Expression.Select.make(
    wasm_mod,
    value,
    const_true(wasm_mod),
    const_false(wasm_mod),
  );

let decode_bool = (wasm_mod, value) =>
  Expression.Binary.make(
    wasm_mod,
    Op.shr_u_int32,
    Expression.I31.get(
      wasm_mod,
      Expression.Ref.cast(wasm_mod, value, ref_i31()),
      false,
    ),
    Expression.Const.make(wasm_mod, const_int32(30)),
  );

type bind_action =
  | BindGet
  | BindSet({value: Expression.t})
  | BindTee({value: Expression.t});

let compile_bind =
    (~action, wasm_mod: Module.t, env: codegen_env, b: binding): Expression.t => {
  let get_slot = (slot, typ) => {
    Expression.Local_get.make(wasm_mod, slot, typ);
  };
  let set_slot = (slot, arg) => {
    Expression.Local_set.make(wasm_mod, slot, arg);
  };
  let tee_slot = (slot, typ, arg) => {
    Expression.Local_tee.make(wasm_mod, slot, arg, typ);
  };
  switch (b) {
  | MArgBind(i, alloc) =>
    /* No adjustments are needed for argument bindings */
    let typ = wasm_type(alloc);
    let slot = Int32.to_int(i);
    switch (action) {
    | BindGet => get_slot(slot, typ)
    | BindSet({value}) => set_slot(slot, value)
    | BindTee({value}) => tee_slot(slot, typ, value)
    };
  | MClosureBind(i) =>
    /* Closure bindings need to be offset to account for arguments */
    let slot = env.num_args + Int32.to_int(i);
    switch (action) {
    | BindGet => get_slot(slot, ref_any())
    | BindSet({value}) => set_slot(slot, value)
    | BindTee({value}) => tee_slot(slot, ref_any(), value)
    };
  | MLocalBind(i, alloc) =>
    /* Local bindings need to be offset to account for arguments, closure arguments, and swap variables */
    let typ = wasm_type(alloc);
    let slot =
      switch (alloc) {
      | Types.GrainValue
      | Types.WasmValue(WasmRef) =>
        env.num_args
        + env.num_closure_args
        + Array.length(swap_slots)
        + Int32.to_int(i)
      | Types.WasmValue(WasmI32) =>
        env.num_args
        + env.num_closure_args
        + Array.length(swap_slots)
        + env.stack_size.stack_size_ref
        + Int32.to_int(i)
      | Types.WasmValue(WasmI64) =>
        env.num_args
        + env.num_closure_args
        + Array.length(swap_slots)
        + env.stack_size.stack_size_ref
        + env.stack_size.stack_size_i32
        + Int32.to_int(i)
      | Types.WasmValue(WasmF32) =>
        env.num_args
        + env.num_closure_args
        + Array.length(swap_slots)
        + env.stack_size.stack_size_ref
        + env.stack_size.stack_size_i32
        + env.stack_size.stack_size_i64
        + Int32.to_int(i)
      | Types.WasmValue(WasmF64) =>
        env.num_args
        + env.num_closure_args
        + Array.length(swap_slots)
        + env.stack_size.stack_size_ref
        + env.stack_size.stack_size_i32
        + env.stack_size.stack_size_i64
        + env.stack_size.stack_size_f32
        + Int32.to_int(i)
      };
    switch (action) {
    | BindGet => get_slot(slot, typ)
    | BindSet({value}) => set_slot(slot, value)
    | BindTee({value}) => tee_slot(slot, typ, value)
    };
  | MSwapBind(i, wasm_ty) =>
    /* Swap bindings need to be offset to account for arguments and closure arguments */
    let slot = env.num_args + env.num_closure_args + Int32.to_int(i);
    let typ = wasm_type(wasm_ty);
    switch (action) {
    | BindGet => get_slot(slot, typ)
    | BindSet({value}) => set_slot(slot, value)
    | BindTee({value}) => tee_slot(slot, typ, value)
    };
  | MGlobalBind(slot, wasm_ty) =>
    let slot = resolve_global(~env, linked_name(~env, slot));
    let typ = wasm_type(wasm_ty);
    switch (action) {
    | BindGet => Expression.Global_get.make(wasm_mod, slot, typ)
    | BindSet({value}) => Expression.Global_set.make(wasm_mod, slot, value)
    | BindTee({value}) =>
      Expression.Block.make(
        wasm_mod,
        Some(gensym_label("BindTee")),
        [
          Expression.Global_set.make(wasm_mod, slot, value),
          Expression.Global_get.make(wasm_mod, slot, typ),
        ],
      )
    };
  };
};

let swap_help = (~action, ~ty as typ=Types.GrainValue, wasm_mod, env, idx) =>
  switch (typ) {
  | Types.GrainValue
  | Types.WasmValue(WasmRef) =>
    if (idx >= Array.length(swap_slots_ptr)) {
      raise(Not_found);
    };
    compile_bind(
      ~action,
      wasm_mod,
      env,
      MSwapBind(Int32.of_int(idx + swap_ptr_offset), typ),
    );
  | Types.WasmValue(WasmI32) =>
    if (idx >= Array.length(swap_slots_i32)) {
      raise(Not_found);
    };
    compile_bind(
      ~action,
      wasm_mod,
      env,
      MSwapBind(Int32.of_int(idx + swap_i32_offset), typ),
    );
  | Types.WasmValue(WasmI64) =>
    if (idx >= Array.length(swap_slots_i64)) {
      raise(Not_found);
    };
    compile_bind(
      ~action,
      wasm_mod,
      env,
      MSwapBind(Int32.of_int(idx + swap_i64_offset), typ),
    );
  | Types.WasmValue(WasmF32) =>
    if (idx >= Array.length(swap_slots_f32)) {
      raise(Not_found);
    };
    compile_bind(
      ~action,
      wasm_mod,
      env,
      MSwapBind(Int32.of_int(idx + swap_f32_offset), typ),
    );
  | Types.WasmValue(WasmF64) =>
    if (idx >= Array.length(swap_slots_f64)) {
      raise(Not_found);
    };
    compile_bind(
      ~action,
      wasm_mod,
      env,
      MSwapBind(Int32.of_int(idx + swap_f64_offset), typ),
    );
  };

let get_swap = (~ty as typ=Types.GrainValue, wasm_mod, env, idx) =>
  swap_help(~action=BindGet, ~ty=typ, wasm_mod, env, idx);

let set_swap = (~ty as typ=Types.GrainValue, wasm_mod, env, idx, value) =>
  swap_help(~action=BindSet({value: value}), ~ty=typ, wasm_mod, env, idx);

let tee_swap = (~ty as typ=Types.GrainValue, wasm_mod, env, idx, value) =>
  swap_help(~action=BindTee({value: value}), ~ty=typ, wasm_mod, env, idx);

let imm = i => {
  immediate_desc: i,
  immediate_analyses: {
    last_usage: Unknown,
  },
};

let rec compile_imm = (wasm_mod, env: codegen_env, i: immediate): Expression.t =>
  switch (i.immediate_desc) {
  | MImmConst(c) => compile_const(wasm_mod, c)
  | MImmBinding(b) => compile_bind(~action=BindGet, wasm_mod, env, b)
  | MImmTrap => Expression.Unreachable.make(wasm_mod)
  };

let round_to_8 = n => Int.logand(n + 7, Int.lognot(7));

let allocate_adt = (wasm_mod, env, type_hash, ttag, vtag, elts) => {
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(ADTType)),
      ),
      Expression.Const.make(wasm_mod, const_int32(0)),
      Expression.Array.new_fixed(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_any),
        List.map(compile_imm(wasm_mod, env), elts),
      ),
      compile_imm(wasm_mod, env, type_hash),
      compile_imm(wasm_mod, env, ttag),
      compile_imm(wasm_mod, env, vtag),
    ]),
    Type.get_heap_type(env.types.grain_variant),
  );
};

let exception_id_imm = (~env, tag_name) =>
  imm(
    MImmConst(
      MConstSimpleNumber(Int32.of_int(exception_id(~env, tag_name))),
    ),
  );

let allocate_exception = (wasm_mod, env, tag_name, elts) => {
  let number = n => imm(MImmConst(MConstSimpleNumber(Int32.of_int(n))));
  allocate_adt(
    wasm_mod,
    env,
    number(Type_utils.exception_type_hash),
    number(Path.stamp(Builtin_types.path_exception)),
    exception_id_imm(~env, tag_name),
    elts,
  );
};

let get_current_exn = wasm_mod =>
  Expression.Ref.as_(
    wasm_mod,
    Op.ref_as_non_null,
    Expression.Global_get.make(wasm_mod, current_exn_name, ref_null_any()),
  );

let set_current_exn = (wasm_mod, exn) =>
  Expression.Global_set.make(wasm_mod, current_exn_name, exn);

let clear_current_exn = wasm_mod =>
  set_current_exn(wasm_mod, Expression.Ref.null(wasm_mod, Heap_type.any()));

let panic_with_exception = (wasm_mod, env, exn) =>
  Expression.Block.make(
    wasm_mod,
    None,
    [
      Expression.Drop.make(
        wasm_mod,
        call_panic_handler(wasm_mod, env, [exn]),
      ),
      Expression.Unreachable.make(wasm_mod),
    ],
  );

let get_active_tries = wasm_mod =>
  Expression.Global_get.make(wasm_mod, active_tries_name, Type.int32);

let set_active_tries = (wasm_mod, count) =>
  Expression.Global_set.make(wasm_mod, active_tries_name, count);

let restore_active_tries = (wasm_mod, env, saved_active_tries) =>
  switch (saved_active_tries) {
  | Some(saved) when env.exceptions.tracks_active_tries => [
      set_active_tries(
        wasm_mod,
        compile_bind(~action=BindGet, wasm_mod, env, saved),
      ),
    ]
  | _ => []
  };

// Just panic on throw if nothing can catch it, since unwinding loses the stack trace
let panic_if_unhandled = (wasm_mod, env, exn) =>
  if (env.exceptions.tracks_active_tries) {
    [
      Expression.If.make(
        wasm_mod,
        Expression.Unary.make(
          wasm_mod,
          Op.eq_z_int32,
          get_active_tries(wasm_mod),
        ),
        panic_with_exception(wasm_mod, env, exn()),
        Expression.Null.make(),
      ),
    ];
  } else {
    [];
  };

let throw_tag = (wasm_mod, env, tag_name, exn) =>
  if (env.exceptions.has_catch) {
    Expression.Block.make(
      wasm_mod,
      None,
      List.append(
        panic_if_unhandled(wasm_mod, env, exn),
        [
          set_current_exn(wasm_mod, exn()),
          Expression.Throw.make(wasm_mod, tag_name, []),
        ],
      ),
    );
  } else {
    panic_with_exception(wasm_mod, env, exn());
  };

let throw_exception = (wasm_mod, env, exn) =>
  if (env.exceptions.has_catch) {
    Expression.Block.make(
      wasm_mod,
      None,
      [
        Expression.Call.make(
          wasm_mod,
          throw_exception_name,
          [exn],
          Type.none,
        ),
        Expression.Unreachable.make(wasm_mod),
      ],
    );
  } else {
    panic_with_exception(wasm_mod, env, exn);
  };

let compile_throw_exception = (wasm_mod, env) => {
  let tags =
    Hashtbl.to_seq(env.exceptions.ids)
    |> Seq.map(((tag_name, id)) => (id, tag_name))
    |> List.of_seq
    |> List.sort(compare);
  let label = id => Printf.sprintf("throw_%d", id);
  let exn = () => Expression.Local_get.make(wasm_mod, 0, ref_any());
  let id =
    untag_number(
      wasm_mod,
      Expression.Struct.get(
        wasm_mod,
        5,
        Expression.Ref.cast(wasm_mod, exn(), env.types.grain_variant),
        env.types.grain_variant,
        false,
      ),
    );
  let labels = List.map(((id, _)) => label(id), tags);
  let unknown_label = "throw_unknown";
  let dispatch =
    Expression.Switch.make(
      wasm_mod,
      labels,
      unknown_label,
      id,
      Expression.Null.make(),
    );
  let throws =
    List.fold_left(
      (body, (id, tag_name)) =>
        [
          Expression.Block.make(wasm_mod, Some(label(id)), body),
          Expression.Throw.make(wasm_mod, tag_name, []),
        ],
      [dispatch],
      tags,
    );
  ignore @@
  Function.add_function(
    wasm_mod,
    throw_exception_name,
    ref_any(),
    Type.none,
    [||],
    Expression.Block.make(
      wasm_mod,
      None,
      List.append(
        panic_if_unhandled(wasm_mod, env, exn),
        [
          set_current_exn(wasm_mod, exn()),
          Expression.Block.make(wasm_mod, Some(unknown_label), throws),
          Expression.Unreachable.make(wasm_mod),
        ],
      ),
    ),
  );
};

let rethrow_host_exception = (wasm_mod, caught_exnref, handler) => {
  let host_label = gensym_label("host_exception");
  let has_current_exn =
    Expression.Ref.test(
      wasm_mod,
      Expression.Global_get.make(wasm_mod, current_exn_name, ref_null_any()),
      ref_any(),
    );
  Expression.Throw_ref.make(
    wasm_mod,
    Expression.Block.make(
      ~return_type=Type.exnref,
      wasm_mod,
      Some(host_label),
      [
        Expression.Drop.make(
          wasm_mod,
          Expression.Break.make(
            wasm_mod,
            host_label,
            Expression.Unary.make(wasm_mod, Op.eq_z_int32, has_current_exn),
            caught_exnref,
          ),
        ),
        ...handler,
      ],
    ),
  );
};

let runtime_error_exception =
  fun
  | Runtime_errors.MatchFailure => Builtin_types.ident_match_failure
  | Runtime_errors.IndexOutOfBounds => Builtin_types.ident_index_out_of_bounds
  | Runtime_errors.IndexNonInteger => Builtin_types.ident_index_non_integer;

let throw_runtime_error_name = err =>
  Ident.unique_name(
    Ident.create_persistent(
      "throw" ++ Ident.name(runtime_error_exception(err)),
    ),
  );

let compile_throw_runtime_error = (wasm_mod, env, err) => {
  let tag_name =
    predef_exn_tag_name(Ident.name(runtime_error_exception(err)));
  ignore @@
  Function.add_function(
    wasm_mod,
    throw_runtime_error_name(err),
    Type.none,
    Type.none,
    [||],
    throw_tag(wasm_mod, env, tag_name, () =>
      allocate_exception(wasm_mod, env, tag_name, [])
    ),
  );
};

let call_error_handler = (wasm_mod, env, err) =>
  switch (env.compilation_mode) {
  | Runtime => Expression.Unreachable.make(wasm_mod)
  | _ =>
    Expression.Block.make(
      wasm_mod,
      None,
      [
        Expression.Call.make(
          wasm_mod,
          throw_runtime_error_name(err),
          [],
          Type.none,
        ),
        Expression.Unreachable.make(wasm_mod),
      ],
    )
  };

let error_if_true = (wasm_mod, env, cond, err) =>
  Expression.If.make(
    wasm_mod,
    cond,
    Expression.Drop.make(wasm_mod, call_error_handler(wasm_mod, env, err)),
    Expression.Null.make(),
  );

let compile_tuple_op = (wasm_mod, env, tup_imm, op) => {
  let tup = () => compile_imm(wasm_mod, env, tup_imm);
  switch (op) {
  | MTupleGet(idx) =>
    let idx_int = Int32.to_int(idx);
    Expression.Array.get(
      wasm_mod,
      Expression.Struct.get(
        wasm_mod,
        2,
        Expression.Ref.cast(wasm_mod, tup(), env.types.grain_tuple),
        env.types.grain_tuple,
        false,
      ),
      Expression.Const.make(wasm_mod, const_int32(idx_int)),
      ref_any(),
      false,
    );
  | MTupleSet(idx, imm) =>
    let idx_int = Int32.to_int(idx);
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("MTupleSet")),
      [
        Expression.Array.set(
          wasm_mod,
          Expression.Struct.get(
            wasm_mod,
            2,
            Expression.Ref.cast(wasm_mod, tup(), env.types.grain_tuple),
            env.types.grain_tuple,
            false,
          ),
          Expression.Const.make(wasm_mod, const_int32(idx_int)),
          compile_imm(wasm_mod, env, imm),
        ),
        const_void(wasm_mod),
      ],
    );
  };
};

let compile_array_op = (wasm_mod, env, arr_imm, op) => {
  let get_swap = (~ty=?, n) => get_swap(~ty?, wasm_mod, env, n);
  let set_swap = (~ty=?, n) => set_swap(~ty?, wasm_mod, env, n);
  let array_type = env.types.array_mut_any;
  let get_underlying_array = () =>
    Expression.Struct.get(
      wasm_mod,
      2,
      Expression.Ref.cast(
        wasm_mod,
        compile_imm(wasm_mod, env, arr_imm),
        env.types.grain_array,
      ),
      env.types.grain_array,
      false,
    );
  let resolve_idx = idx_imm => {
    let get_idx = () => compile_imm(wasm_mod, env, idx_imm);
    // PRECONDITION: array is in swap slot 0
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("resolve_idx")),
      [
        /* Maximum array length in 32-bit mode is less than 2^30, so any heap-allocated int is out of bounds. */
        /* Check that the index is a simple int. */
        Expression.If.make(
          wasm_mod,
          Expression.Ref.test(wasm_mod, get_idx(), env.types.grain_value),
          Expression.Block.make(
            wasm_mod,
            Some(gensym_label("IndexNotSimpleInteger")),
            [
              Expression.Drop.make(
                wasm_mod,
                Expression.If.make(
                  wasm_mod,
                  Expression.Binary.make(
                    wasm_mod,
                    Op.or_int32,
                    Expression.Ref.test(
                      wasm_mod,
                      get_idx(),
                      env.types.grain_int64,
                    ),
                    Expression.Ref.test(
                      wasm_mod,
                      get_idx(),
                      env.types.grain_big_int,
                    ),
                  ),
                  call_error_handler(wasm_mod, env, IndexOutOfBounds),
                  call_error_handler(wasm_mod, env, IndexNonInteger),
                ),
              ),
            ],
          ),
          Expression.Null.make(),
        ),
        set_swap(
          ~ty=WasmValue(WasmI32),
          0,
          untag_number(wasm_mod, get_idx()),
        ),
        set_swap(
          ~ty=WasmValue(WasmI32),
          1,
          Expression.Array.len(
            wasm_mod,
            Expression.Ref.cast(wasm_mod, get_swap(0), array_type),
          ),
        ),
        /* Resolve a negative index */
        Expression.If.make(
          wasm_mod,
          Expression.Binary.make(
            wasm_mod,
            Op.lt_s_int32,
            get_swap(~ty=WasmValue(WasmI32), 0),
            Expression.Const.make(wasm_mod, const_int32(0)),
          ),
          set_swap(
            ~ty=WasmValue(WasmI32),
            0,
            Expression.Binary.make(
              wasm_mod,
              Op.add_int32,
              get_swap(~ty=WasmValue(WasmI32), 0),
              get_swap(~ty=WasmValue(WasmI32), 1),
            ),
          ),
          Expression.Null.make(),
        ),
        /*
         Check index not out of bounds
         */
        error_if_true(
          wasm_mod,
          env,
          Expression.Binary.make(
            wasm_mod,
            Op.le_u_int32,
            get_swap(~ty=WasmValue(WasmI32), 1),
            get_swap(~ty=WasmValue(WasmI32), 0),
          ),
          IndexOutOfBounds,
        ),
        get_swap(~ty=WasmValue(WasmI32), 0),
      ],
    );
  };
  switch (op) {
  | MArrayLength =>
    tag_number(
      wasm_mod,
      Expression.Array.len(wasm_mod, get_underlying_array()),
    )
  | MArrayGet(idx_imm) =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("MArrayGet")),
      [
        set_swap(0, get_underlying_array()),
        Expression.Array.get(
          wasm_mod,
          Expression.Ref.cast(wasm_mod, get_swap(0), array_type),
          resolve_idx(idx_imm),
          ref_any(),
          false,
        ),
      ],
    )
  | MArraySet(idx_imm, val_imm) =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("MArraySet")),
      [
        set_swap(0, get_underlying_array()),
        Expression.Array.set(
          wasm_mod,
          Expression.Ref.cast(wasm_mod, get_swap(0), array_type),
          resolve_idx(idx_imm),
          compile_imm(wasm_mod, env, val_imm),
        ),
        const_void(wasm_mod),
      ],
    )
  };
};

let compile_adt_op = (wasm_mod, env, adt_imm, op) => {
  let adt = compile_imm(wasm_mod, env, adt_imm);
  switch (op) {
  | MAdtGet(idx) =>
    let idx_int = Int32.to_int(idx);
    Expression.Array.get(
      wasm_mod,
      Expression.Struct.get(
        wasm_mod,
        2,
        Expression.Ref.cast(wasm_mod, adt, env.types.grain_variant),
        env.types.grain_variant,
        false,
      ),
      Expression.Const.make(wasm_mod, const_int32(idx_int)),
      ref_any(),
      false,
    );
  | MAdtGetTag =>
    Expression.Struct.get(
      wasm_mod,
      5,
      Expression.Ref.cast(wasm_mod, adt, env.types.grain_variant),
      env.types.grain_variant,
      false,
    )
  };
};

let compile_record_op = (wasm_mod, env, rec_imm, op) => {
  let record = () => compile_imm(wasm_mod, env, rec_imm);
  switch (op) {
  | MRecordGet(idx) =>
    let idx_int = Int32.to_int(idx);
    Expression.Array.get(
      wasm_mod,
      Expression.Struct.get(
        wasm_mod,
        2,
        Expression.Ref.cast(wasm_mod, record(), env.types.grain_record),
        env.types.grain_record,
        false,
      ),
      Expression.Const.make(wasm_mod, const_int32(idx_int)),
      ref_any(),
      false,
    );
  | MRecordSet(idx, arg_imm) =>
    let idx_int = Int32.to_int(idx);
    let arg = () => compile_imm(wasm_mod, env, arg_imm);
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("record_set")),
      [
        Expression.Array.set(
          wasm_mod,
          Expression.Struct.get(
            wasm_mod,
            2,
            Expression.Ref.cast(wasm_mod, record(), env.types.grain_record),
            env.types.grain_record,
            false,
          ),
          Expression.Const.make(wasm_mod, const_int32(idx_int)),
          arg(),
        ),
        const_void(wasm_mod),
      ],
    );
  };
};

let compile_box_op = (wasm_mod, env, box_imm, op) =>
  switch (op) {
  | MBoxUnbox =>
    compile_record_op(wasm_mod, env, box_imm, MRecordGet(Int32.zero))
  | MBoxUpdate(imm) =>
    compile_record_op(wasm_mod, env, box_imm, MRecordSet(Int32.zero, imm))
  };

let compile_closure_op = (wasm_mod, env, closure_imm, op) => {
  let closure = () => compile_imm(wasm_mod, env, closure_imm);
  switch (op) {
  | MClosureSetFuncRef(id, args, rets) =>
    let functype =
      build_func_type(
        Array.map(wasm_type, Array.of_list(args)),
        Type.create(Array.map(wasm_type, Array.of_list(rets))),
      );
    Expression.Struct.set(
      wasm_mod,
      3,
      Expression.Ref.cast(
        wasm_mod,
        closure(),
        Type.from_heap_type(env.types.grain_closure_full(functype), false),
      ),
      Expression.Ref.func(
        wasm_mod,
        resolve_func(~env, linked_name(~env, Ident.unique_name(id))),
        functype,
      ),
    );
  };
};

let buf_to_ints = (buf: Buffer.t): list(int64) => {
  let num_bytes = Buffer.length(buf);
  let num_ints = num_bytes / 8;
  let num_ints = num_bytes mod 8 == 0 ? num_ints : num_ints + 1;
  let total_bytes = num_ints * 8;

  let bytes = Buffer.to_bytes(buf);
  let bytes = Bytes.extend(bytes, 0, total_bytes - num_bytes);
  // Clear out those uninitialized bytes
  Bytes.fill(bytes, num_bytes, total_bytes - num_bytes, '\000');

  List.init(num_ints, i => {Bytes.get_int64_le(bytes, i * 8)});
};

let call_lambda =
    (~tail=false, ~known=?, wasm_mod, env, func, (argsty, retty), args) => {
  let compiled_func = () => compile_imm(wasm_mod, env, func);
  let compiled_args = List.map(compile_imm(wasm_mod, env), args);
  let retty = Type.create @@ Array.map(wasm_type, Array.of_list(retty));
  switch (known) {
  | Some(name) =>
    let name = resolve_func(~env, linked_name(~env, name));
    let instr =
      if (tail) {
        if (Config.no_tail_call^) {
          (
            (wasm_mod, name, args, retty) =>
              Expression.Return.make(
                wasm_mod,
                Expression.Call.make(wasm_mod, name, args, retty),
              )
          );
        } else {
          Expression.Call.make_return;
        };
      } else {
        Expression.Call.make;
      };
    let args = [compiled_func(), ...compiled_args];
    instr(wasm_mod, name, args, retty);
  | None =>
    let instr =
      if (tail) {
        if (Config.no_tail_call^) {
          (
            (wasm_mod, ptr, args, ty) =>
              Expression.Return.make(
                wasm_mod,
                Expression.Call_ref.make(wasm_mod, ptr, args, ty),
              )
          );
        } else {
          Expression.Call_ref.make_return;
        };
      } else {
        Expression.Call_ref.make;
      };
    let get_func_swap = () => get_swap(wasm_mod, env, 0);
    let args = [get_func_swap(), ...compiled_args];

    let functype =
      build_func_type(
        Array.map(wasm_type, Array.of_list([Types.GrainValue, ...argsty])),
        retty,
      );

    let closure_type =
      Type.from_heap_type(env.types.grain_closure_full(functype), false);
    let functype = Type.from_heap_type(functype, false);

    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("call_lambda")),
      [
        set_swap(wasm_mod, env, 0, compiled_func()),
        instr(
          wasm_mod,
          Expression.Ref.cast(
            wasm_mod,
            Expression.Struct.get(
              wasm_mod,
              3,
              Expression.Ref.cast(wasm_mod, get_func_swap(), closure_type),
              closure_type,
              false,
            ),
            functype,
          ),
          args,
          functype,
        ),
      ],
    );
  };
};

let allocate_byte_like_from_buffer = (wasm_mod, env, buf, tag, label) => {
  let grain_type =
    switch (tag) {
    | StringType => env.types.grain_string
    | BytesType => env.types.grain_bytes
    | _ => failwith("Non bytes-like type")
    };
  let array_mut_i8 = Type.get_heap_type(env.types.array_mut_i8);
  let data_size = Buffer.length(buf);
  let data =
    if (data_size == 0) {
      Expression.Array.new_(
        wasm_mod,
        array_mut_i8,
        Expression.Const.make(wasm_mod, const_int32(0)),
        Expression.Const.make(wasm_mod, const_int32(0)),
      );
    } else if (Config.bulk_memory^) {
      let segment_name =
        construct_data_segment(Buffer.to_bytes(buf), data_size, label);
      Expression.Array.new_data(
        wasm_mod,
        array_mut_i8,
        segment_name,
        Expression.Const.make(wasm_mod, const_int32(0)),
        Expression.Const.make(wasm_mod, const_int32(data_size)),
      );
    } else {
      let data =
        List.init(data_size, idx =>
          Expression.Const.make(
            wasm_mod,
            const_int32(Char.code(Buffer.nth(buf, idx))),
          )
        );
      Expression.Array.new_fixed(wasm_mod, array_mut_i8, data);
    };
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(tag)),
      ),
      data,
    ]),
    Type.get_heap_type(grain_type),
  );
};

let allocate_byte_like_uninitialized = (wasm_mod, env, size, tag) => {
  let grain_type =
    switch (tag) {
    | StringType => env.types.grain_string
    | BytesType => env.types.grain_bytes
    | _ => failwith("Non bytes-like type")
    };
  let array_mut_i8 = env.types.array_mut_i8;
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(tag)),
      ),
      Expression.Array.new_(
        wasm_mod,
        Type.get_heap_type(array_mut_i8),
        compile_imm(wasm_mod, env, size),
        Expression.Const.make(wasm_mod, const_int32(0)),
      ),
    ]),
    Type.get_heap_type(grain_type),
  );
};

let allocate_string = (wasm_mod, env, str) => {
  let buf = Buffer.create(80);
  Buffer.add_string(buf, str);
  allocate_byte_like_from_buffer(
    wasm_mod,
    env,
    buf,
    StringType,
    "allocate_string",
  );
};

let allocate_string_uninitialized = (wasm_mod, env, size) => {
  allocate_byte_like_uninitialized(wasm_mod, env, size, StringType);
};

let allocate_bytes = (wasm_mod, env, bytes) => {
  let buf = Buffer.create(80);
  Buffer.add_bytes(buf, bytes);
  allocate_byte_like_from_buffer(
    wasm_mod,
    env,
    buf,
    BytesType,
    "allocate_bytes",
  );
};

let allocate_bytes_uninitialized = (wasm_mod, env, size) => {
  allocate_byte_like_uninitialized(wasm_mod, env, size, BytesType);
};

type int_type =
  | Int8Type
  | Int16Type
  | Uint8Type
  | Uint16Type;

let allocate_closure =
    (
      wasm_mod,
      env,
      ~lambda=?,
      ~skip_patching=false,
      {func_id, arg_types, ret_types, variables} as closure_data,
    ) => {
  let num_free_vars = List.length(variables);
  let functype =
    build_func_type(
      Array.map(wasm_type, Array.of_list(arg_types)),
      Type.create(Array.map(wasm_type, Array.of_list(ret_types))),
    );
  let get_swap = () => get_swap(wasm_mod, env, 0);
  let funcref =
    switch (func_id) {
    | Some(id) =>
      Expression.Ref.func(
        wasm_mod,
        resolve_func(~env, linked_name(~env, Ident.unique_name(id))),
        functype,
      )
    | None => Expression.Ref.null(wasm_mod, functype)
    };
  let content =
    if (skip_patching) {
      let access_lambda = Option.value(~default=get_swap(), lambda);
      env.backpatches := [(access_lambda, closure_data), ...env.backpatches^];

      Expression.Array.new_(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_any),
        Expression.Const.make(wasm_mod, const_int32(num_free_vars)),
        const_ref_0(wasm_mod),
      );
    } else {
      Expression.Array.new_fixed(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_any),
        List.map(compile_imm(wasm_mod, env), variables),
      );
    };
  tee_swap(
    wasm_mod,
    env,
    0,
    Expression.Struct.new_(
      wasm_mod,
      Some([
        Expression.Const.make(
          wasm_mod,
          const_int32(tag_val_of_heap_tag_type(LambdaType)),
        ),
        Expression.Const.make(wasm_mod, const_int32(0)),
        content,
        funcref,
      ]),
      env.types.grain_closure_full(functype),
    ),
  );
};

let allocate_tuple = (wasm_mod, env, elts) => {
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(TupleType)),
      ),
      Expression.Const.make(wasm_mod, const_int32(0)),
      Expression.Array.new_fixed(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_any),
        List.map(compile_imm(wasm_mod, env), elts),
      ),
    ]),
    Type.get_heap_type(env.types.grain_tuple),
  );
};

let allocate_uninitialized_tuple = (wasm_mod, env, num_elts) => {
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(TupleType)),
      ),
      Expression.Const.make(wasm_mod, const_int32(0)),
      Expression.Array.new_(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_any),
        compile_imm(wasm_mod, env, num_elts),
        const_ref_0(wasm_mod),
      ),
    ]),
    Type.get_heap_type(env.types.grain_tuple),
  );
};

let allocate_uninitialized_wasm_array_any_ref =
    (wasm_mod, env, num_elts, initial_value) => {
  Expression.Array.new_(
    wasm_mod,
    Type.get_heap_type(env.types.array_mut_any),
    num_elts,
    initial_value,
  );
};

let allocate_uninitialized_array = (wasm_mod, env, num_elts, initial_value) => {
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(ArrayType)),
      ),
      Expression.Const.make(wasm_mod, const_int32(0)),
      allocate_uninitialized_wasm_array_any_ref(
        wasm_mod,
        env,
        num_elts,
        initial_value,
      ),
    ]),
    Type.get_heap_type(env.types.grain_array),
  );
};

let allocate_array = (wasm_mod, env, elts) => {
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(ArrayType)),
      ),
      Expression.Const.make(wasm_mod, const_int32(0)),
      Expression.Array.new_fixed(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_any),
        List.map(compile_imm(wasm_mod, env), elts),
      ),
    ]),
    Type.get_heap_type(env.types.grain_array),
  );
};

let allocate_record = (wasm_mod, env, type_hash, ttag, elts) => {
  let (_, elts) = List.split(elts);
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(RecordType)),
      ),
      Expression.Const.make(wasm_mod, const_int32(0)),
      Expression.Array.new_fixed(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_any),
        List.map(compile_imm(wasm_mod, env), elts),
      ),
      compile_imm(wasm_mod, env, type_hash),
      compile_imm(wasm_mod, env, ttag),
    ]),
    Type.get_heap_type(env.types.grain_record),
  );
};

let allocate_box = (wasm_mod, env, elt) => {
  let raw_type_hash =
    Int32.of_int(Linearize.get_type_hash(Builtin_types.decl_box));
  let type_hash = imm(MImmConst(MConstSimpleNumber(raw_type_hash)));
  let ty_id =
    imm(
      MImmConst(
        MConstSimpleNumber(
          Int32.of_int(Path.stamp(Builtin_types.path_box)),
        ),
      ),
    );
  allocate_record(
    wasm_mod,
    env,
    type_hash,
    ty_id,
    [(Builtin_types.ident_box_value, elt)],
  );
};

type alloc_alt_num_type =
  | Int32(Expression.t)
  | Float32(Expression.t)
  | Uint32(Expression.t)
  | Uint64(Expression.t);

let allocate_alt_num = (wasm_mod, env, num_value) => {
  let (tag, value, grain_type) =
    switch (num_value) {
    | Int32(int32) => (Int32Type, int32, env.types.grain_int32)
    | Float32(float32) => (Float32Type, float32, env.types.grain_float32)
    | Uint32(uint32) => (Uint32Type, uint32, env.types.grain_uint32)
    | Uint64(uint64) => (Uint64Type, uint64, env.types.grain_uint64)
    };
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(tag)),
      ),
      value,
    ]),
    Type.get_heap_type(grain_type),
  );
};

type alloc_number_type =
  | Int64(Expression.t)
  | Float64(Expression.t)
  | Rational(Expression.t, Expression.t)
  | BigInt(Expression.t, list(Expression.t));

let allocate_number = (wasm_mod, env, number) => {
  let (number_tag, values, grain_type) =
    switch (number) {
    | Int64(int64) => (BoxedInt64, [int64], env.types.grain_int64)
    | Float64(float64) => (BoxedFloat64, [float64], env.types.grain_float64)
    | Rational(numerator, denominator) => (
        BoxedRational,
        [numerator, denominator],
        env.types.grain_rational,
      )
    | BigInt(flags, limbs) => (
        BoxedBigInt,
        [
          flags,
          Expression.Array.new_fixed(
            wasm_mod,
            Type.get_heap_type(env.types.array_mut_i64),
            limbs,
          ),
        ],
        env.types.grain_big_int,
      )
    };

  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(BoxedNumberType)),
      ),
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_boxed_number_tag_type(number_tag)),
      ),
      ...values,
    ]),
    Type.get_heap_type(grain_type),
  );
};

let allocate_bigint_uninitialized = (wasm_mod, env, limbs) => {
  Expression.Struct.new_(
    wasm_mod,
    Some([
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_heap_tag_type(BoxedNumberType)),
      ),
      Expression.Const.make(
        wasm_mod,
        const_int32(tag_val_of_boxed_number_tag_type(BoxedBigInt)),
      ),
      Expression.Const.make(wasm_mod, const_int32(0)),
      Expression.Array.new_(
        wasm_mod,
        Type.get_heap_type(env.types.array_mut_i64),
        limbs,
        Expression.Const.make(wasm_mod, const_int64(0)),
      ),
    ]),
    Type.get_heap_type(env.types.grain_big_int),
  );
};

let allocate_float32 = (wasm_mod, env, i) => {
  allocate_alt_num(wasm_mod, env, Float32(i));
};

let allocate_float64 = (wasm_mod, env, i) => {
  allocate_number(wasm_mod, env, Float64(i));
};

let allocate_int32 = (wasm_mod, env, i) => {
  allocate_alt_num(wasm_mod, env, Int32(i));
};

let allocate_int64 = (wasm_mod, env, i) => {
  allocate_number(wasm_mod, env, Int64(i));
};

let allocate_rational = (wasm_mod, env, n, d) => {
  allocate_number(wasm_mod, env, Rational(n, d));
};

let allocate_big_int = (wasm_mod, env, n, d) => {
  allocate_number(wasm_mod, env, BigInt(n, d));
};

let allocate_uint32 = (wasm_mod, env, i) => {
  allocate_alt_num(wasm_mod, env, Uint32(i));
};

let allocate_uint64 = (wasm_mod, env, i) => {
  allocate_alt_num(wasm_mod, env, Uint64(i));
};

let tag_short_value = (wasm_mod, compiled_arg, tag) => {
  Expression.I31.make(
    wasm_mod,
    Expression.Binary.make(
      wasm_mod,
      Op.xor_int32,
      Expression.Binary.make(
        wasm_mod,
        Op.shl_int32,
        compiled_arg,
        Expression.Const.make(wasm_mod, const_int32(0x8)),
      ),
      Expression.Const.make(wasm_mod, const_int32(tag)),
    ),
  );
};

let compile_prim0 = (wasm_mod, env, p0): Expression.t => {
  switch (p0) {
  | WasmMemorySize =>
    Expression.Memory_size.make(wasm_mod, grain_memory, false)
  | Unreachable => Expression.Unreachable.make(wasm_mod)
  | HeapStart => get_heap_start(wasm_mod)
  | HeapTypeMetadata => get_metadata_ptr(wasm_mod)
  };
};

let compile_prim1 = (wasm_mod, env, p1, arg, loc): Expression.t => {
  let compiled_arg = compile_imm(wasm_mod, env, arg);
  switch (p1) {
  | AllocateTuple => allocate_uninitialized_tuple(wasm_mod, env, arg)
  | AllocateBytes => allocate_bytes_uninitialized(wasm_mod, env, arg)
  | AllocateString => allocate_string_uninitialized(wasm_mod, env, arg)
  | AllocateBigInt =>
    allocate_bigint_uninitialized(wasm_mod, env, compiled_arg)
  | NewInt32 => allocate_alt_num(wasm_mod, env, Int32(compiled_arg))
  | NewInt64 => allocate_number(wasm_mod, env, Int64(compiled_arg))
  | NewFloat32 => allocate_alt_num(wasm_mod, env, Float32(compiled_arg))
  | NewFloat64 => allocate_number(wasm_mod, env, Float64(compiled_arg))
  | NewUint32 => allocate_alt_num(wasm_mod, env, Uint32(compiled_arg))
  | NewUint64 => allocate_alt_num(wasm_mod, env, Uint64(compiled_arg))
  | LoadRecordTypeHash =>
    Expression.Struct.get(
      wasm_mod,
      3,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_record),
      env.types.grain_record,
      false,
    )
  | LoadVariantTypeHash =>
    Expression.Struct.get(
      wasm_mod,
      3,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_variant),
      env.types.grain_variant,
      false,
    )
  | LoadRecordTypeId =>
    Expression.Struct.get(
      wasm_mod,
      4,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_record),
      env.types.grain_record,
      false,
    )
  | LoadVariantTypeId =>
    Expression.Struct.get(
      wasm_mod,
      4,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_variant),
      env.types.grain_variant,
      false,
    )
  | LoadAdtVariant =>
    Expression.Struct.get(
      wasm_mod,
      5,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_variant),
      env.types.grain_variant,
      false,
    )
  | LoadValueTag =>
    Expression.Struct.get(
      wasm_mod,
      0,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_value),
      env.types.grain_value,
      false,
    )
  | LoadCycleMarker =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(
        wasm_mod,
        compiled_arg,
        env.types.grain_compound_value,
      ),
      env.types.grain_compound_value,
      false,
    )
  | StringSize =>
    Expression.Array.len(
      wasm_mod,
      Expression.Struct.get(
        wasm_mod,
        1,
        Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_string),
        env.types.grain_string,
        false,
      ),
    )
  | BytesSize =>
    Expression.Array.len(
      wasm_mod,
      Expression.Struct.get(
        wasm_mod,
        1,
        Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_bytes),
        env.types.grain_bytes,
        false,
      ),
    )
  | BigIntSize =>
    Expression.Array.len(
      wasm_mod,
      Expression.Struct.get(
        wasm_mod,
        3,
        Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_big_int),
        env.types.grain_big_int,
        false,
      ),
    )
  | BigIntFlags =>
    Expression.Struct.get(
      wasm_mod,
      2,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_big_int),
      env.types.grain_big_int,
      false,
    )
  | StringArrayRef =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_string),
      env.types.grain_string,
      false,
    )
  | BytesArrayRef =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_bytes),
      env.types.grain_bytes,
      false,
    )
  | CompoundValueArrayRef =>
    Expression.Struct.get(
      wasm_mod,
      2,
      Expression.Ref.cast(
        wasm_mod,
        compiled_arg,
        env.types.grain_compound_value,
      ),
      env.types.grain_compound_value,
      false,
    )
  | BigIntArrayRef =>
    Expression.Struct.get(
      wasm_mod,
      3,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_big_int),
      env.types.grain_big_int,
      false,
    )
  | TagSimpleNumber =>
    Expression.I31.make(
      wasm_mod,
      Expression.Binary.make(
        wasm_mod,
        Op.xor_int32,
        Expression.Binary.make(
          wasm_mod,
          Op.shl_int32,
          compiled_arg,
          Expression.Const.make(wasm_mod, const_int32(0x1)),
        ),
        Expression.Const.make(wasm_mod, const_int32(0x1)),
      ),
    )
  | UntagSimpleNumber =>
    Expression.Binary.make(
      wasm_mod,
      Op.shr_s_int32,
      Expression.I31.get(
        wasm_mod,
        Expression.Ref.cast(wasm_mod, compiled_arg, ref_i31()),
        true,
      ),
      Expression.Const.make(wasm_mod, const_int32(0x1)),
    )
  | TagChar => tag_short_value(wasm_mod, compiled_arg, 0b10)
  | TagInt8 => tag_short_value(wasm_mod, compiled_arg, 0b1010)
  | TagInt16 => tag_short_value(wasm_mod, compiled_arg, 0b10010)
  | TagUint8 => tag_short_value(wasm_mod, compiled_arg, 0b11010)
  | TagUint16 => tag_short_value(wasm_mod, compiled_arg, 0b100010)
  | UntagChar
  | UntagInt8
  | UntagInt16
  | UntagUint8
  | UntagUint16 =>
    Expression.Binary.make(
      wasm_mod,
      Op.shr_s_int32,
      Expression.I31.get(
        wasm_mod,
        Expression.Ref.cast(wasm_mod, compiled_arg, ref_i31()),
        true,
      ),
      Expression.Const.make(wasm_mod, const_int32(0x8)),
    )
  | BoxedNumberTag =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_number),
      env.types.grain_number,
      false,
    )
  | BoxedInt32Value =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_int32),
      env.types.grain_int32,
      false,
    )
  | BoxedUint32Value =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_uint32),
      env.types.grain_uint32,
      false,
    )
  | BoxedFloat32Value =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_float32),
      env.types.grain_float32,
      false,
    )
  | BoxedInt64Value =>
    Expression.Struct.get(
      wasm_mod,
      2,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_int64),
      env.types.grain_int64,
      false,
    )
  | BoxedUint64Value =>
    Expression.Struct.get(
      wasm_mod,
      1,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_uint64),
      env.types.grain_uint64,
      false,
    )
  | BoxedFloat64Value =>
    Expression.Struct.get(
      wasm_mod,
      2,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_float64),
      env.types.grain_float64,
      false,
    )
  | BoxedRationalNumerator =>
    Expression.Struct.get(
      wasm_mod,
      2,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_rational),
      env.types.grain_rational,
      false,
    )
  | BoxedRationalDenominator =>
    Expression.Struct.get(
      wasm_mod,
      3,
      Expression.Ref.cast(wasm_mod, compiled_arg, env.types.grain_rational),
      env.types.grain_rational,
      false,
    )
  | IsRefI31 =>
    encode_bool(
      wasm_mod,
      Expression.Ref.test(wasm_mod, compiled_arg, ref_i31()),
    )
  | IsGrainHeapValue =>
    encode_bool(
      wasm_mod,
      Expression.Ref.test(wasm_mod, compiled_arg, env.types.grain_value),
    )
  | I31Get({signed}) =>
    Expression.I31.get(
      wasm_mod,
      Expression.Ref.cast(wasm_mod, compiled_arg, ref_i31()),
      signed,
    )
  | I31Make => Expression.I31.make(wasm_mod, compiled_arg)
  | Not =>
    /* Flip the second bit */
    Expression.I31.make(
      wasm_mod,
      Expression.Binary.make(
        wasm_mod,
        Op.xor_int32,
        Expression.I31.get(
          wasm_mod,
          Expression.Ref.cast(wasm_mod, compiled_arg, ref_i31()),
          false,
        ),
        Expression.Const.make(wasm_mod, const_int32(0x40000000)),
      ),
    )
  | Ignore =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("Ignore")),
      [Expression.Drop.make(wasm_mod, compiled_arg), const_void(wasm_mod)],
    )
  | ArrayLength => compile_array_op(wasm_mod, env, arg, MArrayLength)
  | Throw => throw_exception(wasm_mod, env, compiled_arg)
  | Magic => failwith("Unreachable case; should never get here: Magic")
  | Assert => failwith("Unreachable case; should never get here: Assert")
  | BuiltinId =>
    failwith("Unreachable case; should never get here: BuiltinId")
  | Box => failwith("Unreachable case; should never get here: Box")
  | Unbox => failwith("Unreachable case; should never get here: Unbox")
  | BoxBind => failwith("Unreachable case; should never get here: BoxBind")
  | UnboxBind =>
    failwith("Unreachable case; should never get here: UnboxBind")
  | WasmFromGrain =>
    // no-op
    compile_imm(wasm_mod, env, arg)
  | WasmToGrain => compiled_arg // no-op
  | WasmMemoryGrow =>
    Expression.Memory_grow.make(wasm_mod, compiled_arg, grain_memory, false)
  | WasmUnaryI32({wasm_op, ret_type})
  | WasmUnaryI64({wasm_op, ret_type})
  | WasmUnaryF32({wasm_op, ret_type})
  | WasmUnaryF64({wasm_op, ret_type}) =>
    compile_wasm_prim1(wasm_mod, env, wasm_op, ret_type, compiled_arg)
  | WasmRefArrayLen =>
    Expression.Array.len(
      wasm_mod,
      Expression.Ref.cast(
        wasm_mod,
        compile_imm(wasm_mod, env, arg),
        Type.from_heap_type(Heap_type.array(), false),
      ),
    )
  };
};

let compile_wasm_load =
    (~sz=?, ~ty=?, ~signed=?, wasm_mod, compiled_arg1, compiled_arg2, offset) => {
  switch (offset.immediate_desc) {
  | MImmConst(MConstWasmI32(offset)) =>
    load(
      ~sz?,
      ~ty?,
      ~signed?,
      ~offset=Int32.to_int(offset),
      wasm_mod,
      compiled_arg1(),
    )
  | _ =>
    load(
      ~sz?,
      ~ty?,
      ~signed?,
      wasm_mod,
      Expression.Binary.make(
        wasm_mod,
        Op.add_int32,
        compiled_arg1(),
        compiled_arg2(),
      ),
    )
  };
};

let compile_wasm_store = (~sz=?, ~ty=?, wasm_mod, env, args) => {
  switch (List.nth(args, 2).immediate_desc) {
  | MImmConst(MConstWasmI32(offset)) =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("wasm_prim_store")),
      [
        store(
          ~sz?,
          ~ty?,
          ~offset=Int32.to_int(offset),
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 0)),
          compile_imm(wasm_mod, env, List.nth(args, 1)),
        ),
        const_void(wasm_mod),
      ],
    )

  | _ =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("wasm_prim_store")),
      [
        store(
          ~sz?,
          ~ty?,
          wasm_mod,
          Expression.Binary.make(
            wasm_mod,
            Op.add_int32,
            compile_imm(wasm_mod, env, List.nth(args, 0)),
            compile_imm(wasm_mod, env, List.nth(args, 2)),
          ),
          compile_imm(wasm_mod, env, List.nth(args, 1)),
        ),
        const_void(wasm_mod),
      ],
    )
  };
};

let compile_prim2 = (wasm_mod, env: codegen_env, p2, arg1, arg2): Expression.t => {
  let compiled_arg1 = () => compile_imm(wasm_mod, env, arg1);
  let compiled_arg2 = () => compile_imm(wasm_mod, env, arg2);

  switch (p2) {
  | And =>
    Expression.I31.make(
      wasm_mod,
      Expression.Binary.make(
        wasm_mod,
        Op.and_int32,
        Expression.I31.get(
          wasm_mod,
          Expression.Ref.cast(wasm_mod, compiled_arg1(), ref_i31()),
          false,
        ),
        Expression.I31.get(
          wasm_mod,
          Expression.Ref.cast(wasm_mod, compiled_arg2(), ref_i31()),
          false,
        ),
      ),
    )
  | Or =>
    Expression.I31.make(
      wasm_mod,
      Expression.Binary.make(
        wasm_mod,
        Op.or_int32,
        Expression.I31.get(
          wasm_mod,
          Expression.Ref.cast(wasm_mod, compiled_arg1(), ref_i31()),
          false,
        ),
        Expression.I31.get(
          wasm_mod,
          Expression.Ref.cast(wasm_mod, compiled_arg2(), ref_i31()),
          false,
        ),
      ),
    )
  | Eq => call_equal(wasm_mod, env, [compiled_arg1(), compiled_arg2()])
  | Is =>
    // Physical equality check
    encode_bool(
      wasm_mod,
      Expression.Ref.eq(
        wasm_mod,
        Expression.Ref.cast(
          wasm_mod,
          compiled_arg1(),
          Type.from_heap_type(Heap_type.eq(), false),
        ),
        Expression.Ref.cast(
          wasm_mod,
          compiled_arg2(),
          Type.from_heap_type(Heap_type.eq(), false),
        ),
      ),
    )
  | AllocateArray =>
    allocate_uninitialized_array(
      wasm_mod,
      env,
      compiled_arg1(),
      compiled_arg2(),
    )
  | AllocateWasmArrayAnyRef =>
    allocate_uninitialized_wasm_array_any_ref(
      wasm_mod,
      env,
      compiled_arg1(),
      compiled_arg2(),
    )
  | NewRational =>
    allocate_number(
      wasm_mod,
      env,
      Rational(compiled_arg1(), compiled_arg2()),
    )
  | StoreCycleMarker =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("store_cycle_marker")),
      [
        Expression.Struct.set(
          wasm_mod,
          1,
          Expression.Ref.cast(
            wasm_mod,
            compiled_arg1(),
            env.types.grain_compound_value,
          ),
          compiled_arg2(),
        ),
        const_void(wasm_mod),
      ],
    )
  | BigIntSetFlags =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("bigint_set_flags")),
      [
        Expression.Struct.set(
          wasm_mod,
          2,
          Expression.Ref.cast(
            wasm_mod,
            compiled_arg1(),
            env.types.grain_big_int,
          ),
          compiled_arg2(),
        ),
        const_void(wasm_mod),
      ],
    )
  | WasmLoadI32({sz, signed}) =>
    compile_wasm_load(
      ~sz,
      ~ty=Type.int32,
      ~signed,
      wasm_mod,
      compiled_arg1,
      compiled_arg2,
      arg2,
    )
  | WasmLoadI64({sz, signed}) =>
    compile_wasm_load(
      ~sz,
      ~ty=Type.int64,
      ~signed,
      wasm_mod,
      compiled_arg1,
      compiled_arg2,
      arg2,
    )
  | WasmLoadF32 =>
    compile_wasm_load(
      ~ty=Type.float32,
      wasm_mod,
      compiled_arg1,
      compiled_arg2,
      arg2,
    )
  | WasmLoadF64 =>
    compile_wasm_load(
      ~ty=Type.float64,
      wasm_mod,
      compiled_arg1,
      compiled_arg2,
      arg2,
    )
  | WasmBinaryI32({wasm_op, ret_type})
  | WasmBinaryI64({wasm_op, ret_type})
  | WasmBinaryF32({wasm_op, ret_type})
  | WasmBinaryF64({wasm_op, ret_type}) =>
    compile_wasm_prim2(
      wasm_mod,
      env,
      wasm_op,
      ret_type,
      compiled_arg1(),
      compiled_arg2(),
    )
  | WasmRefArrayGet({array_type, signed}) =>
    let array_type = get_array_type(~env, array_type);
    Expression.Array.get(
      wasm_mod,
      Expression.Ref.cast(wasm_mod, compiled_arg1(), array_type),
      compiled_arg2(),
      array_type,
      signed,
    );
  };
};

let compile_primn = (wasm_mod, env: codegen_env, p, args): Expression.t => {
  switch (p) {
  | WasmStoreI32({sz}) =>
    compile_wasm_store(~sz, ~ty=Type.int32, wasm_mod, env, args)
  | WasmStoreI64({sz}) =>
    compile_wasm_store(~sz, ~ty=Type.int64, wasm_mod, env, args)
  | WasmStoreF32 => compile_wasm_store(~ty=Type.float32, wasm_mod, env, args)
  | WasmStoreF64 => compile_wasm_store(~ty=Type.float64, wasm_mod, env, args)
  | WasmMemoryCopy =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("memory_copy")),
      [
        Expression.Memory_copy.make(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 0)),
          compile_imm(wasm_mod, env, List.nth(args, 1)),
          compile_imm(wasm_mod, env, List.nth(args, 2)),
          grain_memory,
          grain_memory,
        ),
        const_void(wasm_mod),
      ],
    )
  | WasmMemoryFill =>
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("memory_fill")),
      [
        Expression.Memory_fill.make(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 0)),
          compile_imm(wasm_mod, env, List.nth(args, 1)),
          compile_imm(wasm_mod, env, List.nth(args, 2)),
          grain_memory,
        ),
        const_void(wasm_mod),
      ],
    )
  | WasmRefArraySet({array_type}) =>
    let array_type = get_array_type(~env, array_type);
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("ref_array_i8_set")),
      [
        Expression.Array.set(
          wasm_mod,
          Expression.Ref.cast(
            wasm_mod,
            compile_imm(wasm_mod, env, List.nth(args, 0)),
            array_type,
          ),
          compile_imm(wasm_mod, env, List.nth(args, 1)),
          compile_imm(wasm_mod, env, List.nth(args, 2)),
        ),
        const_void(wasm_mod),
      ],
    );
  | WasmRefArrayCopy({array_type}) =>
    let array_type = get_array_type(~env, array_type);
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("ref_array_copy")),
      [
        Expression.Array.copy(
          wasm_mod,
          Expression.Ref.cast(
            wasm_mod,
            compile_imm(wasm_mod, env, List.nth(args, 0)),
            array_type,
          ),
          compile_imm(wasm_mod, env, List.nth(args, 1)),
          Expression.Ref.cast(
            wasm_mod,
            compile_imm(wasm_mod, env, List.nth(args, 2)),
            array_type,
          ),
          compile_imm(wasm_mod, env, List.nth(args, 3)),
          compile_imm(wasm_mod, env, List.nth(args, 4)),
        ),
        const_void(wasm_mod),
      ],
    );
  | WasmRefArrayFill({array_type}) =>
    let array_type = get_array_type(~env, array_type);
    Expression.Block.make(
      wasm_mod,
      Some(gensym_label("ref_array_fill")),
      [
        Expression.Array.fill(
          wasm_mod,
          Expression.Ref.cast(
            wasm_mod,
            compile_imm(wasm_mod, env, List.nth(args, 0)),
            array_type,
          ),
          compile_imm(wasm_mod, env, List.nth(args, 1)), // offset
          compile_imm(wasm_mod, env, List.nth(args, 2)), // value
          compile_imm(wasm_mod, env, List.nth(args, 3)) // size
        ),
        const_void(wasm_mod),
      ],
    );
  | AllocateAdt =>
    let array_type = env.types.array_mut_any;
    Expression.Struct.new_(
      wasm_mod,
      Some([
        Expression.Const.make(
          wasm_mod,
          const_int32(tag_val_of_heap_tag_type(ADTType)),
        ),
        Expression.Const.make(wasm_mod, const_int32(0)),
        Expression.Ref.cast(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 0)),
          array_type,
        ),
        Expression.Ref.cast(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 1)),
          ref_i31(),
        ),
        Expression.Ref.cast(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 2)),
          ref_i31(),
        ),
        Expression.Ref.cast(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 3)),
          ref_i31(),
        ),
      ]),
      Type.get_heap_type(env.types.grain_variant),
    );
  | AllocateRecord =>
    let array_type = env.types.array_mut_any;
    Expression.Struct.new_(
      wasm_mod,
      Some([
        Expression.Const.make(
          wasm_mod,
          const_int32(tag_val_of_heap_tag_type(RecordType)),
        ),
        Expression.Const.make(wasm_mod, const_int32(0)),
        Expression.Ref.cast(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 0)),
          array_type,
        ),
        Expression.Ref.cast(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 1)),
          ref_i31(),
        ),
        Expression.Ref.cast(
          wasm_mod,
          compile_imm(wasm_mod, env, List.nth(args, 2)),
          ref_i31(),
        ),
      ]),
      Type.get_heap_type(env.types.grain_record),
    );
  };
};

let compile_allocation = (wasm_mod, env, alloc_type) =>
  switch (alloc_type) {
  | MClosure(cdata) => allocate_closure(wasm_mod, env, cdata)
  | MTuple(elts) => allocate_tuple(wasm_mod, env, elts)
  | MBox(elt) => allocate_box(wasm_mod, env, elt)
  | MArray(elts) => allocate_array(wasm_mod, env, elts)
  | MRecord(type_hash, ttag, elts) =>
    allocate_record(wasm_mod, env, type_hash, ttag, elts)
  | MBytes(bytes) => allocate_bytes(wasm_mod, env, bytes)
  | MString(str) => allocate_string(wasm_mod, env, str)
  | MADT(type_hash, ttag, vtag, elts) =>
    allocate_adt(wasm_mod, env, type_hash, ttag, vtag, elts)
  | MException(tag_name, elts) =>
    allocate_exception(wasm_mod, env, tag_name, elts)
  | MInt32(i) =>
    allocate_int32(
      wasm_mod,
      env,
      Expression.Const.make(wasm_mod, Literal.int32(i)),
    )
  | MInt64(i) =>
    allocate_int64(
      wasm_mod,
      env,
      Expression.Const.make(wasm_mod, Literal.int64(i)),
    )
  | MUint32(i) =>
    allocate_uint32(
      wasm_mod,
      env,
      Expression.Const.make(wasm_mod, Literal.int32(i)),
    )
  | MUint64(i) =>
    allocate_uint64(
      wasm_mod,
      env,
      Expression.Const.make(wasm_mod, Literal.int64(i)),
    )
  | MFloat32(i) =>
    allocate_float32(
      wasm_mod,
      env,
      Expression.Const.make(
        wasm_mod,
        Literal.float32(Int64.float_of_bits(i)),
      ),
    )
  | MFloat64(i) =>
    allocate_float64(
      wasm_mod,
      env,
      Expression.Const.make(
        wasm_mod,
        Literal.float64(Int64.float_of_bits(i)),
      ),
    )
  | MBigInt({flags, limbs}) =>
    allocate_big_int(
      wasm_mod,
      env,
      Expression.Const.make(
        wasm_mod,
        Literal.int32(Bigint_flags.all_to_int32(flags)),
      ),
      List.map(
        n => Expression.Const.make(wasm_mod, Literal.int64(n)),
        Array.to_list(limbs),
      ),
    )
  | MRational({
      numerator_flags,
      numerator_limbs,
      denominator_flags,
      denominator_limbs,
    }) =>
    let numerator =
      allocate_big_int(
        wasm_mod,
        env,
        Expression.Const.make(
          wasm_mod,
          Literal.int32(Bigint_flags.all_to_int32(numerator_flags)),
        ),
        List.map(
          n => Expression.Const.make(wasm_mod, Literal.int64(n)),
          Array.to_list(numerator_limbs),
        ),
      );
    let denominator =
      allocate_big_int(
        wasm_mod,
        env,
        Expression.Const.make(
          wasm_mod,
          Literal.int32(Bigint_flags.all_to_int32(denominator_flags)),
        ),
        List.map(
          n => Expression.Const.make(wasm_mod, Literal.int64(n)),
          Array.to_list(denominator_limbs),
        ),
      );
    allocate_rational(wasm_mod, env, numerator, denominator);
  };

let collect_backpatches = (env, f) => {
  let nested_backpatches = ref([]);
  let res =
    f({
      ...env,
      backpatches: nested_backpatches,
    });
  (res, nested_backpatches^);
};

let do_backpatches = (wasm_mod, env, backpatches) => {
  let do_backpatch = ((lam, {variables})) => {
    let get_swap = () => get_swap(wasm_mod, env, 0);
    let set_swap = set_swap(wasm_mod, env, 0);
    let preamble = set_swap(lam);
    let backpatch_var = (idx, var) =>
      Expression.Array.set(
        wasm_mod,
        Expression.Struct.get(
          wasm_mod,
          2,
          Expression.Ref.cast(wasm_mod, get_swap(), env.types.grain_closure),
          env.types.grain_closure,
          false,
        ),
        Expression.Const.make(wasm_mod, const_int32(idx)),
        compile_imm(wasm_mod, env, var),
      );
    [preamble, ...List.mapi(backpatch_var, variables)];
  };
  Expression.Block.make(
    wasm_mod,
    Some(gensym_label("do_backpatches")),
    List.concat @@ List.map(do_backpatch, backpatches),
  );
};

let current_function = ref(None);
let get_current_function = () => {
  switch (current_function^) {
  | Some(func) => func
  | None => failwith("No current function set")
  };
};
let set_current_function = func => current_function := Some(func);
let loop_stack = ref([]: list((string, string)));

let expression_of_instrs = (wasm_mod, instrs) => {
  switch (instrs) {
  | [instr] => instr
  | _ => Expression.Block.make(wasm_mod, None, instrs)
  };
};

let rec compile_store = (wasm_mod, env, binds) => {
  let process_binds = env => {
    let process_bind = ((b, instr), acc) => {
      let store_bind = value =>
        compile_bind(~action=BindSet({value: value}), wasm_mod, env, b);
      let compiled_instrs =
        switch (instr.instr_desc) {
        // special logic here for letrec
        | MAllocate(MClosure(cdata)) =>
          let get_bind = compile_bind(~action=BindGet, wasm_mod, env, b);
          [
            allocate_closure(
              wasm_mod,
              env,
              ~lambda=get_bind,
              ~skip_patching=true,
              cdata,
            ),
          ];
        | _ => compile_instr(wasm_mod, env, instr)
        };
      [store_bind(expression_of_instrs(wasm_mod, compiled_instrs)), ...acc];
    };
    List.fold_right(process_bind, binds, []);
  };
  let (instrs, backpatches) = collect_backpatches(env, process_binds);
  List.append(instrs, [do_backpatches(wasm_mod, env, backpatches)]);
}

and compile_set = (wasm_mod, env, b, i) => {
  Expression.Block.make(
    wasm_mod,
    Some(gensym_label("compile_set")),
    [
      compile_bind(
        ~action=
          BindSet({
            value:
              expression_of_instrs(
                wasm_mod,
                compile_instr(wasm_mod, env, i),
              ),
          }),
        wasm_mod,
        env,
        b,
      ),
      const_void(wasm_mod),
    ],
  );
}

and compile_switch = (wasm_mod, env, arg, branches, default, ty) => {
  /* Constructs the jump table. Assumes that branch 0 is the default */
  let switch_label = gensym_label("switch");
  let outer_label = switch_label ++ "_outer";
  let default_label = switch_label ++ "_default";
  let switch_ty = wasm_type(ty);
  let create_table = stack => {
    let label_blocks =
      stack |> List.sort(((l1, _), (l2, _)) => compare(l1, l2));
    let matching = (i, (lbl, name)) => lbl == i;
    let get_slot = i =>
      switch (List.find_opt(matching(i), label_blocks)) {
      | None => default_label
      | Some((_, b)) => b
      };
    List.init(List.length(stack) + 1, get_slot);
  };
  let rec process_branches = (count, stack, bs) => {
    let branch_name = Printf.sprintf("%s_branch_%d", switch_label, count);
    let target_branch_name =
      Printf.sprintf("%s_branch_%d", switch_label, count + 1);
    switch (bs) {
    | [] =>
      let inner_block_body =
        Expression.Switch.make(
          wasm_mod,
          create_table(stack),
          default_label,
          untag_number(wasm_mod, compile_imm(wasm_mod, env, arg)),
          // This default value is never used, but is necessary to make the wasm types work out
          default_value(wasm_mod, ty),
        );
      let default_block_body =
        compile_block(~return_type=switch_ty, wasm_mod, env, default);
      Expression.Block.make(
        ~return_type=switch_ty,
        wasm_mod,
        Some(branch_name),
        [
          Expression.Drop.make(wasm_mod) @@
          Expression.Block.make(
            ~return_type=switch_ty,
            wasm_mod,
            Some(default_label),
            [inner_block_body],
          ),
          Expression.Break.make(
            wasm_mod,
            outer_label,
            Expression.Null.make(),
            default_block_body,
          ),
        ],
      );
    | [(lbl, hd), ...tl] =>
      Expression.Block.make(
        ~return_type=switch_ty,
        wasm_mod,
        Some(branch_name),
        [
          Expression.Drop.make(
            wasm_mod,
            process_branches(
              count + 1,
              [(Int32.to_int(lbl), target_branch_name), ...stack],
              tl,
            ),
          ),
          Expression.Break.make(
            wasm_mod,
            outer_label,
            Expression.Null.make(),
            compile_block(wasm_mod, env, hd),
          ),
        ],
      )
    };
  };
  Expression.Block.make(
    ~return_type=switch_ty,
    wasm_mod,
    Some(outer_label),
    [process_branches(0, [], branches)],
  );
}
and compile_block = (~return_type=?, wasm_mod, env, block) => {
  let compiled_instrs =
    List.map(
      ({instr_loc, _} as raw) =>
        (compile_instr(wasm_mod, env, raw), instr_loc),
      block,
    );
  if (Config.source_map^) {
    sources :=
      List.fold_left(
        (sources, (compiled, loc)) =>
          List.fold_left(
            (sources, expr) => [(expr, loc), ...sources],
            sources,
            compiled,
          ),
        sources^,
        compiled_instrs,
      );
  };
  Expression.Block.make(
    ~return_type?,
    wasm_mod,
    Some(gensym_label("compile_block")),
    List.concat_map(fst, compiled_instrs),
  );
}
and compile_instr = (wasm_mod, env, instr) => {
  let exp = expression_of_instrs(wasm_mod);
  switch (instr.instr_desc) {
  | MDrop(arg) => [
      Expression.Drop.make(
        wasm_mod,
        exp(compile_instr(wasm_mod, env, arg)),
      ),
    ]
  | MImmediate(imm) => [compile_imm(wasm_mod, env, imm)]
  | MAllocate(alloc) => [compile_allocation(wasm_mod, env, alloc)]
  | MTupleOp(tuple_op, tup) => [
      compile_tuple_op(wasm_mod, env, tup, tuple_op),
    ]
  | MBoxOp(box_op, box) => [compile_box_op(wasm_mod, env, box, box_op)]
  | MArrayOp(array_op, ret) => [
      compile_array_op(wasm_mod, env, ret, array_op),
    ]
  | MAdtOp(adt_op, adt) => [compile_adt_op(wasm_mod, env, adt, adt_op)]
  | MRecordOp(record_op, record) => [
      compile_record_op(wasm_mod, env, record, record_op),
    ]
  | MClosureOp(closure_op, closure) => [
      compile_closure_op(wasm_mod, env, closure, closure_op),
    ]
  | MPrim0(p0) => [compile_prim0(wasm_mod, env, p0)]
  | MPrim1(p1, arg) => [
      compile_prim1(wasm_mod, env, p1, arg, instr.instr_loc),
    ]
  | MPrim2(p2, arg1, arg2) => [compile_prim2(wasm_mod, env, p2, arg1, arg2)]
  | MPrimN(p, args) => [compile_primn(wasm_mod, env, p, args)]
  | MSwitch(arg, branches, default, ty) => [
      compile_switch(wasm_mod, env, arg, branches, default, ty),
    ]
  | MStore(binds) => compile_store(wasm_mod, env, binds)
  | MSet(b, i) => [compile_set(wasm_mod, env, b, i)]
  | MCallKnown({func, closure, func_type, args}) => [
      call_lambda(~known=func, wasm_mod, env, closure, func_type, args),
    ]
  | MReturnCallKnown({func, closure, func_type, args}) => [
      call_lambda(
        ~tail=true,
        ~known=func,
        wasm_mod,
        env,
        closure,
        func_type,
        args,
      ),
    ]
  | MCallIndirect({func, func_type, args}) => [
      call_lambda(wasm_mod, env, func, func_type, args),
    ]
  | MReturnCallIndirect({func, func_type, args}) => [
      call_lambda(~tail=true, wasm_mod, env, func, func_type, args),
    ]
  | MCallRaw({func, func_type: (_, retty), args}) =>
    let compiled_args = List.map(compile_imm(wasm_mod, env), args);
    let func_name = linked_name(~env, func);
    let resolved_name = resolve_func(~env, func_name);
    if (resolved_name == func_name) {
      [
        // Name not resolved; call normally
        Expression.Call.make(
          wasm_mod,
          func,
          compiled_args,
          Type.create(Array.of_list(List.map(wasm_type, retty))),
        ),
      ];
    } else if (StringSet.mem(func_name, env.foreign_import_resolutions^)) {
      [
        // Deduplicated imports; call resolved name directly
        Expression.Call.make(
          wasm_mod,
          resolved_name,
          compiled_args,
          Type.create(Array.of_list(List.map(wasm_type, retty))),
        ),
      ];
    } else {
      // Raw function resolved to Grain function; inject closure argument
      let closure_global = resolve_global(~env, func_name);
      let closure_arg =
        Expression.Global_get.make(wasm_mod, closure_global, ref_any());
      let compiled_args = [closure_arg, ...compiled_args];
      [
        Expression.Call.make(
          wasm_mod,
          resolved_name,
          compiled_args,
          Type.create(Array.of_list(List.map(wasm_type, retty))),
        ),
      ];
    };

  | MIf(cond, thn, els) =>
    let compiled_cond = compile_imm(wasm_mod, env, cond);
    let compiled_thn = compile_block(wasm_mod, env, thn);
    let compiled_els = compile_block(wasm_mod, env, els);
    [
      Expression.If.make(
        wasm_mod,
        decode_bool(wasm_mod, compiled_cond),
        compiled_thn,
        compiled_els,
      ),
    ];

  | MFor(cond, inc, body) =>
    let block_label = gensym_label("MFor");
    let loop_label = gensym_label("MFor_loop");
    let continue_label = gensym_label("MFor_continue");
    let compiled_cond =
      switch (cond) {
      | Some(cond) => [
          Expression.Drop.make(wasm_mod) @@
          Expression.Break.make(
            wasm_mod,
            block_label,
            Expression.Unary.make(
              wasm_mod,
              Op.eq_z_int32,
              decode_bool(wasm_mod, compile_block(wasm_mod, env, cond)),
            ),
            const_void(wasm_mod),
          ),
        ]
      | None => []
      };
    let compiled_inc =
      switch (inc) {
      | Some(inc) => [
          Expression.Drop.make(wasm_mod, compile_block(wasm_mod, env, inc)),
        ]
      | None => []
      };
    loop_stack := [(continue_label, block_label), ...loop_stack^];
    let compiled_body =
      compile_block(
        wasm_mod,
        {
          ...env,
          exceptions: {
            ...env.exceptions,
            active_tries_on_loop_exit: None,
          },
        },
        body,
      );
    loop_stack := List.tl(loop_stack^);
    [
      Expression.Block.make(
        wasm_mod,
        Some(block_label),
        [
          Expression.Drop.make(wasm_mod) @@
          Expression.Loop.make(
            wasm_mod,
            loop_label,
            Expression.Block.make(
              wasm_mod,
              Some(gensym_label("MFor_loop_body")),
              List.concat([
                compiled_cond,
                [
                  Expression.Block.make(
                    wasm_mod,
                    Some(continue_label),
                    [Expression.Drop.make(wasm_mod, compiled_body)],
                  ),
                ],
                compiled_inc,
                [
                  Expression.Break.make(
                    wasm_mod,
                    loop_label,
                    Expression.Null.make(),
                    Expression.Null.make(),
                  ),
                ],
              ]),
            ),
          ),
          const_void(wasm_mod),
        ],
      ),
    ];
  | MContinue =>
    let (continue_label, _) = List.hd(loop_stack^);
    List.append(
      restore_active_tries(
        wasm_mod,
        env,
        env.exceptions.active_tries_on_loop_exit,
      ),
      [
        Expression.Break.make(
          wasm_mod,
          continue_label,
          Expression.Null.make(),
          Expression.Null.make(),
        ),
      ],
    );
  | MBreak =>
    let (_, block_label) = List.hd(loop_stack^);
    List.append(
      restore_active_tries(
        wasm_mod,
        env,
        env.exceptions.active_tries_on_loop_exit,
      ),
      [
        Expression.Break.make(
          wasm_mod,
          block_label,
          Expression.Null.make(),
          const_void(wasm_mod),
        ),
      ],
    );
  | MError(err) => [call_error_handler(wasm_mod, env, err)]
  | MReturn(value) =>
    let value =
      Option.fold(
        ~none=const_void(wasm_mod),
        ~some=compile_imm(wasm_mod, env),
        value,
      );
    List.append(
      restore_active_tries(
        wasm_mod,
        env,
        env.exceptions.active_tries_on_return,
      ),
      [Expression.Return.make(wasm_mod, value)],
    );
  | MTry({saved_active_tries, body, catches}) => [
      compile_try(wasm_mod, env, saved_active_tries, body, catches),
    ]
  | MExceptionId(tag_name) => [
      compile_imm(wasm_mod, env, exception_id_imm(~env, tag_name)),
    ]
  | MThrowTag(tag_name, payload) => [
      throw_tag(wasm_mod, env, linked_tag(~env, tag_name), () =>
        compile_imm(wasm_mod, env, payload)
      ),
    ]
  };
}

and compile_try = (wasm_mod, env, saved_active_tries, body, catches) => {
  let end_label = gensym_label("try_end");
  let break_with = value =>
    Expression.Break.make(wasm_mod, end_label, Expression.Null.make(), value);
  let labeled_catches =
    List.map(catch => (gensym_label("caught"), catch), catches);
  let clauses =
    List.map(
      ((label, {catch_kind})) =>
        switch (catch_kind) {
        | CatchTag(tag_name) => (
            Some(linked_tag(~env, tag_name)),
            label,
            false,
          )
        | CatchAll => (None, label, true)
        },
      labeled_catches,
    );
  let try_body =
    Expression.Try_table.make(
      wasm_mod,
      break_with(compile_try_body(wasm_mod, env, saved_active_tries, body)),
      clauses,
    );
  let handled =
    List.fold_left(
      (children, (label, {catch_kind, exception_binding, handler})) => {
        let handler = [
          compile_bind(
            ~action=BindSet({value: get_current_exn(wasm_mod)}),
            wasm_mod,
            env,
            exception_binding,
          ),
          clear_current_exn(wasm_mod),
          ...List.append(
               restore_active_tries(wasm_mod, env, Some(saved_active_tries)),
               [break_with(compile_block(wasm_mod, env, handler))],
             ),
        ];
        switch (catch_kind) {
        | CatchTag(_) => [
            Expression.Block.make(wasm_mod, Some(label), children),
            ...handler,
          ]
        | CatchAll => [
            rethrow_host_exception(
              wasm_mod,
              Expression.Block.make(
                ~return_type=Type.exnref,
                wasm_mod,
                Some(label),
                children,
              ),
              handler,
            ),
          ]
        };
      },
      [try_body],
      labeled_catches,
    );
  Expression.Block.make(wasm_mod, Some(end_label), handled);
}

and compile_try_body = (wasm_mod, env, saved_active_tries, body) =>
  if (env.exceptions.tracks_active_tries) {
    let outermost = enclosing =>
      Some(Option.value(~default=saved_active_tries, enclosing));
    let body_env = {
      ...env,
      exceptions: {
        ...env.exceptions,
        active_tries_on_return:
          outermost(env.exceptions.active_tries_on_return),
        active_tries_on_loop_exit:
          outermost(env.exceptions.active_tries_on_loop_exit),
      },
    };
    Expression.Block.make(
      wasm_mod,
      None,
      List.concat([
        [
          compile_bind(
            ~action=BindSet({value: get_active_tries(wasm_mod)}),
            wasm_mod,
            env,
            saved_active_tries,
          ),
          set_active_tries(
            wasm_mod,
            Expression.Binary.make(
              wasm_mod,
              Op.add_int32,
              get_active_tries(wasm_mod),
              Expression.Const.make(wasm_mod, const_int32(1)),
            ),
          ),
          set_swap(
            wasm_mod,
            env,
            0,
            compile_block(wasm_mod, body_env, body),
          ),
        ],
        restore_active_tries(wasm_mod, env, Some(saved_active_tries)),
        [get_swap(wasm_mod, env, 0)],
      ]),
    );
  } else {
    compile_block(wasm_mod, env, body);
  };

let compile_function =
    (
      ~name=?,
      ~preamble=?,
      wasm_mod,
      env,
      {
        id,
        args,
        return_type,
        stack_size,
        closure,
        body: body_instrs,
        func_loc,
      } as func,
    ) => {
  sources := [];
  set_current_function(func);
  let arity = List.length(args);
  let func_name =
    switch (name) {
    | Some(name) => name
    | None => Ident.unique_name(id)
    };
  let func_name = linked_name(~env, func_name);
  let body_env = {
    ...env,
    num_args: arity,
    num_closure_args: Option.value(~default=0, closure),
    stack_size,
  };
  let inner_body =
    switch (preamble) {
    | Some(preamble) =>
      Expression.Block.make(
        wasm_mod,
        Some(gensym_label("compile_function_preamble")),
        [preamble, compile_block(wasm_mod, body_env, body_instrs)],
      )
    | None => compile_block(wasm_mod, body_env, body_instrs)
    };
  let body =
    switch (closure) {
    | Some(num_closure_args) =>
      Expression.Block.make(
        wasm_mod,
        Some(gensym_label("closure_elements")),
        List.rev_append(
          List.init(num_closure_args, closure_slot =>
            compile_bind(
              ~action=
                BindSet({
                  value:
                    Expression.Array.get(
                      wasm_mod,
                      Expression.Struct.get(
                        wasm_mod,
                        2,
                        Expression.Ref.cast(
                          wasm_mod,
                          Expression.Local_get.make(wasm_mod, 0, ref_any()),
                          env.types.grain_closure,
                        ),
                        env.types.grain_closure,
                        false,
                      ),
                      Expression.Const.make(
                        wasm_mod,
                        const_int32(closure_slot),
                      ),
                      env.types.array_mut_any,
                      false,
                    ),
                }),
              wasm_mod,
              body_env,
              MClosureBind(Int32.of_int(closure_slot)),
            )
          ),
          [inner_body],
        ),
      )
    | None => inner_body
    };
  let locals =
    [
      Array.make(body_env.num_closure_args, ref_any()),
      swap_slots,
      Array.make(stack_size.stack_size_ref, ref_any()),
      Array.make(stack_size.stack_size_i32, Type.int32),
      Array.make(stack_size.stack_size_i64, Type.int64),
      Array.make(stack_size.stack_size_f32, Type.float32),
      Array.make(stack_size.stack_size_f64, Type.float64),
    ]
    |> Array.concat;
  let func_ref =
    Function.add_function(
      wasm_mod,
      func_name,
      Type.create @@ Array.of_list @@ List.map(wasm_type, args),
      Type.create @@ Array.of_list @@ List.map(wasm_type, return_type),
      locals,
      body,
    );
  if (Config.source_map^) {
    open Grain_parsing.Location;
    List.iter(
      ((exp, loc)) =>
        Function.set_debug_location(
          func_ref,
          exp,
          env.func_debug_idx,
          loc.loc_start.pos_lnum,
          loc.loc_start.pos_cnum - loc.loc_start.pos_bol,
        ),
      sources^,
    );
    Function.set_debug_location(
      func_ref,
      body,
      env.func_debug_idx,
      func_loc.loc_start.pos_lnum,
      func_loc.loc_start.pos_cnum - func_loc.loc_start.pos_bol,
    );
  };
  func_ref;
};

let compile_imports = (wasm_mod, env, {imports}, import_map) => {
  let compile_module_name = name =>
    fun
    | MImportWasm => name
    | MImportGrain => "GRAIN$MODULE$" ++ name;

  let compile_import_name = (name, kind, ty) =>
    switch (kind, ty) {
    | (MImportGrain, MGlobalImport(_)) => "GRAIN$EXPORT$" ++ name
    | (MImportGrain, MTagImport) => "GRAIN$TAG$" ++ name
    | _ => name
    };
  let compile_import = ({mimp_id, mimp_mod, mimp_name, mimp_type, mimp_kind}) => {
    let module_name = compile_module_name(mimp_mod, mimp_kind);
    let item_name = compile_import_name(mimp_name, mimp_kind, mimp_type);
    let internal_name =
      switch (mimp_kind) {
      | MImportGrain => get_grain_imported_name(mimp_mod, mimp_id)
      | MImportWasm => Ident.unique_name(mimp_id)
      };
    let import_key = (module_name, item_name, mimp_kind, mimp_type);
    switch (Hashtbl.find_opt(import_map, import_key)) {
    | Some(name) when mimp_kind == MImportWasm =>
      // Deduplicate wasm imports by resolving them to the previously imported name
      let linked_name = linked_name(~env, internal_name);
      switch (mimp_type) {
      | MFuncImport(_, _) =>
        Hashtbl.add(env.func_import_resolutions, linked_name, name)
      | MGlobalImport(_, _) =>
        Hashtbl.add(env.global_import_resolutions, linked_name, name)
      | MTagImport =>
        Hashtbl.add(env.tag_import_resolutions, linked_name, name)
      };
      env.foreign_import_resolutions :=
        StringSet.add(linked_name, env.foreign_import_resolutions^);
    | _ =>
      Hashtbl.add(import_map, import_key, internal_name);
      switch (mimp_kind, mimp_type) {
      | (MImportGrain, MGlobalImport(ty, mut)) =>
        Import.add_global_import(
          wasm_mod,
          internal_name,
          module_name,
          item_name,
          wasm_type(ty),
          mut,
        )
      | (_, MFuncImport(args, ret)) =>
        let proc_list = l =>
          Type.create @@ Array.of_list @@ List.map(wasm_type, l);
        Import.add_function_import(
          wasm_mod,
          internal_name,
          module_name,
          item_name,
          proc_list(args),
          proc_list(ret),
        );
      | (_, MGlobalImport(typ, mut)) =>
        let typ = wasm_type(typ);
        Import.add_global_import(
          wasm_mod,
          internal_name,
          module_name,
          item_name,
          typ,
          mut,
        );
      | (_, MTagImport) =>
        Import.add_tag_import(
          wasm_mod,
          internal_name,
          module_name,
          item_name,
          Type.none,
          Type.none,
        )
      };
    };
  };

  List.iter(compile_import, imports);
};

let compile_globals = (wasm_mod, env, {globals}) => {
  List.iter(
    ({id, mutable_, allocation_type, initial_value: initial}) => {
      let name = linked_name(~env, Ident.unique_name(id));
      ignore @@
      Global.add_global(
        wasm_mod,
        name,
        wasm_type(allocation_type),
        mutable_,
        switch (initial) {
        | Some(initial) => compile_const(wasm_mod, initial)
        | None => default_value(wasm_mod, allocation_type)
        },
      );
    },
    globals,
  );
};

let compile_tags = (wasm_mod, env, {tags}) => {
  List.iter(
    id =>
      ignore @@
      Tag.add_tag(
        wasm_mod,
        linked_name(~env, Ident.unique_name(id)),
        Type.none,
        Type.none,
      ),
    tags,
  );
};

let panic_on_uncaught_exception = (wasm_mod, env, ~return_type, body) =>
  switch (env.compilation_mode) {
  | Runtime => body
  | _ when !env.exceptions.has_catch => body
  | _ =>
    let caught_label = gensym_label("uncaught");
    let completed_label = gensym_label("completed");
    let break_with = value =>
      Expression.Break.make(
        wasm_mod,
        completed_label,
        Expression.Null.make(),
        value,
      );
    let completed =
      switch (return_type) {
      | [] =>
        Expression.Block.make(
          wasm_mod,
          None,
          [body, break_with(Expression.Null.make())],
        )
      | _ => break_with(body)
      };
    let caught_exnref =
      Expression.Block.make(
        ~return_type=Type.exnref,
        wasm_mod,
        Some(caught_label),
        [
          Expression.Try_table.make(
            wasm_mod,
            completed,
            [(None, caught_label, true)],
          ),
        ],
      );
    Expression.Block.make(
      ~return_type=Type.create(Array.of_list(return_type)),
      wasm_mod,
      Some(completed_label),
      [
        Expression.Call.make(
          wasm_mod,
          panic_uncaught_name,
          [caught_exnref],
          Type.none,
        ),
        Expression.Unreachable.make(wasm_mod),
      ],
    );
  };

let compile_panic_uncaught = (wasm_mod, env) =>
  ignore @@
  Function.add_function(
    wasm_mod,
    panic_uncaught_name,
    Type.exnref,
    Type.none,
    [|ref_any()|],
    rethrow_host_exception(
      wasm_mod,
      Expression.Local_get.make(wasm_mod, 0, Type.exnref),
      [
        Expression.Local_set.make(wasm_mod, 1, get_current_exn(wasm_mod)),
        clear_current_exn(wasm_mod),
        panic_with_exception(
          wasm_mod,
          env,
          Expression.Local_get.make(wasm_mod, 1, ref_any()),
        ),
      ],
    ),
  );

let compile_main = (wasm_mod, env, prog) => {
  let num_mains = List.length(prog.programs);
  List.iteri(
    (dep_id, {mash_code: prog}: mash_program) => {
      let env = {
        ...env,
        compilation_mode: prog.compilation_mode,
        dep_id,
      };
      ignore @@
      compile_function(
        ~name=grain_main,
        wasm_mod,
        env,
        {
          id: Ident.create(grain_main),
          name: Some(grain_main),
          args: [],
          return_type: [Types.GrainValue],
          closure: None,
          body: prog.main_body,
          stack_size: prog.main_body_stack_size,
          attrs: [],
          func_loc: prog.prog_loc,
        },
      );
    },
    prog.programs,
  );
  let starts =
    List.init(num_mains, dep_id =>
      Expression.Drop.make(
        wasm_mod,
        Expression.Call.make(
          wasm_mod,
          Printf.sprintf("%s_%d", grain_main, dep_id),
          [],
          ref_any(),
        ),
      )
    );
  let start_name = gensym_label(grain_start);
  let start =
    Function.add_function(
      wasm_mod,
      start_name,
      Type.none,
      Type.none,
      [||],
      panic_on_uncaught_exception(
        wasm_mod,
        env,
        ~return_type=[],
        Expression.Block.make(wasm_mod, Some(grain_start), starts),
      ),
    );
  if (Grain_utils.Config.use_start_section^) {
    Function.set_start(wasm_mod, start);
  } else {
    ignore @@ Export.add_function_export(wasm_mod, start_name, grain_start);
  };
};

let compile_functions = (wasm_mod, env, {functions, prog_loc}) => {
  let func_debug_idx =
    Module.add_debug_info_filename(wasm_mod, prog_loc.loc_start.pos_fname);
  let handle_attrs = func => {
    let env = {
      ...env,
      func_debug_idx,
    };
    compile_function(wasm_mod, env, func);
  };
  ignore @@ List.map(handle_attrs, functions);
};

let exception_metadata = (env, metadata) => {
  let exceptions_with_ids = (env, {Cmi_format.ctm_exceptions}) =>
    List.map(
      ({Cmi_format.ctm_exception_tag, ctm_exception_metadata}) =>
        (exception_id(~env, ctm_exception_tag), ctm_exception_metadata),
      ctm_exceptions,
    );
  let predef_metadata =
    Linearize.construct_type_metadata_buffer(
      List.map(
        name =>
          (
            Types.ExceptionMetadata(
              Ident.create_persistent(name),
              name,
              TupleConstructor,
            ),
            0,
          ),
        predef_exn_names,
      ),
    );
  List.mapi(
    (dep_id, metadata) =>
      exceptions_with_ids(
        {
          ...env,
          dep_id,
        },
        metadata,
      ),
    metadata,
  )
  |> List.concat
  |> List.append(exceptions_with_ids(env, predef_metadata));
};

let compile_type_metadata = (wasm_mod, env, prog) => {
  let metadata_tbl_data =
    if (Config.elide_type_info^) {
      None;
    } else {
      let metadata =
        List.map(
          prog => prog.Mashtree.signature.cmi_type_metadata,
          prog.programs,
        );
      let exceptions = exception_metadata(env, metadata);
      Some(
        Type_metadata.construct_type_metadata_table(~exceptions, metadata),
      );
    };
  let runtime_heap_ptr =
    switch (Grain_utils.Config.memory_base^) {
    | Some(x) => round_to_8(x)
    | None => Grain_utils.Config.default_memory_base
    };
  let metadata_heap_loc = runtime_heap_ptr + 8;
  let metadata_size =
    round_to_8(
      Option.value(~default=0, Option.map(Bytes.length, metadata_tbl_data)),
    );
  let heap_start = metadata_heap_loc + metadata_size;

  // We need at least as many pages as the heap start.
  // We start with at least one page, so the floor division is correct
  minimum_memory_pages := minimum_memory_pages^ + heap_start / page_size;

  ignore @@
  Global.add_global(
    wasm_mod,
    heap_next_ptr_name,
    Type.int32,
    true,
    Expression.Const.make(wasm_mod, const_int32(heap_start)),
  );

  ignore @@
  Global.add_global(
    wasm_mod,
    heap_start_name,
    Type.int32,
    false,
    Expression.Const.make(wasm_mod, const_int32(heap_start)),
  );

  ignore @@
  Global.add_global(
    wasm_mod,
    metadata_ptr_name,
    Type.int32,
    false,
    Expression.Const.make(wasm_mod, const_int32(metadata_heap_loc)),
  );

  switch (metadata_tbl_data) {
  | Some(data) =>
    push_data_segment(
      Memory.{
        name: "type_metadata",
        data,
        kind:
          Active({
            offset:
              Expression.Const.make(
                wasm_mod,
                const_int32(metadata_heap_loc),
              ),
          }),
        size: Bytes.length(data),
      },
    )

  | None => ()
  };
};

let default_features = [
  Module.Feature.mvp,
  Module.Feature.multivalue,
  Module.Feature.tail_call,
  Module.Feature.sign_ext,
  Module.Feature.mutable_globals,
  Module.Feature.reference_types,
  Module.Feature.gc,
  Module.Feature.bulk_memory,
  Module.Feature.bulk_memory_opt,
  Module.Feature.exception_handling,
];

exception WasmRunnerError(Module.t, option(string), string);

let validate_module = (~name=?, wasm_mod: Module.t) =>
  try(assert(Module.validate(wasm_mod) == 1)) {
  | Assert_failure(_) =>
    if (Config.verbose^) {
      Module.print(wasm_mod);
    };
    raise(WasmRunnerError(wasm_mod, name, "WARNING: Invalid module"));
  };

let compile_wasm_module =
    (
      ~name=?,
      {
        global_import_resolutions,
        func_import_resolutions,
        tag_import_resolutions,
        programs,
        main_program,
      } as prog: Linkedtree.linked_program,
    ) => {
  reset();
  let wasm_mod = Module.create();
  let has_catch = List.exists(Linkedtree.has_catch, programs);
  let main_compilation_mode = main_program.mash_code.compilation_mode;
  let env =
    init_codegen_env(
      ~global_import_resolutions,
      ~func_import_resolutions,
      ~tag_import_resolutions,
      ~exceptions={
        ids: Hashtbl.create(128),
        has_catch,
        tracks_active_tries:
          has_catch
          && Config.profile^ == Debug
          && main_compilation_mode != Runtime,
        active_tries_on_return: None,
        active_tries_on_loop_exit: None,
      },
      wasm_mod,
      name,
    );
  let main_env = {
    ...env,
    compilation_mode: main_compilation_mode,
  };

  let _ = Module.set_features(wasm_mod, default_features);
  // we set low_memory_unused := true if and only if the user has not specified a memory base.
  // This is because in many use cases in which this is specified (e.g. wasm4), users
  // will expect the static region of memory below the heap base to all be available.
  let _ =
    Settings.set_low_memory_unused(
      Option.is_none(Grain_utils.Config.memory_base^),
    );

  compile_type_metadata(wasm_mod, env, prog);

  if (env.exceptions.has_catch) {
    ignore @@
    Global.add_global(
      wasm_mod,
      current_exn_name,
      ref_null_any(),
      true,
      Expression.Ref.null(wasm_mod, Heap_type.any()),
    );

    if (env.exceptions.tracks_active_tries) {
      ignore @@
      Global.add_global(
        wasm_mod,
        active_tries_name,
        Type.int32,
        true,
        Expression.Const.make(wasm_mod, const_int32(0)),
      );
    };

    List.iter(
      name => ignore @@ Tag.add_tag(wasm_mod, name, Type.none, Type.none),
      predef_exn_tag_names,
    );
  };

  let import_map = Hashtbl.create(10);

  let compile_one = (dep_id, prog: mash_code) => {
    let env = {
      ...env,
      dep_id,
      compilation_mode: prog.compilation_mode,
    };
    ignore @@ compile_imports(wasm_mod, env, prog, import_map);
    ignore @@ compile_globals(wasm_mod, env, prog);
    if (env.exceptions.has_catch) {
      compile_tags(wasm_mod, env, prog);
    };
    ignore @@ compile_functions(wasm_mod, env, prog);
  };

  List.iteri(
    (dep_id, {mash_code: prog}) => {compile_one(dep_id, prog)},
    prog.programs,
  );

  ignore @@ compile_main(wasm_mod, main_env, prog);

  if (Hashtbl.mem(func_import_resolutions, panic_with_exception_name)) {
    List.iter(
      compile_throw_runtime_error(wasm_mod, env),
      Runtime_errors.[MatchFailure, IndexOutOfBounds, IndexNonInteger],
    );
  };
  if (env.exceptions.has_catch) {
    compile_throw_exception(wasm_mod, env);
    compile_panic_uncaught(wasm_mod, main_env);
  };

  let (initial_memory, maximum_memory) =
    switch (Config.initial_memory_pages^, Config.maximum_memory_pages^) {
    | (initial_memory, Some(maximum_memory)) => (
        initial_memory,
        maximum_memory,
      )
    | (initial_memory, None) => (initial_memory, Memory.unlimited)
    };

  let initial_memory = max(initial_memory, minimum_memory_pages^);

  Memory.set_memory(
    wasm_mod,
    initial_memory,
    maximum_memory,
    "memory",
    data_segments^,
    false,
    false,
    Comp_utils.grain_memory,
  );
  if (Config.import_memory^) {
    Import.add_memory_import(
      wasm_mod,
      Comp_utils.grain_memory,
      "env",
      "memory",
      false,
    );
  };

  let all_exports =
    List.mapi(
      (dep_id, prog) => (dep_id, prog.mash_code.exports),
      prog.programs,
    );

  write_universal_exports(
    ~env,
    ~panic_on_uncaught_exception=
      panic_on_uncaught_exception(wasm_mod, main_env),
    wasm_mod,
    prog.signature,
    all_exports,
    (dep_id, name) => {
      let env = {
        ...env,
        dep_id,
      };
      resolve_global(~env, linked_name(~env, name));
    },
  );

  validate_module(~name?, wasm_mod);

  // Binaryen pass for polyfilling for memory.copy/fill if bulk memory is not enabled
  if (! Config.bulk_memory^) {
    Module.run_passes(wasm_mod, [Passes.llvm_memory_copy_fill_lowering]);
  };

  switch (Config.profile^) {
  | Debug => ()
  | Release => Optimize_mod.optimize(wasm_mod)
  };
  wasm_mod;
};

let module_to_bytes = wasm_mod => {
  /* Print module to string */
  let (wasm_bytes, _) = Module.write(wasm_mod, None);
  wasm_bytes;
};

let () =
  Printexc.register_printer(exc =>
    switch (exc) {
    | WasmRunnerError(wasm_mod, name, msg) =>
      let formatted_name =
        switch (name) {
        | None => "<unknown>"
        | Some(n) => n
        };
      let s =
        Printf.sprintf(
          "WASM Runner Exception in %s: %s\n",
          formatted_name,
          msg,
        );
      Some(s);
    | _ => None
    }
  );
