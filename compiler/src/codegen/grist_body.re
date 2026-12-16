open Grain_typed;
open Mashtree;
open Grain_utils;

module Grist = Wain_grist;
module Builder = Grist_builder;

type outcome =
  | Value(Types.wasm_repr)
  | NoValue
  | Diverges;

type global_access = {
  get_global: Grist.located,
  set_global: Grist.located,
};

type known_callee = {
  call: Grist.located,
  return_call: Grist.located,
};

type dependency = {
  dep_id: int,
  compilation_mode: Config.compilation_mode,
  linked_names: Hashtbl.t(string, string),
  global_accesses: Hashtbl.t(string, global_access),
  known_callees: Hashtbl.t(string, known_callee),
};

let create_dependency = (dep_id, compilation_mode) => {
  dep_id,
  compilation_mode,
  linked_names: Hashtbl.create(64),
  global_accesses: Hashtbl.create(64),
  known_callees: Hashtbl.create(64),
};

type data_segments = {
  segment_names: Hashtbl.t(string, string),
  mutable reversed_pending: list(Grist.data),
};

type module_env = {
  func_import_resolutions: Hashtbl.t(string, string),
  global_import_resolutions: Hashtbl.t(string, string),
  resolved_funcs: Hashtbl.t(string, string),
  resolved_globals: Hashtbl.t(string, string),
  deduplicated_imports: Hashtbl.t(string, unit),
  types: Grist_types.t,
  data_segments,
};

type loop_labels = {
  continue_label: string,
  break_label: string,
};

type slot_starts = {
  ref_start: int,
  i32_start: int,
  i64_start: int,
  f32_start: int,
  f64_start: int,
  swap_start: int,
};

type swap_slots = {
  assigned: array(option(int)),
  mutable next_slot: int,
};

type function_plan = {
  symbol: Grist.symbol,
  dependency,
  args: list(Types.allocation_type),
  results: list(Types.allocation_type),
  closure_size: option(int),
  body: block,
  stack_size,
  source_name: option(string),
  local_names: list(local_name),
  locations: array(Grain_parsing.Location.t),
  loc: location_index,
};

type function_env = {
  module_env,
  dependency,
  num_args: int,
  num_closure_args: int,
  slot_starts,
  swap_slots,
  loops: list(loop_labels),
  locations: array(Grain_parsing.Location.t),
  builder: Builder.t,
};

let create_module_env = (linked_program: Linkedtree.linked_program) => {
  func_import_resolutions: linked_program.func_import_resolutions,
  global_import_resolutions: linked_program.global_import_resolutions,
  resolved_funcs: Hashtbl.create(1024),
  resolved_globals: Hashtbl.create(1024),
  deduplicated_imports: Hashtbl.create(64),
  types: Grist_types.create(),
  data_segments: {
    segment_names: Hashtbl.create(64),
    reversed_pending: [],
  },
};

let take_pending_datas = data_segments => {
  let pending = List.rev(data_segments.reversed_pending);
  data_segments.reversed_pending = [];
  pending;
};

let linked_name = (dependency, id) =>
  switch (Hashtbl.find_opt(dependency.linked_names, id)) {
  | Some(name) => name
  | None =>
    let name = Linkedtree.internal_name(id, dependency.dep_id);
    Hashtbl.add(dependency.linked_names, id, name);
    name;
  };

let rec follow_resolutions = (resolutions, name) =>
  switch (Hashtbl.find_opt(resolutions, name)) {
  | Some(resolution) => follow_resolutions(resolutions, resolution)
  | None => name
  };

let resolve = (resolved, resolutions, name) =>
  switch (Hashtbl.find_opt(resolved, name)) {
  | Some(resolution) => resolution
  | None =>
    let resolution = follow_resolutions(resolutions, name);
    Hashtbl.add(resolved, name, resolution);
    resolution;
  };

let resolve_func = (module_env, name) =>
  resolve(
    module_env.resolved_funcs,
    module_env.func_import_resolutions,
    name,
  );

let resolve_global = (module_env, name) =>
  resolve(
    module_env.resolved_globals,
    module_env.global_import_resolutions,
    name,
  );

let located = Builder.located;
let local_get = Builder.local_get;
let local_set = Builder.local_set;
let i32_const = Builder.i32_const;

let drop = located(Drop);
let return = located(Return);
let unreachable = located(Unreachable);
let select = located(Select);
let ref_i31 = located(RefI31);
let i31_get_s = located(I31GetS);
let i31_get_u = located(I31GetU);
let ref_eq = located(RefEq);
let array_len = located(ArrayLen);
let i32_zero = i32_const(0);
let i32_one = i32_const(1);
let i32_eight = i32_const(8);
let i32_thirty = i32_const(30);
let i32_minus_one = located(I32(-1l));
let i64_zero = located(I64(0L));
let i32_add = located(Grist.Op.i32_add);
let i32_sub = located(Grist.Op.i32_sub);
let i32_and = located(Grist.Op.i32_and_);
let i32_or = located(Grist.Op.i32_or_);
let i32_xor = located(Grist.Op.i32_xor);
let i32_shl = located(Grist.Op.i32_shl);
let i32_shr_s = located(Grist.Op.i32_shr_s);
let i32_shr_u = located(Grist.Op.i32_shr_u);
let i32_eqz = located(Grist.Op.i32_eqz);
let i32_ne = located(Grist.Op.i32_ne);
let i32_lt_s = located(Grist.Op.i32_lt_s);
let i32_lt_u = located(Grist.Op.i32_lt_u);
let i32_le_u = located(Grist.Op.i32_le_u);
let void_bits = located(I32(Mashtree.const_void));
let true_bits = located(I32(Mashtree.const_true));
let false_bits = located(I32(Mashtree.const_false));
let not_bit = located(I32(0x40000000l));

let cast_to = name => located(RefCast(Grist.Ty.rt(name)));
let cast_i31 = located(RefCast(Grist.Ty.rt_i31));
let cast_eq = located(RefCast(Grist.Ty.rt_eq));
let cast_wasm_array = located(RefCast(Grist.Ty.rt_array));
let cast_tuple = cast_to(Grist_types.grain_tuple);
let cast_array = cast_to(Grist_types.grain_array);
let cast_record = cast_to(Grist_types.grain_record);
let cast_variant = cast_to(Grist_types.grain_variant);
let cast_closure = cast_to(Grist_types.grain_closure);
let cast_any_array = cast_to(Grist_types.array_mut_any);
let test_to = name => located(RefTest(Grist.Ty.rt(name)));
let test_i31 = located(RefTest(Grist.Ty.rt_i31));
let test_value = test_to(Grist_types.grain_value);
let test_int64 = test_to(Grist_types.grain_int64);
let test_big_int = test_to(Grist_types.grain_big_int);

let struct_new = name => located(StructNew(name));
let new_tuple = struct_new(Grist_types.grain_tuple);
let new_array = struct_new(Grist_types.grain_array);
let new_record = struct_new(Grist_types.grain_record);
let new_variant = struct_new(Grist_types.grain_variant);
let new_string = struct_new(Grist_types.grain_string);
let new_bytes = struct_new(Grist_types.grain_bytes);
let new_int32 = struct_new(Grist_types.grain_int32);
let new_float32 = struct_new(Grist_types.grain_float32);
let new_uint32 = struct_new(Grist_types.grain_uint32);
let new_uint64 = struct_new(Grist_types.grain_uint64);
let new_int64 = struct_new(Grist_types.grain_int64);
let new_float64 = struct_new(Grist_types.grain_float64);
let new_rational = struct_new(Grist_types.grain_rational);
let new_big_int = struct_new(Grist_types.grain_big_int);
let new_any_array = located(ArrayNew(Grist_types.array_mut_any));
let new_i8_array = located(ArrayNew(Grist_types.array_mut_i8));
let new_i64_array = located(ArrayNew(Grist_types.array_mut_i64));
let new_default_i8_array =
  located(ArrayNewDefault(Grist_types.array_mut_i8));

let new_fixed_array = ty =>
  Builder.memoize_by_index(count =>
    located(
      ArrayNewFixed({
        ty,
        count: Int32.of_int(count),
      }),
    )
  );
let new_fixed_any_array = new_fixed_array(Grist_types.array_mut_any);
let new_fixed_i8_array = new_fixed_array(Grist_types.array_mut_i8);
let new_fixed_i64_array = new_fixed_array(Grist_types.array_mut_i64);

let get_any_element = located(ArrayGet(Grist_types.array_mut_any));
let set_any_element = located(ArraySet(Grist_types.array_mut_any));

let struct_get = (ty, field) =>
  located(
    StructGet({
      ty,
      field,
    }),
  );
let get_tuple_data =
  struct_get(Grist_types.grain_tuple, Grist_types.data_field);
let get_array_data =
  struct_get(Grist_types.grain_array, Grist_types.data_field);
let get_record_data =
  struct_get(Grist_types.grain_record, Grist_types.data_field);
let get_variant_data =
  struct_get(Grist_types.grain_variant, Grist_types.data_field);
let get_closure_data =
  struct_get(Grist_types.grain_closure, Grist_types.data_field);

let heap_tag = tag => i32_const(Value_tags.tag_val_of_heap_tag_type(tag));
let boxed_number_tag = tag =>
  i32_const(Value_tags.tag_val_of_boxed_number_tag_type(tag));
let string_tag = heap_tag(StringType);
let bytes_tag = heap_tag(BytesType);
let adt_tag = heap_tag(ADTType);
let record_tag = heap_tag(RecordType);
let array_tag = heap_tag(ArrayType);
let tuple_tag = heap_tag(TupleType);
let lambda_tag = heap_tag(LambdaType);
let boxed_number_type_tag = heap_tag(BoxedNumberType);
let int32_tag = heap_tag(Int32Type);
let float32_tag = heap_tag(Float32Type);
let uint32_tag = heap_tag(Uint32Type);
let uint64_tag = heap_tag(Uint64Type);
let int64_number_tag = boxed_number_tag(BoxedInt64);
let float64_number_tag = boxed_number_tag(BoxedFloat64);
let rational_number_tag = boxed_number_tag(BoxedRational);
let big_int_number_tag = boxed_number_tag(BoxedBigInt);

let memory_name = "memory";
let memory_copy =
  located(
    MemoryCopy({
      dst: memory_name,
      src: memory_name,
    }),
  );
let memory_fill = located(MemoryFill(memory_name));
let memory_grow = located(MemoryGrow(memory_name));
let memory_size = located(MemorySize(memory_name));
let load_byte =
  located(
    Load({
      op: I32Load8(U),
      memory: memory_name,
      offset: 0L,
      align: None,
    }),
  );

let return_label = "return";

let heap_start_name =
  Ident.unique_name(Ident.create_persistent("heapStart"));
let heap_next_ptr_name =
  Ident.unique_name(Ident.create_persistent("heapNextPtr"));
let metadata_ptr_name =
  Ident.unique_name(Ident.create_persistent("metadataPtr"));
let panic_with_exception_name =
  Ident.unique_name(Ident.create_persistent("panicWithException"));
let equal_name = Ident.unique_name(Ident.create_persistent("equal"));

let get_heap_start = located(GlobalGet(heap_start_name));
let get_metadata_ptr = located(GlobalGet(metadata_ptr_name));

let emit = (env, instr) => Builder.emit(env.builder, instr);
let emit_located = (env, located) =>
  Builder.emit_located(env.builder, located);

let swap_reprs: array(Types.wasm_repr) = [|
  WasmRef,
  WasmRef,
  WasmRef,
  WasmI32,
  WasmI32,
  WasmI32,
  WasmI64,
  WasmF32,
  WasmF64,
|];
let swap_ref_offset = 0;
let swap_i32_offset = 3;

let slot_starts = (~num_args, ~num_closure_args, stack_size) => {
  let ref_start = num_args + num_closure_args;
  let i32_start = ref_start + stack_size.stack_size_ref;
  let i64_start = i32_start + stack_size.stack_size_i32;
  let f32_start = i64_start + stack_size.stack_size_i64;
  let f64_start = f32_start + stack_size.stack_size_f32;
  {
    ref_start,
    i32_start,
    i64_start,
    f32_start,
    f64_start,
    swap_start: f64_start + stack_size.stack_size_f64,
  };
};

let swap_slot = (env, offset) =>
  switch (env.swap_slots.assigned[offset]) {
  | Some(slot) => slot
  | None =>
    let slot = env.swap_slots.next_slot;
    env.swap_slots.assigned[offset] = Some(slot);
    env.swap_slots.next_slot = slot + 1;
    slot;
  };

let local_slot = (env, binding) =>
  switch (binding) {
  | MArgBind(index, _) => index
  | MClosureBind(index) => env.num_args + index
  | MSwapBind(index, _) => swap_slot(env, index)
  | MLocalBind(index, allocation_type) =>
    let start =
      switch (Grist_types.repr_of_allocation_type(allocation_type)) {
      | WasmRef => env.slot_starts.ref_start
      | WasmI32 => env.slot_starts.i32_start
      | WasmI64 => env.slot_starts.i64_start
      | WasmF32 => env.slot_starts.f32_start
      | WasmF64 => env.slot_starts.f64_start
      };
    start + index;
  | MGlobalBind(_) =>
    failwith("Impossible: global bindings do not have a local slot")
  };

let binding_repr = binding =>
  switch (binding) {
  | MArgBind(_, allocation_type)
  | MLocalBind(_, allocation_type)
  | MSwapBind(_, allocation_type)
  | MGlobalBind(_, allocation_type) =>
    Grist_types.repr_of_allocation_type(allocation_type)
  | MClosureBind(_) => WasmRef
  };

let global_access = (env, name) =>
  switch (Hashtbl.find_opt(env.dependency.global_accesses, name)) {
  | Some(access) => access
  | None =>
    let resolved =
      resolve_global(env.module_env, linked_name(env.dependency, name));
    let access = {
      get_global: located(GlobalGet(resolved)),
      set_global: located(GlobalSet(resolved)),
    };
    Hashtbl.add(env.dependency.global_accesses, name, access);
    access;
  };

let compile_bind_get = (env, binding) => {
  switch (binding) {
  | MGlobalBind(name, _) =>
    emit_located(env, global_access(env, name).get_global)
  | _ => emit_located(env, local_get(local_slot(env, binding)))
  };
  Value(binding_repr(binding));
};

let compile_bind_set = (env, binding) =>
  switch (binding) {
  | MGlobalBind(name, _) =>
    emit_located(env, global_access(env, name).set_global)
  | _ => emit_located(env, local_set(local_slot(env, binding)))
  };

let compile_void = env => {
  emit_located(env, void_bits);
  emit_located(env, ref_i31);
  Value(WasmRef);
};

let compile_const = (env, constant) =>
  switch (Comp_utils.encode_constant(constant)) {
  | EncodedI31(bits) =>
    emit(env, I32(bits));
    emit_located(env, ref_i31);
    Value(WasmRef);
  | EncodedI32(bits) =>
    emit(env, I32(bits));
    Value(WasmI32);
  | EncodedI64(bits) =>
    emit(env, I64(bits));
    Value(WasmI64);
  | EncodedF32(value) =>
    emit(env, F32(value));
    Value(WasmF32);
  | EncodedF64(bits) =>
    emit(env, F64Bits(bits));
    Value(WasmF64);
  };

let compile_imm = (env, immediate) =>
  switch (immediate.immediate_desc) {
  | MImmConst(constant) => compile_const(env, constant)
  | MImmBinding(binding) => compile_bind_get(env, binding)
  | MImmTrap =>
    emit_located(env, unreachable);
    Diverges;
  };

let compile_args = (env, args) =>
  List.iter(arg => ignore(compile_imm(env, arg)), args);

let drop_value = (env, outcome) =>
  switch (outcome) {
  | Value(_) => emit_located(env, drop)
  | NoValue
  | Diverges => ()
  };

let source_loc = (loc: Grain_parsing.Location.t): option(Grist.loc) => {
  let {Lexing.pos_fname, pos_lnum, pos_cnum, pos_bol} = loc.loc_start;
  if (pos_fname == "" || pos_lnum <= 0) {
    None;
  } else {
    Some({
      loc_file: pos_fname,
      loc_line: pos_lnum,
      loc_col: pos_cnum - pos_bol + 1,
    });
  };
};

let decode_bool = env => {
  emit_located(env, cast_i31);
  emit_located(env, i31_get_u);
  emit_located(env, i32_thirty);
  emit_located(env, i32_shr_u);
};

let encode_bool = env => {
  emit(
    env,
    If({
      label: Builder.fresh_label(env.builder),
      ty: Grist_types.returns_i32,
      then_: [true_bits],
      else_: [false_bits],
    }),
  );
  emit_located(env, ref_i31);
  Value(WasmRef);
};

let untag_number = env => {
  emit_located(env, cast_i31);
  emit_located(env, i31_get_s);
  emit_located(env, i32_one);
  emit_located(env, i32_shr_s);
};

let compile_i31_imm = (env, immediate) => {
  ignore(compile_imm(env, immediate));
  switch (immediate.immediate_desc) {
  | MImmBinding(_) => emit_located(env, cast_i31)
  | MImmConst(_)
  | MImmTrap => ()
  };
};

let compile_imm_then = (env, instr, immediate) => {
  ignore(compile_imm(env, immediate));
  emit_located(env, instr);
};

let compile_elements = (env, elements) => {
  compile_args(env, elements);
  emit_located(env, new_fixed_any_array(List.length(elements)));
};

let function_name = (env, id) =>
  resolve_func(
    env.module_env,
    linked_name(env.dependency, Ident.unique_name(id)),
  );

let closure_type = (env, args, results) =>
  Grist_types.closure_type(
    env.module_env.types,
    Grist_types.signature_of_allocation_types(args, results),
  );

let allocate_compound = (env, tag, new_compound, elements) => {
  emit_located(env, tag);
  emit_located(env, i32_zero);
  compile_elements(env, elements);
  emit_located(env, new_compound);
  Value(WasmRef);
};

let allocate_record = (env, type_hash, type_id, fields) => {
  emit_located(env, record_tag);
  emit_located(env, i32_zero);
  List.iter(((_, field)) => ignore(compile_imm(env, field)), fields);
  emit_located(env, new_fixed_any_array(List.length(fields)));
  compile_i31_imm(env, type_hash);
  compile_i31_imm(env, type_id);
  emit_located(env, new_record);
  Value(WasmRef);
};

let allocate_box = (env, element) => {
  let constant = n => {
    immediate_desc: MImmConst(MConstSimpleNumber(Int32.of_int(n))),
    immediate_analyses: {
      last_usage: Unknown,
    },
  };
  allocate_record(
    env,
    constant(
      Grain_middle_end.Linearize.get_type_hash(Builtin_types.decl_box),
    ),
    constant(Path.stamp(Builtin_types.path_box)),
    [(Builtin_types.ident_box_value, element)],
  );
};

let allocate_adt = (env, type_hash, type_id, variant, elements) => {
  emit_located(env, adt_tag);
  emit_located(env, i32_zero);
  compile_elements(env, elements);
  compile_i31_imm(env, type_hash);
  compile_i31_imm(env, type_id);
  compile_i31_imm(env, variant);
  emit_located(env, new_variant);
  Value(WasmRef);
};

let data_segment = (data_segments, contents) =>
  switch (Hashtbl.find_opt(data_segments.segment_names, contents)) {
  | Some(name) => name
  | None =>
    let name =
      "data." ++ string_of_int(Hashtbl.length(data_segments.segment_names));
    Hashtbl.add(data_segments.segment_names, contents, name);
    data_segments.reversed_pending = [
      {
        data_name: Grist.sym(name),
        data_bytes: contents,
        data_mode: DataPassive,
      },
      ...data_segments.reversed_pending,
    ];
    name;
  };

let compile_byte_array = (env, contents) => {
  let length = String.length(contents);
  if (length == 0) {
    emit_located(env, i32_zero);
    emit_located(env, new_default_i8_array);
  } else if (Config.bulk_memory^) {
    emit_located(env, i32_zero);
    emit_located(env, i32_const(length));
    emit(
      env,
      ArrayNewData({
        ty: Grist_types.array_mut_i8,
        data: data_segment(env.module_env.data_segments, contents),
      }),
    );
  } else {
    String.iter(
      byte => emit_located(env, i32_const(Char.code(byte))),
      contents,
    );
    emit_located(env, new_fixed_i8_array(length));
  };
};

let allocate_byte_like = (env, tag, new_byte_like, contents) => {
  emit_located(env, tag);
  compile_byte_array(env, contents);
  emit_located(env, new_byte_like);
  Value(WasmRef);
};

let allocate_boxed = (env, tag, value, new_boxed) => {
  emit_located(env, tag);
  emit(env, value);
  emit_located(env, new_boxed);
  Value(WasmRef);
};

let allocate_boxed_number = (env, number_tag, value, new_number) => {
  emit_located(env, boxed_number_type_tag);
  emit_located(env, number_tag);
  emit(env, value);
  emit_located(env, new_number);
  Value(WasmRef);
};

let compile_big_int = (env, flags, limbs) => {
  emit_located(env, boxed_number_type_tag);
  emit_located(env, big_int_number_tag);
  emit(env, I32(Bigint_flags.all_to_int32(flags)));
  Array.iter(limb => emit(env, I64(limb)), limbs);
  emit_located(env, new_fixed_i64_array(Array.length(limbs)));
  emit_located(env, new_big_int);
};

let allocate_closure = (env, ~patched_later, closure_data) => {
  let closure_type =
    closure_type(env, closure_data.arg_types, closure_data.ret_types);
  emit_located(env, lambda_tag);
  emit_located(env, i32_zero);
  if (patched_later) {
    emit_located(env, i32_zero);
    emit_located(env, ref_i31);
    emit_located(env, i32_const(List.length(closure_data.variables)));
    emit_located(env, new_any_array);
  } else {
    compile_elements(env, closure_data.variables);
  };
  switch (closure_data.func_id) {
  | Some(id) => emit(env, RefFunc(function_name(env, id)))
  | None => emit_located(env, closure_type.null_func)
  };
  emit_located(env, closure_type.new_closure);
  Value(WasmRef);
};

let compile_allocation = (env, allocation) =>
  switch (allocation) {
  | MClosure(closure_data) =>
    allocate_closure(env, ~patched_later=false, closure_data)
  | MTuple(elements) =>
    allocate_compound(env, tuple_tag, new_tuple, elements)
  | MBox(element) => allocate_box(env, element)
  | MArray(elements) =>
    allocate_compound(env, array_tag, new_array, elements)
  | MRecord(type_hash, type_id, fields) =>
    allocate_record(env, type_hash, type_id, fields)
  | MADT(type_hash, type_id, variant, elements) =>
    allocate_adt(env, type_hash, type_id, variant, elements)
  | MString(contents) =>
    allocate_byte_like(env, string_tag, new_string, contents)
  | MBytes(contents) =>
    allocate_byte_like(env, bytes_tag, new_bytes, Bytes.to_string(contents))
  | MInt32(value) => allocate_boxed(env, int32_tag, I32(value), new_int32)
  | MUint32(value) =>
    allocate_boxed(env, uint32_tag, I32(value), new_uint32)
  | MUint64(value) =>
    allocate_boxed(env, uint64_tag, I64(value), new_uint64)
  | MFloat32(bits) =>
    allocate_boxed(
      env,
      float32_tag,
      F32(Int64.float_of_bits(bits)),
      new_float32,
    )
  | MInt64(value) =>
    allocate_boxed_number(env, int64_number_tag, I64(value), new_int64)
  | MFloat64(bits) =>
    allocate_boxed_number(
      env,
      float64_number_tag,
      F64Bits(bits),
      new_float64,
    )
  | MBigInt({flags, limbs}) =>
    compile_big_int(env, flags, limbs);
    Value(WasmRef);
  | MRational({
      numerator_flags,
      numerator_limbs,
      denominator_flags,
      denominator_limbs,
    }) =>
    emit_located(env, boxed_number_type_tag);
    emit_located(env, rational_number_tag);
    compile_big_int(env, numerator_flags, numerator_limbs);
    compile_big_int(env, denominator_flags, denominator_limbs);
    emit_located(env, new_rational);
    Value(WasmRef);
  };

let compile_element_get = (env, compound, cast, get_data, index) => {
  compile_imm_then(env, cast, compound);
  emit_located(env, get_data);
  emit_located(env, i32_const(Int32.to_int(index)));
  emit_located(env, get_any_element);
  Value(WasmRef);
};

let compile_element_set = (env, compound, cast, get_data, index, value) => {
  compile_imm_then(env, cast, compound);
  emit_located(env, get_data);
  emit_located(env, i32_const(Int32.to_int(index)));
  ignore(compile_imm(env, value));
  emit_located(env, set_any_element);
  compile_void(env);
};

let compile_tuple_op = (env, tuple, op) =>
  switch (op) {
  | MTupleGet(index) =>
    compile_element_get(env, tuple, cast_tuple, get_tuple_data, index)
  | MTupleSet(index, value) =>
    compile_element_set(env, tuple, cast_tuple, get_tuple_data, index, value)
  };

let compile_record_op = (env, record, op) =>
  switch (op) {
  | MRecordGet(index) =>
    compile_element_get(env, record, cast_record, get_record_data, index)
  | MRecordSet(index, value) =>
    compile_element_set(
      env,
      record,
      cast_record,
      get_record_data,
      index,
      value,
    )
  };

let compile_box_op = (env, box, op) =>
  switch (op) {
  | MBoxUnbox => compile_record_op(env, box, MRecordGet(0l))
  | MBoxUpdate(value) => compile_record_op(env, box, MRecordSet(0l, value))
  };

type field_access = {
  cast: Grist.located,
  access: Grist.located,
};

let field_access = (make_access, ty, field) => {
  cast: cast_to(ty),
  access: located(make_access(ty, field)),
};

let field_get =
  field_access((ty, field) =>
    StructGet({
      ty,
      field,
    })
  );
let packed_field_get =
  field_access((ty, field) =>
    StructGetU({
      ty,
      field,
    })
  );
let field_set =
  field_access((ty, field) =>
    StructSet({
      ty,
      field,
    })
  );

let record_type_hash =
  field_get(Grist_types.grain_record, Grist_types.type_hash_field);
let record_type_id =
  field_get(Grist_types.grain_record, Grist_types.type_id_field);
let variant_type_hash =
  field_get(Grist_types.grain_variant, Grist_types.type_hash_field);
let variant_type_id =
  field_get(Grist_types.grain_variant, Grist_types.type_id_field);
let variant_tag =
  field_get(Grist_types.grain_variant, Grist_types.variant_tag_field);
let value_tag =
  field_get(Grist_types.grain_value, Grist_types.value_tag_field);
let cycle_marker =
  packed_field_get(
    Grist_types.grain_compound_value,
    Grist_types.cycle_marker_field,
  );
let set_cycle_marker =
  field_set(Grist_types.grain_compound_value, Grist_types.cycle_marker_field);
let compound_data =
  field_get(Grist_types.grain_compound_value, Grist_types.data_field);
let string_data = field_get(Grist_types.grain_string, Grist_types.data_field);
let bytes_data = field_get(Grist_types.grain_bytes, Grist_types.data_field);
let big_int_limbs =
  field_get(Grist_types.grain_big_int, Grist_types.limbs_field);
let big_int_flags =
  packed_field_get(Grist_types.grain_big_int, Grist_types.flags_field);
let set_big_int_flags =
  field_set(Grist_types.grain_big_int, Grist_types.flags_field);
let number_tag =
  field_get(Grist_types.grain_number, Grist_types.number_tag_field);
let int32_value = field_get(Grist_types.grain_int32, Grist_types.value_field);
let uint32_value =
  field_get(Grist_types.grain_uint32, Grist_types.value_field);
let float32_value =
  field_get(Grist_types.grain_float32, Grist_types.value_field);
let int64_value = field_get(Grist_types.grain_int64, Grist_types.value_field);
let uint64_value =
  field_get(Grist_types.grain_uint64, Grist_types.value_field);
let float64_value =
  field_get(Grist_types.grain_float64, Grist_types.value_field);
let rational_numerator =
  field_get(Grist_types.grain_rational, Grist_types.numerator_field);
let rational_denominator =
  field_get(Grist_types.grain_rational, Grist_types.denominator_field);

let load_field = (env, arg, {cast, access}, repr) => {
  compile_imm_then(env, cast, arg);
  emit_located(env, access);
  Value(repr);
};

let load_array_length = (env, arg, field) => {
  ignore(load_field(env, arg, field, WasmRef));
  emit_located(env, array_len);
  Value(WasmI32);
};

let store_field = (env, target, {cast, access}, value) => {
  compile_imm_then(env, cast, target);
  ignore(compile_imm(env, value));
  emit_located(env, access);
  compile_void(env);
};

let compile_adt_op = (env, adt, op) =>
  switch (op) {
  | MAdtGet(index) =>
    compile_element_get(env, adt, cast_variant, get_variant_data, index)
  | MAdtGetTag => load_field(env, adt, variant_tag, WasmRef)
  };

let compile_closure_op = (env, closure, op) =>
  switch (op) {
  | MClosureSetFuncRef(id, args, results) =>
    let closure_type = closure_type(env, args, results);
    compile_imm_then(env, closure_type.cast, closure);
    emit(env, RefFunc(function_name(env, id)));
    emit_located(env, closure_type.set_func);
    NoValue;
  };

let call_panic_handler = (env, compile_exception) =>
  switch (env.dependency.compilation_mode) {
  | Runtime => emit_located(env, unreachable)
  | Normal =>
    emit(
      env,
      GlobalGet(resolve_global(env.module_env, panic_with_exception_name)),
    );
    compile_exception();
    emit(
      env,
      Call(resolve_func(env.module_env, panic_with_exception_name)),
    );
  };

let error_constructor_stamp = (error: Runtime_errors.grain_error) =>
  switch (error) {
  | MatchFailure => Builtin_types.ident_match_failure.stamp
  | IndexOutOfBounds => Builtin_types.ident_index_out_of_bounds.stamp
  | IndexNonInteger => Builtin_types.ident_index_non_integer.stamp
  };

let simple_number = (env, n) =>
  ignore(compile_const(env, MConstSimpleNumber(Int32.of_int(n))));

let compile_error = (env, error, args) => {
  call_panic_handler(
    env,
    () => {
      emit_located(env, adt_tag);
      emit_located(env, i32_zero);
      compile_elements(env, args);
      simple_number(env, 0);
      simple_number(env, Path.stamp(Builtin_types.path_exception));
      simple_number(env, error_constructor_stamp(error));
      emit_located(env, new_variant);
    },
  );
  Value(WasmRef);
};

let raise_runtime_error = (env, error) => {
  ignore(compile_error(env, error, []));
  emit_located(env, drop);
};

let emit_if = (env, ~ty=Grist.void, then_, else_) =>
  emit(
    env,
    If({
      label: Builder.fresh_label(env.builder),
      ty,
      then_,
      else_,
    }),
  );

let runtime_error_block = (env, error) =>
  fst(
    Builder.with_block(env.builder, () => raise_runtime_error(env, error)),
  );

let resolve_index = (env, ~elements_slot, index) => {
  let index_slot = swap_slot(env, swap_i32_offset);
  let length_slot = swap_slot(env, swap_i32_offset + 1);
  let (not_simple_integer, ()) =
    Builder.with_block(
      env.builder,
      () => {
        compile_imm_then(env, test_int64, index);
        compile_imm_then(env, test_big_int, index);
        emit_located(env, i32_or);
        emit_if(
          env,
          runtime_error_block(env, IndexOutOfBounds),
          runtime_error_block(env, IndexNonInteger),
        );
      },
    );
  compile_imm_then(env, test_value, index);
  emit_if(env, not_simple_integer, []);
  ignore(compile_imm(env, index));
  untag_number(env);
  emit_located(env, local_set(index_slot));
  emit_located(env, local_get(elements_slot));
  emit_located(env, cast_any_array);
  emit_located(env, array_len);
  emit_located(env, local_set(length_slot));
  emit_located(env, local_get(index_slot));
  emit_located(env, i32_zero);
  emit_located(env, i32_lt_s);
  emit_if(
    env,
    [
      local_get(index_slot),
      local_get(length_slot),
      i32_add,
      local_set(index_slot),
    ],
    [],
  );
  emit_located(env, local_get(length_slot));
  emit_located(env, local_get(index_slot));
  emit_located(env, i32_le_u);
  emit_if(env, runtime_error_block(env, IndexOutOfBounds), []);
  emit_located(env, local_get(index_slot));
};

let compile_array_op = (env, array, op) => {
  let load_elements = () => {
    compile_imm_then(env, cast_array, array);
    emit_located(env, get_array_data);
  };
  let load_element_index = index => {
    let elements_slot = swap_slot(env, swap_ref_offset);
    load_elements();
    emit_located(env, local_set(elements_slot));
    emit_located(env, local_get(elements_slot));
    emit_located(env, cast_any_array);
    resolve_index(env, ~elements_slot, index);
  };
  switch (op) {
  | MArrayLength =>
    load_elements();
    emit_located(env, array_len);
    emit_located(env, i32_one);
    emit_located(env, i32_shl);
    emit_located(env, i32_one);
    emit_located(env, i32_or);
    emit_located(env, ref_i31);
    Value(WasmRef);
  | MArrayGet(index) =>
    load_element_index(index);
    emit_located(env, get_any_element);
    Value(WasmRef);
  | MArraySet(index, value) =>
    load_element_index(index);
    ignore(compile_imm(env, value));
    emit_located(env, set_any_element);
    compile_void(env);
  };
};

type wasm_array = {
  array_cast: Grist.located,
  get_signed: Grist.located,
  get_unsigned: Grist.located,
  set: Grist.located,
  fill: Grist.located,
  copy: Grist.located,
  element_repr: Types.wasm_repr,
};

let wasm_array = (~packed=false, name, element_repr) => {
  array_cast: cast_to(name),
  get_signed: located(packed ? ArrayGetS(name) : ArrayGet(name)),
  get_unsigned: located(packed ? ArrayGetU(name) : ArrayGet(name)),
  set: located(ArraySet(name)),
  fill: located(ArrayFill(name)),
  copy:
    located(
      ArrayCopy({
        dst: name,
        src: name,
      }),
    ),
  element_repr,
};

let i8_wasm_array =
  wasm_array(~packed=true, Grist_types.array_mut_i8, WasmI32);
let i64_wasm_array = wasm_array(Grist_types.array_mut_i64, WasmI64);
let any_wasm_array = wasm_array(Grist_types.array_mut_any, WasmRef);

let wasm_array_of_type = (array_type: wasm_array_type) =>
  switch (array_type) {
  | Wasm_packed_i8 => i8_wasm_array
  | Wasm_int64 => i64_wasm_array
  | Wasm_any => any_wasm_array
  };

let tag_short_value = (env, arg, tag) => {
  ignore(compile_imm(env, arg));
  emit_located(env, i32_eight);
  emit_located(env, i32_shl);
  emit_located(env, i32_const(tag));
  emit_located(env, i32_xor);
  emit_located(env, ref_i31);
  Value(WasmRef);
};

let untag_short_value = (env, arg) => {
  compile_imm_then(env, cast_i31, arg);
  emit_located(env, i31_get_s);
  emit_located(env, i32_eight);
  emit_located(env, i32_shr_s);
  Value(WasmI32);
};

let allocate_uninitialized_byte_like = (env, tag, new_byte_like, size) => {
  emit_located(env, tag);
  emit_located(env, i32_zero);
  ignore(compile_imm(env, size));
  emit_located(env, new_i8_array);
  emit_located(env, new_byte_like);
  Value(WasmRef);
};

let box_value = (env, tag, arg, new_boxed) => {
  emit_located(env, tag);
  ignore(compile_imm(env, arg));
  emit_located(env, new_boxed);
  Value(WasmRef);
};

let box_number = (env, number_tag, arg, new_number) => {
  emit_located(env, boxed_number_type_tag);
  emit_located(env, number_tag);
  ignore(compile_imm(env, arg));
  emit_located(env, new_number);
  Value(WasmRef);
};

let compile_i31_binop = (env, binop, left, right) => {
  compile_imm_then(env, cast_i31, left);
  emit_located(env, i31_get_u);
  compile_imm_then(env, cast_i31, right);
  emit_located(env, i31_get_u);
  emit_located(env, binop);
  emit_located(env, ref_i31);
  Value(WasmRef);
};

let compile_wasm_op = (env, wasm_op, ret_type: wasm_prim_type) => {
  emit(env, Grist_prim.instr_of_op(wasm_op));
  switch (ret_type) {
  | Grain_bool => encode_bool(env)
  | Wasm_int32 => Value(WasmI32)
  | Wasm_int64 => Value(WasmI64)
  | Wasm_float32 => Value(WasmF32)
  | Wasm_float64 => Value(WasmF64)
  };
};

let memory_offset = offset =>
  Int64.logand(Int64.of_int32(offset), 0xFFFFFFFFL);

let compile_address = (env, pointer, offset) => {
  ignore(compile_imm(env, pointer));
  switch (offset.immediate_desc) {
  | MImmConst(MConstWasmI32(offset)) => memory_offset(offset)
  | _ =>
    ignore(compile_imm(env, offset));
    emit_located(env, i32_add);
    0L;
  };
};

let compile_load = (env, op: Grist.loadop, repr, pointer, offset) => {
  let offset = compile_address(env, pointer, offset);
  emit(
    env,
    Load({
      op,
      memory: memory_name,
      offset,
      align: None,
    }),
  );
  Value(repr);
};

let i32_load_op = (~sz, ~signed): Grist.loadop => {
  let sx: Grist.sx = signed ? S : U;
  switch (sz) {
  | 1 => I32Load8(sx)
  | 2 => I32Load16(sx)
  | 4 => I32Load
  | _ => failwith("Impossible: invalid i32 load size")
  };
};

let i64_load_op = (~sz, ~signed): Grist.loadop => {
  let sx: Grist.sx = signed ? S : U;
  switch (sz) {
  | 1 => I64Load8(sx)
  | 2 => I64Load16(sx)
  | 4 => I64Load32(sx)
  | 8 => I64Load
  | _ => failwith("Impossible: invalid i64 load size")
  };
};

let i32_store_op = (~sz): Grist.storeop =>
  switch (sz) {
  | 1 => I32Store8
  | 2 => I32Store16
  | 4 => I32Store
  | _ => failwith("Impossible: invalid i32 store size")
  };

let i64_store_op = (~sz): Grist.storeop =>
  switch (sz) {
  | 1 => I64Store8
  | 2 => I64Store16
  | 4 => I64Store32
  | 8 => I64Store
  | _ => failwith("Impossible: invalid i64 store size")
  };

let compile_store_prim = (env, op, pointer, value, offset) => {
  let offset = compile_address(env, pointer, offset);
  ignore(compile_imm(env, value));
  emit(
    env,
    Store({
      op,
      memory: memory_name,
      offset,
      align: None,
    }),
  );
  compile_void(env);
};

let compile_prim0 = (env, prim) =>
  switch (prim) {
  | HeapStart =>
    emit_located(env, get_heap_start);
    Value(WasmI32);
  | HeapTypeMetadata =>
    emit_located(env, get_metadata_ptr);
    Value(WasmI32);
  | WasmMemorySize =>
    emit_located(env, memory_size);
    Value(WasmI32);
  | Unreachable =>
    emit_located(env, unreachable);
    Diverges;
  };

let compile_prim1 = (env, prim, arg) =>
  switch (prim) {
  | AllocateTuple =>
    emit_located(env, tuple_tag);
    emit_located(env, i32_zero);
    emit_located(env, i32_zero);
    emit_located(env, ref_i31);
    ignore(compile_imm(env, arg));
    emit_located(env, new_any_array);
    emit_located(env, new_tuple);
    Value(WasmRef);
  | AllocateBytes =>
    allocate_uninitialized_byte_like(env, bytes_tag, new_bytes, arg)
  | AllocateString =>
    allocate_uninitialized_byte_like(env, string_tag, new_string, arg)
  | AllocateBigInt =>
    emit_located(env, boxed_number_type_tag);
    emit_located(env, big_int_number_tag);
    emit_located(env, i32_zero);
    emit_located(env, i64_zero);
    ignore(compile_imm(env, arg));
    emit_located(env, new_i64_array);
    emit_located(env, new_big_int);
    Value(WasmRef);
  | NewInt32 => box_value(env, int32_tag, arg, new_int32)
  | NewFloat32 => box_value(env, float32_tag, arg, new_float32)
  | NewUint32 => box_value(env, uint32_tag, arg, new_uint32)
  | NewUint64 => box_value(env, uint64_tag, arg, new_uint64)
  | NewInt64 => box_number(env, int64_number_tag, arg, new_int64)
  | NewFloat64 => box_number(env, float64_number_tag, arg, new_float64)
  | LoadRecordTypeHash => load_field(env, arg, record_type_hash, WasmRef)
  | LoadVariantTypeHash => load_field(env, arg, variant_type_hash, WasmRef)
  | LoadRecordTypeId => load_field(env, arg, record_type_id, WasmRef)
  | LoadVariantTypeId => load_field(env, arg, variant_type_id, WasmRef)
  | LoadAdtVariant => load_field(env, arg, variant_tag, WasmRef)
  | LoadValueTag => load_field(env, arg, value_tag, WasmI32)
  | LoadCycleMarker => load_field(env, arg, cycle_marker, WasmI32)
  | StringSize => load_array_length(env, arg, string_data)
  | BytesSize => load_array_length(env, arg, bytes_data)
  | BigIntSize => load_array_length(env, arg, big_int_limbs)
  | BigIntFlags => load_field(env, arg, big_int_flags, WasmI32)
  | StringArrayRef => load_field(env, arg, string_data, WasmRef)
  | BytesArrayRef => load_field(env, arg, bytes_data, WasmRef)
  | CompoundValueArrayRef => load_field(env, arg, compound_data, WasmRef)
  | BigIntArrayRef => load_field(env, arg, big_int_limbs, WasmRef)
  | TagSimpleNumber =>
    ignore(compile_imm(env, arg));
    emit_located(env, i32_one);
    emit_located(env, i32_shl);
    emit_located(env, i32_one);
    emit_located(env, i32_xor);
    emit_located(env, ref_i31);
    Value(WasmRef);
  | UntagSimpleNumber =>
    ignore(compile_imm(env, arg));
    untag_number(env);
    Value(WasmI32);
  | TagChar => tag_short_value(env, arg, 0b10)
  | TagInt8 => tag_short_value(env, arg, 0b1010)
  | TagInt16 => tag_short_value(env, arg, 0b10010)
  | TagUint8 => tag_short_value(env, arg, 0b11010)
  | TagUint16 => tag_short_value(env, arg, 0b100010)
  | UntagChar
  | UntagInt8
  | UntagInt16
  | UntagUint8
  | UntagUint16 => untag_short_value(env, arg)
  | BoxedNumberTag => load_field(env, arg, number_tag, WasmI32)
  | BoxedInt32Value => load_field(env, arg, int32_value, WasmI32)
  | BoxedUint32Value => load_field(env, arg, uint32_value, WasmI32)
  | BoxedFloat32Value => load_field(env, arg, float32_value, WasmF32)
  | BoxedInt64Value => load_field(env, arg, int64_value, WasmI64)
  | BoxedUint64Value => load_field(env, arg, uint64_value, WasmI64)
  | BoxedFloat64Value => load_field(env, arg, float64_value, WasmF64)
  | BoxedRationalNumerator =>
    load_field(env, arg, rational_numerator, WasmRef)
  | BoxedRationalDenominator =>
    load_field(env, arg, rational_denominator, WasmRef)
  | IsRefI31 =>
    compile_imm_then(env, test_i31, arg);
    encode_bool(env);
  | IsGrainHeapValue =>
    compile_imm_then(env, test_value, arg);
    encode_bool(env);
  | I31Get({signed}) =>
    compile_imm_then(env, cast_i31, arg);
    emit_located(env, signed ? i31_get_s : i31_get_u);
    Value(WasmI32);
  | I31Make =>
    ignore(compile_imm(env, arg));
    emit_located(env, ref_i31);
    Value(WasmRef);
  | Not =>
    compile_imm_then(env, cast_i31, arg);
    emit_located(env, i31_get_u);
    emit_located(env, not_bit);
    emit_located(env, i32_xor);
    emit_located(env, ref_i31);
    Value(WasmRef);
  | Ignore =>
    drop_value(env, compile_imm(env, arg));
    compile_void(env);
  | ArrayLength => compile_array_op(env, arg, MArrayLength)
  | Throw =>
    call_panic_handler(env, () => ignore(compile_imm(env, arg)));
    emit_located(env, drop);
    emit_located(env, unreachable);
    Diverges;
  | WasmFromGrain
  | WasmToGrain => compile_imm(env, arg)
  | WasmRefArrayLen =>
    compile_imm_then(env, cast_wasm_array, arg);
    emit_located(env, array_len);
    Value(WasmI32);
  | WasmMemoryGrow =>
    ignore(compile_imm(env, arg));
    emit_located(env, memory_grow);
    Value(WasmI32);
  | WasmUnaryI32({wasm_op, ret_type})
  | WasmUnaryI64({wasm_op, ret_type})
  | WasmUnaryF32({wasm_op, ret_type})
  | WasmUnaryF64({wasm_op, ret_type}) =>
    ignore(compile_imm(env, arg));
    compile_wasm_op(env, wasm_op, ret_type);
  | Magic
  | Assert
  | BuiltinId
  | Box
  | Unbox
  | BoxBind
  | UnboxBind =>
    failwith("Impossible: primitive eliminated before code generation")
  };

let compile_prim2 = (env, prim, arg1, arg2) =>
  switch (prim) {
  | And => compile_i31_binop(env, i32_and, arg1, arg2)
  | Or => compile_i31_binop(env, i32_or, arg1, arg2)
  | Eq =>
    emit(env, GlobalGet(resolve_global(env.module_env, equal_name)));
    ignore(compile_imm(env, arg1));
    ignore(compile_imm(env, arg2));
    emit(env, Call(resolve_func(env.module_env, equal_name)));
    Value(WasmRef);
  | Is =>
    compile_imm_then(env, cast_eq, arg1);
    compile_imm_then(env, cast_eq, arg2);
    emit_located(env, ref_eq);
    encode_bool(env);
  | AllocateArray =>
    emit_located(env, array_tag);
    emit_located(env, i32_zero);
    ignore(compile_imm(env, arg2));
    ignore(compile_imm(env, arg1));
    emit_located(env, new_any_array);
    emit_located(env, new_array);
    Value(WasmRef);
  | AllocateWasmArrayAnyRef =>
    ignore(compile_imm(env, arg2));
    ignore(compile_imm(env, arg1));
    emit_located(env, new_any_array);
    Value(WasmRef);
  | NewRational =>
    emit_located(env, boxed_number_type_tag);
    emit_located(env, rational_number_tag);
    ignore(compile_imm(env, arg1));
    ignore(compile_imm(env, arg2));
    emit_located(env, new_rational);
    Value(WasmRef);
  | StoreCycleMarker => store_field(env, arg1, set_cycle_marker, arg2)
  | BigIntSetFlags => store_field(env, arg1, set_big_int_flags, arg2)
  | WasmRefArrayGet({array_type, signed}) =>
    let wasm_array = wasm_array_of_type(array_type);
    compile_imm_then(env, wasm_array.array_cast, arg1);
    ignore(compile_imm(env, arg2));
    emit_located(
      env,
      signed ? wasm_array.get_signed : wasm_array.get_unsigned,
    );
    Value(wasm_array.element_repr);
  | WasmLoadI32({sz, signed}) =>
    compile_load(env, i32_load_op(~sz, ~signed), WasmI32, arg1, arg2)
  | WasmLoadI64({sz, signed}) =>
    compile_load(env, i64_load_op(~sz, ~signed), WasmI64, arg1, arg2)
  | WasmLoadF32 => compile_load(env, F32Load, WasmF32, arg1, arg2)
  | WasmLoadF64 => compile_load(env, F64Load, WasmF64, arg1, arg2)
  | WasmBinaryI32({wasm_op, ret_type})
  | WasmBinaryI64({wasm_op, ret_type})
  | WasmBinaryF32({wasm_op, ret_type})
  | WasmBinaryF64({wasm_op, ret_type}) =>
    ignore(compile_imm(env, arg1));
    ignore(compile_imm(env, arg2));
    compile_wasm_op(env, wasm_op, ret_type);
  };

let compile_primn = (env, prim, args) =>
  switch (prim, args) {
  | (WasmStoreI32({sz}), [pointer, value, offset]) =>
    compile_store_prim(env, i32_store_op(~sz), pointer, value, offset)
  | (WasmStoreI64({sz}), [pointer, value, offset]) =>
    compile_store_prim(env, i64_store_op(~sz), pointer, value, offset)
  | (WasmStoreF32, [pointer, value, offset]) =>
    compile_store_prim(env, F32Store, pointer, value, offset)
  | (WasmStoreF64, [pointer, value, offset]) =>
    compile_store_prim(env, F64Store, pointer, value, offset)
  | (WasmMemoryCopy, [destination, source, size]) =>
    compile_args(env, [destination, source, size]);
    emit_located(env, memory_copy);
    compile_void(env);
  | (WasmMemoryFill, [destination, value, size]) =>
    compile_args(env, [destination, value, size]);
    emit_located(env, memory_fill);
    compile_void(env);
  | (WasmRefArraySet({array_type}), [array, index, value]) =>
    let wasm_array = wasm_array_of_type(array_type);
    compile_imm_then(env, wasm_array.array_cast, array);
    ignore(compile_imm(env, index));
    ignore(compile_imm(env, value));
    emit_located(env, wasm_array.set);
    compile_void(env);
  | (
      WasmRefArrayCopy({array_type}),
      [destination, destination_offset, source, source_offset, size],
    ) =>
    let wasm_array = wasm_array_of_type(array_type);
    compile_imm_then(env, wasm_array.array_cast, destination);
    ignore(compile_imm(env, destination_offset));
    compile_imm_then(env, wasm_array.array_cast, source);
    ignore(compile_imm(env, source_offset));
    ignore(compile_imm(env, size));
    emit_located(env, wasm_array.copy);
    compile_void(env);
  | (WasmRefArrayFill({array_type}), [array, offset, value, size]) =>
    let wasm_array = wasm_array_of_type(array_type);
    compile_imm_then(env, wasm_array.array_cast, array);
    ignore(compile_imm(env, offset));
    ignore(compile_imm(env, value));
    ignore(compile_imm(env, size));
    emit_located(env, wasm_array.fill);
    compile_void(env);
  | (AllocateAdt, [elements, type_hash, type_id, variant]) =>
    emit_located(env, adt_tag);
    emit_located(env, i32_zero);
    compile_imm_then(env, cast_any_array, elements);
    compile_imm_then(env, cast_i31, type_hash);
    compile_imm_then(env, cast_i31, type_id);
    compile_imm_then(env, cast_i31, variant);
    emit_located(env, new_variant);
    Value(WasmRef);
  | (AllocateRecord, [elements, type_hash, type_id]) =>
    emit_located(env, record_tag);
    emit_located(env, i32_zero);
    compile_imm_then(env, cast_any_array, elements);
    compile_imm_then(env, cast_i31, type_hash);
    compile_imm_then(env, cast_i31, type_id);
    emit_located(env, new_record);
    Value(WasmRef);
  | (
      WasmStoreI32(_) | WasmStoreI64(_) | WasmStoreF32 | WasmStoreF64 |
      WasmMemoryCopy |
      WasmMemoryFill |
      WasmRefArraySet(_) |
      WasmRefArrayCopy(_) |
      WasmRefArrayFill(_) |
      AllocateAdt |
      AllocateRecord,
      _,
    ) =>
    failwith("Impossible: wrong number of primitive arguments")
  };

let call_outcome = results =>
  switch (results) {
  | [] => NoValue
  | [result] => Value(Grist_types.repr_of_allocation_type(result))
  | _ => failwith("Impossible: multi-value call")
  };

let finish_call = (env, ~tail, ~call, ~return_call, results) =>
  if (!tail) {
    emit_located(env, call);
    call_outcome(results);
  } else if (Config.no_tail_call^) {
    emit_located(env, call);
    emit_located(env, return);
    Diverges;
  } else {
    emit_located(env, return_call);
    Diverges;
  };

let known_callee = (env, func) =>
  switch (Hashtbl.find_opt(env.dependency.known_callees, func)) {
  | Some(callee) => callee
  | None =>
    let resolved =
      resolve_func(env.module_env, linked_name(env.dependency, func));
    let callee = {
      call: located(Call(resolved)),
      return_call: located(ReturnCall(resolved)),
    };
    Hashtbl.add(env.dependency.known_callees, func, callee);
    callee;
  };

let call_known = (env, ~tail, func, closure, (_, results), args) => {
  ignore(compile_imm(env, closure));
  compile_args(env, args);
  let {call, return_call} = known_callee(env, func);
  finish_call(env, ~tail, ~call, ~return_call, results);
};

let call_indirect = (env, ~tail, func, (params, results), args) => {
  let closure_type =
    closure_type(env, [Types.GrainValue, ...params], results);
  let closure_slot = swap_slot(env, swap_ref_offset);
  ignore(compile_imm(env, func));
  emit_located(env, local_set(closure_slot));
  emit_located(env, local_get(closure_slot));
  compile_args(env, args);
  emit_located(env, local_get(closure_slot));
  emit_located(env, closure_type.cast);
  emit_located(env, closure_type.get_func);
  finish_call(
    env,
    ~tail,
    ~call=closure_type.call_func,
    ~return_call=closure_type.return_call_func,
    results,
  );
};

let call_raw = (env, func, results, args) => {
  let func_name = linked_name(env.dependency, func);
  let resolved_name = resolve_func(env.module_env, func_name);
  if (resolved_name == func_name) {
    compile_args(env, args);
    emit(env, Call(func));
  } else if (Hashtbl.mem(env.module_env.deduplicated_imports, func_name)) {
    compile_args(env, args);
    emit(env, Call(resolved_name));
  } else {
    emit(env, GlobalGet(resolve_global(env.module_env, func_name)));
    compile_args(env, args);
    emit(env, Call(resolved_name));
  };
  call_outcome(results);
};

let join_arms = (then_outcome, else_outcome) =>
  switch (then_outcome, else_outcome) {
  | (Value(repr), _)
  | (_, Value(repr)) => Value(repr)
  | (Diverges, Diverges) => Diverges
  | _ => NoValue
  };

let block_type = outcome =>
  switch (outcome) {
  | Value(repr) => Grist_types.block_type_of_repr(repr)
  | NoValue
  | Diverges => Grist.void
  };

let rec compile_block = (env, block) => {
  let rec compile_rest = (diverged, instrs) =>
    switch (instrs) {
    | [] => diverged ? Diverges : NoValue
    | [last] =>
      switch (compile_instr(env, last)) {
      | NoValue when diverged => Diverges
      | outcome => outcome
      }
    | [instr, ...rest] =>
      let outcome = compile_instr(env, instr);
      drop_value(env, outcome);
      compile_rest(diverged || outcome == Diverges, rest);
    };
  compile_rest(false, block);
}

and compile_nested_block = (env, block) =>
  Builder.with_block(env.builder, () => compile_block(env, block))

and compile_instr = (env, instr) =>
  if (Config.dwarf^) {
    let enclosing_loc = env.builder.loc;
    env.builder.loc =
      Option.value(
        ~default=enclosing_loc,
        source_loc(env.locations[instr.instr_loc]),
      );
    let outcome = compile_instr_desc(env, instr);
    env.builder.loc = enclosing_loc;
    outcome;
  } else {
    compile_instr_desc(env, instr);
  }

and compile_instr_desc = (env, instr) =>
  switch (instr.instr_desc) {
  | MImmediate(immediate) => compile_imm(env, immediate)
  | MDrop(arg) =>
    switch (compile_instr(env, arg)) {
    | Value(_) =>
      emit_located(env, drop);
      NoValue;
    | NoValue => NoValue
    | Diverges => Diverges
    }
  | MSet(binding, value) =>
    ignore(compile_instr(env, value));
    compile_bind_set(env, binding);
    compile_void(env);
  | MStore(binds) =>
    compile_store(env, binds);
    NoValue;
  | MIf(cond, then_block, else_block) =>
    compile_if(env, cond, then_block, else_block)
  | MFor(cond, inc, body) => compile_for(env, cond, inc, body)
  | MContinue =>
    switch (env.loops) {
    | [{continue_label}, ..._] =>
      emit(env, Br(continue_label));
      Diverges;
    | [] => failwith("Impossible: continue outside of a loop")
    }
  | MBreak =>
    switch (env.loops) {
    | [{break_label}, ..._] =>
      ignore(compile_void(env));
      emit(env, Br(break_label));
      Diverges;
    | [] => failwith("Impossible: break outside of a loop")
    }
  | MReturn(value) =>
    switch (value) {
    | Some(value) => ignore(compile_imm(env, value))
    | None => ignore(compile_void(env))
    };
    emit_located(env, return);
    Diverges;
  | MSwitch(arg, branches, default, allocation_type) =>
    compile_switch(env, arg, branches, default, allocation_type)
  | MCallKnown({func, closure, func_type, args}) =>
    call_known(env, ~tail=false, func, closure, func_type, args)
  | MReturnCallKnown({func, closure, func_type, args}) =>
    call_known(env, ~tail=true, func, closure, func_type, args)
  | MCallIndirect({func, func_type, args}) =>
    call_indirect(env, ~tail=false, func, func_type, args)
  | MReturnCallIndirect({func, func_type, args}) =>
    call_indirect(env, ~tail=true, func, func_type, args)
  | MCallRaw({func, func_type: (_, results), args}) =>
    call_raw(env, func, results, args)
  | MAllocate(allocation) => compile_allocation(env, allocation)
  | MPrim0(prim) => compile_prim0(env, prim)
  | MPrim1(prim, arg) => compile_prim1(env, prim, arg)
  | MPrim2(prim, arg1, arg2) => compile_prim2(env, prim, arg1, arg2)
  | MPrimN(prim, args) => compile_primn(env, prim, args)
  | MTupleOp(op, tuple) => compile_tuple_op(env, tuple, op)
  | MBoxOp(op, box) => compile_box_op(env, box, op)
  | MArrayOp(op, array) => compile_array_op(env, array, op)
  | MAdtOp(op, adt) => compile_adt_op(env, adt, op)
  | MRecordOp(op, record) => compile_record_op(env, record, op)
  | MClosureOp(op, closure) => compile_closure_op(env, closure, op)
  | MError(error, args) => compile_error(env, error, args)
  }

and compile_store = (env, binds) => {
  List.iter(
    ((binding, value)) => {
      switch (value.instr_desc) {
      | MAllocate(MClosure(closure_data)) =>
        ignore(allocate_closure(env, ~patched_later=true, closure_data))
      | _ => ignore(compile_instr(env, value))
      };
      compile_bind_set(env, binding);
    },
    binds,
  );
  List.iter(
    ((binding, value)) =>
      switch (value.instr_desc) {
      | MAllocate(MClosure({variables})) =>
        List.iteri(
          (index, variable) => {
            ignore(compile_bind_get(env, binding));
            emit_located(env, cast_closure);
            emit_located(env, get_closure_data);
            emit_located(env, i32_const(index));
            ignore(compile_imm(env, variable));
            emit_located(env, set_any_element);
          },
          variables,
        )
      | _ => ()
      },
    binds,
  );
}

and compile_if = (env, cond, then_block, else_block) => {
  ignore(compile_imm(env, cond));
  decode_bool(env);
  let (then_, then_outcome) = compile_nested_block(env, then_block);
  let (else_, else_outcome) = compile_nested_block(env, else_block);
  let outcome = join_arms(then_outcome, else_outcome);
  emit_if(env, ~ty=block_type(outcome), then_, else_);
  if (outcome == Diverges) {
    emit_located(env, unreachable);
  };
  outcome;
}

and compile_for = (env, cond, inc, body) => {
  let break_label = Builder.fresh_label(env.builder);
  let loop_label = Builder.fresh_label(env.builder);
  let continue_label = Builder.fresh_label(env.builder);
  let body_env = {
    ...env,
    loops: [
      {
        continue_label,
        break_label,
      },
      ...env.loops,
    ],
  };
  let (loop_body, ()) =
    Builder.with_block(
      env.builder,
      () => {
        switch (cond) {
        | Some(cond) =>
          ignore(compile_void(env));
          ignore(compile_block(env, cond));
          decode_bool(env);
          emit_located(env, i32_eqz);
          emit(env, BrIf(break_label));
          emit_located(env, drop);
        | None => ()
        };
        let (continue_body, ()) =
          Builder.with_block(env.builder, () =>
            drop_value(env, compile_block(body_env, body))
          );
        emit(
          env,
          Block({
            label: continue_label,
            ty: Grist.void,
            body: continue_body,
          }),
        );
        switch (inc) {
        | Some(inc) => drop_value(env, compile_block(env, inc))
        | None => ()
        };
        emit(env, Br(loop_label));
      },
    );
  emit(
    env,
    Block({
      label: break_label,
      ty: Grist_types.returns_ref_any,
      body: [
        located(
          Loop({
            label: loop_label,
            ty: Grist.void,
            body: loop_body,
          }),
        ),
        void_bits,
        ref_i31,
      ],
    }),
  );
  Value(WasmRef);
}

and compile_switch = (env, arg, branches, default, allocation_type) => {
  let repr = Grist_types.repr_of_allocation_type(allocation_type);
  let outer_label = Builder.fresh_label(env.builder);
  let default_label = Builder.fresh_label(env.builder);
  let labelled_branches =
    List.map(
      ((tag, body)) => (tag, Builder.fresh_label(env.builder), body),
      branches,
    );
  let targets = Array.make(List.length(branches) + 1, default_label);
  List.iter(
    ((tag, label, _)) => {
      let tag = Int32.to_int(tag);
      if (tag >= 0 && tag < Array.length(targets)) {
        targets[tag] = label;
      };
    },
    labelled_branches,
  );
  let branch_to_outer = body => {
    ignore(compile_block(env, body));
    emit(env, Br(outer_label));
  };
  let rec nest = branches =>
    switch (branches) {
    | [] =>
      let (dispatch, ()) =
        Builder.with_block(
          env.builder,
          () => {
            ignore(compile_imm(env, arg));
            untag_number(env);
            emit(
              env,
              BrTable({
                labels: Array.to_list(targets),
                default: default_label,
              }),
            );
          },
        );
      emit(
        env,
        Block({
          label: default_label,
          ty: Grist.void,
          body: dispatch,
        }),
      );
      branch_to_outer(default);
    | [(_, label, body), ...rest] =>
      let (inner, ()) = Builder.with_block(env.builder, () => nest(rest));
      emit(
        env,
        Block({
          label,
          ty: Grist.void,
          body: inner,
        }),
      );
      branch_to_outer(body);
    };
  let (switch_body, ()) =
    Builder.with_block(env.builder, () => nest(labelled_branches));
  emit(
    env,
    Block({
      label: outer_label,
      ty: Grist_types.block_type_of_repr(repr),
      body: switch_body,
    }),
  );
  Value(repr);
};

let declare_locals = (repr, count, first, locals) => {
  let rec declare = (count, locals) =>
    if (count == 0) {
      locals;
    } else {
      declare(
        count - 1,
        [Builder.local_declaration(repr, first + count - 1), ...locals],
      );
    };
  declare(count, locals);
};

let swap_locals = swap_slots => {
  let assigned = ref([]);
  Array.iteri(
    (offset, slot) =>
      switch (slot) {
      | Some(slot) => assigned := [(slot, swap_reprs[offset]), ...assigned^]
      | None => ()
      },
    swap_slots.assigned,
  );
  List.map(
    ((slot, repr)) => Builder.local_declaration(repr, slot),
    List.sort(compare, assigned^),
  );
};

let function_locals = (~num_args, ~num_closure_args, env, stack_size) => {
  let {ref_start, i32_start, i64_start, f32_start, f64_start, _} =
    env.slot_starts;
  swap_locals(env.swap_slots)
  |> declare_locals(WasmF64, stack_size.stack_size_f64, f64_start)
  |> declare_locals(WasmF32, stack_size.stack_size_f32, f32_start)
  |> declare_locals(WasmI64, stack_size.stack_size_i64, i64_start)
  |> declare_locals(WasmI32, stack_size.stack_size_i32, i32_start)
  |> declare_locals(WasmRef, stack_size.stack_size_ref, ref_start)
  |> declare_locals(WasmRef, num_closure_args, num_args);
};

let function_params = args =>
  List.mapi(
    (index, arg) =>
      Builder.local_declaration(
        Grist_types.repr_of_allocation_type(arg),
        index,
      ),
    args,
  );

let unpack_closure = env =>
  for (slot in 0 to env.num_closure_args - 1) {
    emit_located(env, local_get(0));
    emit_located(env, cast_closure);
    emit_located(env, get_closure_data);
    emit_located(env, i32_const(slot));
    emit_located(env, get_any_element);
    emit_located(env, local_set(env.num_args + slot));
  };

let function_type = (module_env, plan: function_plan) =>
  Grist_types.function_type(
    module_env.types,
    Grist_types.signature_of_allocation_types(plan.args, plan.results),
  );

let declare_function = (module_env, plan: function_plan): Grist.funcdecl => {
  declared_name: plan.symbol,
  declared_type: Some(function_type(module_env, plan)),
  declared_params:
    List.map(Grist_types.valtype_of_allocation_type, plan.args),
  declared_results:
    List.map(Grist_types.valtype_of_allocation_type, plan.results),
};

let with_source_names = (env, plan: function_plan, func: Grist.func) => {
  let names_by_slot = Hashtbl.create(16);
  List.iter(
    ({local_binding, local_ident}) =>
      Hashtbl.replace(
        names_by_slot,
        local_slot(env, local_binding),
        Ident.name(local_ident),
      ),
    plan.local_names,
  );
  let with_source_name = (slot, (symbol: Grist.symbol, valtype)) => (
    switch (Hashtbl.find_opt(names_by_slot, slot)) {
    | Some(name) => {
        ...symbol,
        symbol_source: Some(name),
      }
    | None => {
        ...symbol,
        symbol_generated: true,
      }
    },
    valtype,
  );
  {
    ...func,
    func_name: {
      ...func.func_name,
      symbol_source: plan.source_name,
    },
    func_loc:
      Option.value(
        ~default=Grist.unknown_loc,
        source_loc(plan.locations[plan.loc]),
      ),
    func_params: List.mapi(with_source_name, func.func_params),
    func_locals:
      List.mapi(
        (index, local) => with_source_name(env.num_args + index, local),
        func.func_locals,
      ),
  };
};

let compile_function = (module_env, plan: function_plan): Grist.func => {
  let num_args = List.length(plan.args);
  let num_closure_args = Option.value(~default=0, plan.closure_size);
  let slot_starts =
    slot_starts(~num_args, ~num_closure_args, plan.stack_size);
  let env = {
    module_env,
    dependency: plan.dependency,
    num_args,
    num_closure_args,
    slot_starts,
    swap_slots: {
      assigned: Array.make(Array.length(swap_reprs), None),
      next_slot: slot_starts.swap_start,
    },
    loops: [],
    locations: plan.locations,
    builder: Builder.create(),
  };
  if (Config.dwarf^) {
    env.builder.loc =
      Option.value(
        ~default=Grist.unknown_loc,
        source_loc(plan.locations[plan.loc]),
      );
  };
  unpack_closure(env);
  ignore(compile_block(env, plan.body));
  let func: Grist.func = {
    ...Grist.func0,
    func_name: plan.symbol,
    func_return_label: return_label,
    func_type: Some(function_type(module_env, plan)),
    func_params: function_params(plan.args),
    func_results:
      List.map(Grist_types.valtype_of_allocation_type, plan.results),
    func_locals:
      function_locals(~num_args, ~num_closure_args, env, plan.stack_size),
    func_body: Builder.finish(env.builder),
  };
  Config.dwarf^ ? with_source_names(env, plan, func) : func;
};
