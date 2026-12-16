open Grain_typed;
open Mashtree;
open Grain_utils;

module Grist = Wain_grist;
module Builder = Grist_builder;

exception Invalid_module(string, list(Grist.Diagnostics.t));

type program = {
  dependency: Grist_body.dependency,
  code: mash_code,
};

let import_module_name = (name, kind) =>
  switch (kind) {
  | MImportWasm => name
  | MImportGrain => "GRAIN$MODULE$" ++ name
  };

let import_item_name = (name, kind, import_type) =>
  switch (kind, import_type) {
  | (MImportGrain, MGlobalImport(_)) => "GRAIN$EXPORT$" ++ name
  | _ => name
  };

type import_key = {
  key_module: string,
  key_name: string,
  key_kind: import_kind,
  key_type: import_type,
};

let compile_import =
    (
      module_env: Grist_body.module_env,
      dependency,
      seen_imports,
      reversed_imports,
      {mimp_id, mimp_mod, mimp_name, mimp_type, mimp_kind},
    ) => {
  let key = {
    key_module: import_module_name(mimp_mod, mimp_kind),
    key_name: import_item_name(mimp_name, mimp_kind, mimp_type),
    key_kind: mimp_kind,
    key_type: mimp_type,
  };
  let internal_name = Ident.unique_name(mimp_id);
  switch (Hashtbl.find_opt(seen_imports, key)) {
  | Some(first_name) when mimp_kind == MImportWasm =>
    let linked_name = Grist_body.linked_name(dependency, internal_name);
    switch (mimp_type) {
    | MFuncImport(_) =>
      String_tbl.add(
        module_env.func_import_resolutions,
        linked_name,
        first_name,
      )
    | MGlobalImport(_) =>
      String_tbl.add(
        module_env.global_import_resolutions,
        linked_name,
        first_name,
      )
    };
    String_tbl.replace(module_env.deduplicated_imports, linked_name, ());
    reversed_imports;
  | _ =>
    Hashtbl.add(seen_imports, key, internal_name);
    let import_desc: Grist.import_desc =
      switch (mimp_type) {
      | MFuncImport(params, results) =>
        ImportFunc({
          ty: None,
          exact: false,
          params: List.map(Grist_types.valtype_of_allocation_type, params),
          results: List.map(Grist_types.valtype_of_allocation_type, results),
        })
      | MGlobalImport(allocation_type, mutable_) =>
        ImportGlobal({
          mut: mutable_,
          ty: Grist_types.valtype_of_allocation_type(allocation_type),
        })
      };
    [
      {
        Grist.import_module: key.key_module,
        import_name: key.key_name,
        import_as: Grist.sym(internal_name),
        import_desc,
      },
      ...reversed_imports,
    ];
  };
};

let compile_imports = (module_env, programs) => {
  let seen_imports = Hashtbl.create(64);
  List.rev(
    List.fold_left(
      (reversed_imports, {dependency, code}) =>
        List.fold_left(
          compile_import(module_env, dependency, seen_imports),
          reversed_imports,
          code.imports,
        ),
      [],
      programs,
    ),
  );
};

let const_expr = constant =>
  switch (Comp_utils.encode_constant(constant)) {
  | EncodedI31(bits) => Grist.[ConstI32(bits), ConstRefI31]
  | EncodedI32(bits) => Grist.[ConstI32(bits)]
  | EncodedI64(bits) => Grist.[ConstI64(bits)]
  | EncodedF32(value) => Grist.[ConstF32(value)]
  | EncodedF64(bits) => Grist.[ConstF64Bits(bits)]
  };

let default_const_expr = (allocation_type: Types.allocation_type) =>
  switch (Grist_types.repr_of_allocation_type(allocation_type)) {
  | WasmRef => Grist.[ConstI32(0l), ConstRefI31]
  | WasmI32 => Grist.[ConstI32(0l)]
  | WasmI64 => Grist.[ConstI64(0L)]
  | WasmF32 => Grist.[ConstF32(0.)]
  | WasmF64 => Grist.[ConstF64(0.)]
  };

let compile_global =
    (dependency, {id, mutable_, allocation_type, initial_value})
    : Grist.global => {
  ...Grist.global0,
  global_name:
    Grist.sym(Grist_body.linked_name(dependency, Ident.unique_name(id))),
  global_mut: mutable_,
  global_type: Grist_types.valtype_of_allocation_type(allocation_type),
  global_init:
    switch (initial_value) {
    | Some(initial_value) => const_expr(initial_value)
    | None => default_const_expr(allocation_type)
    },
};

let compile_globals = programs =>
  List.concat_map(
    ({dependency, code}) =>
      List.map(compile_global(dependency), code.globals),
    programs,
  );

let main_name = dependency =>
  Grist_body.linked_name(dependency, Comp_utils.grain_main);

let plan_function =
    (module_env, dependency, func: mash_function): Grist_body.function_plan => {
  declaration:
    Grist_body.declare_function(
      module_env,
      Grist.sym(
        Grist_body.linked_name(dependency, Ident.unique_name(func.id)),
      ),
      func.args,
      func.return_type,
    ),
  dependency,
  args: func.args,
  closure_size: func.closure,
  body: func.body,
  stack_size: func.stack_size,
  source_name: func.name,
  local_names: func.local_names,
  loc: func.func_loc,
};

let plan_main = (module_env, dependency, mash_code): Grist_body.function_plan => {
  declaration:
    Grist_body.declare_function(
      module_env,
      Grist.sym(main_name(dependency)),
      [],
      [Types.GrainValue],
    ),
  dependency,
  args: [],
  closure_size: None,
  body: mash_code.main_body,
  stack_size: mash_code.main_body_stack_size,
  source_name: None,
  local_names: mash_code.main_body_local_names,
  loc: mash_code.prog_loc,
};

let plan_functions = (module_env, programs) => {
  // planning a function names its type, so mains have to be planned last
  let functions =
    List.concat_map(
      ({dependency, code}) =>
        List.map(plan_function(module_env, dependency), code.functions),
      programs,
    );
  let mains =
    List.map(
      ({dependency, code}) => plan_main(module_env, dependency, code),
      programs,
    );
  functions @ mains;
};

type type_metadata = {
  metadata_globals: list(Grist.global),
  metadata_data: option(Grist.data),
  heap_start: int,
};

let round_to_8 = n => Int.logand(n + 7, Int.lognot(7));

let i32_global = (~mutable_=false, name, value): Grist.global => {
  ...Grist.global0,
  global_name: Grist.sym(name),
  global_mut: mutable_,
  global_type: Grist_types.i32,
  global_init: [ConstI32(Int32.of_int(value))],
};

let compile_type_metadata = (linked_program: Linkedtree.linked_program) => {
  let metadata_table =
    if (Config.elide_type_info^) {
      None;
    } else {
      Some(
        Type_metadata.construct_type_metadata_table(
          List.map(
            program => program.signature.cmi_type_metadata,
            linked_program.programs,
          ),
        ),
      );
    };
  let runtime_heap_ptr =
    switch (Config.memory_base^) {
    | Some(base) => round_to_8(base)
    | None => Config.default_memory_base
    };
  let metadata_heap_loc = runtime_heap_ptr + 8;
  let metadata_size =
    round_to_8(
      Option.value(~default=0, Option.map(Bytes.length, metadata_table)),
    );
  let heap_start = metadata_heap_loc + metadata_size;
  {
    metadata_globals: [
      i32_global(~mutable_=true, Grist_body.heap_next_ptr_name, heap_start),
      i32_global(Grist_body.heap_start_name, heap_start),
      i32_global(Grist_body.metadata_ptr_name, metadata_heap_loc),
    ],
    metadata_data:
      Option.map(
        (table): Grist.data =>
          {
            data_name: Grist.sym("type_metadata"),
            data_bytes: Bytes.to_string(table),
            data_mode:
              DataActive({
                memory: Grist_body.memory_name,
                offset: [ConstI32(Int32.of_int(metadata_heap_loc))],
              }),
          },
        metadata_table,
      ),
    heap_start,
  };
};

type memory_limits = {
  min_pages: int64,
  max_pages: option(int64),
};

let memory_limits = heap_start => {
  let minimum_pages = 1 + heap_start / Comp_utils.page_size;
  {
    min_pages: Int64.of_int(max(Config.initial_memory_pages^, minimum_pages)),
    max_pages: Option.map(Int64.of_int, Config.maximum_memory_pages^),
  };
};

let memory_import = ({min_pages, max_pages}): Grist.importdecl => {
  import_module: "env",
  import_name: "memory",
  import_as: Grist.sym(Grist_body.memory_name),
  import_desc:
    ImportMemory({
      addrtype: AddrTypeI32,
      min: min_pages,
      max: max_pages,
      shared: false,
    }),
};

let memory = ({min_pages, max_pages}): Grist.memory => {
  ...Grist.memory0,
  memory_name: Grist.sym(Grist_body.memory_name),
  memory_min: min_pages,
  memory_max: max_pages,
  memory_export: [Grist_body.memory_name],
};

let start_name = "_start.grain";

let start_declaration: Grist.funcdecl = {
  declared_name: Grist.sym(start_name),
  declared_type: None,
  declared_params: [],
  declared_results: [],
};

type header = {
  grist_header: Grist.header,
  plans: list(Grist_body.function_plan),
};

let compile_header =
    (module_env: Grist_body.module_env, linked_program, programs) => {
  let {metadata_globals, metadata_data, heap_start} =
    compile_type_metadata(linked_program);
  let imports = compile_imports(module_env, programs);
  let globals = metadata_globals @ compile_globals(programs);
  let plans = plan_functions(module_env, programs);
  let declarations =
    List.map((plan: Grist_body.function_plan) => plan.declaration, plans)
    @ [start_declaration];
  let limits = memory_limits(heap_start);
  let (imports, memories) =
    if (Config.import_memory^) {
      ([memory_import(limits), ...imports], []);
    } else {
      (imports, [memory(limits)]);
    };
  {
    grist_header: {
      ...Grist.empty,
      module_types: Grist_types.take_pending(module_env.types),
      module_imports: imports,
      module_memories: memories,
      module_globals: globals,
      module_funcs: declarations,
      module_datas: Option.to_list(metadata_data),
    },
    plans,
  };
};

let compile_start = (programs): Grist.func => {
  let builder = Builder.create();
  List.iter(
    ({dependency}) => {
      Builder.emit(builder, Call(main_name(dependency)));
      Builder.emit_located(builder, Grist_body.drop);
    },
    programs,
  );
  {
    ...Grist.func0,
    func_name: Grist.sym(start_name),
    func_return_label: Grist_body.return_label,
    func_body: Builder.finish(builder),
    func_export: Config.use_start_section^ ? [] : [Comp_utils.grain_start],
  };
};

let export_wrapper =
    (
      module_env: Grist_body.module_env,
      exported_globals,
      name,
      args,
      rets,
      direct,
      val_loc,
    )
    : Grist.func => {
  if (! Config.use_start_section^ && name == Comp_utils.grain_start) {
    raise(Comp_utils.Error(val_loc, InvalidStartExport));
  };
  let internal_name = Hashtbl.find(exported_globals, name);
  let closure_type =
    Grist_types.closure_type(
      module_env.types,
      {
        params: [Types.WasmRef, ...args],
        results: rets == [] ? [Types.WasmRef] : rets,
      },
    );
  let builder = Builder.create();
  let get_closure = () => {
    Builder.emit(builder, GlobalGet(internal_name));
    Builder.emit_located(builder, closure_type.cast);
  };
  get_closure();
  List.iteri(
    (index, _) => Builder.emit_located(builder, Builder.local_get(index)),
    args,
  );
  switch ((direct: Types.func_direct)) {
  | Direct(_) => Builder.emit(builder, Call(internal_name))
  | Indirect =>
    get_closure();
    Builder.emit_located(builder, closure_type.get_func);
    Builder.emit_located(builder, closure_type.call_func);
  | Unknown => failwith("Impossible: Unknown function call type")
  };
  if (rets == []) {
    Builder.emit_located(builder, Grist_body.drop);
  };
  {
    ...Grist.func0,
    func_name: Grist.sym(name),
    func_return_label: Grist_body.return_label,
    func_params:
      List.mapi(
        (index, arg) => Builder.local_declaration(arg, index),
        args,
      ),
    func_results: List.map(Grist_types.valtype_of_repr, rets),
    func_body: Builder.finish(builder),
    func_export: [name],
  };
};

let export_wrappers =
    (module_env, linked_program: Linkedtree.linked_program, programs) => {
  let exported_globals = Hashtbl.create(128);
  List.iter(
    ({dependency, code}) =>
      List.iter(
        export =>
          switch (export) {
          | WasmGlobalExport({ex_global_name, ex_global_internal_name}) =>
            Hashtbl.add(
              exported_globals,
              ex_global_name,
              Grist_body.resolve_global(
                module_env,
                Grist_body.linked_name(dependency, ex_global_internal_name),
              ),
            )
          | WasmFunctionExport(_) => ()
          },
        code.exports,
      ),
    programs,
  );
  List.filter_map(
    (item: Types.signature_item) =>
      switch (item) {
      | TSigValue(id, {val_repr: ReprFunction(args, rets, direct), val_loc}) =>
        Some(
          export_wrapper(
            module_env,
            exported_globals,
            Ident.name(id),
            args,
            rets,
            direct,
            val_loc,
          ),
        )
      | TSigValue(_)
      | TSigType(_)
      | TSigTypeExt(_)
      | TSigModule(_)
      | TSigModType(_) => None
      },
    linked_program.signature.cmi_sign,
  );
};

let features = () => {
  ...Wain_validator.Features.default,
  tail_call: ! Config.no_tail_call^,
};

let dwarf_options = (): option(Grist.dwarf_options) =>
  Config.dwarf^
    ? Some({
        producer: "Grain " ++ Config.version,
        comp_dir: Some(Sys.getcwd()),
        language: None,
      })
    : None;

let names = () =>
  Config.profile^ == Release ? Grist.NoNames : Grist.NoLocalNames;

let with_dependencies = (linked_program: Linkedtree.linked_program) =>
  List.mapi(
    (dep_id, {mash_code}: mash_program) =>
      {
        dependency:
          Grist_body.create_dependency(dep_id, mash_code.compilation_mode),
        code: mash_code,
      },
    linked_program.programs,
  );

let compile_wasm_module =
    (~name="<unknown>", linked_program: Linkedtree.linked_program) => {
  let check = result =>
    switch (result) {
    | Ok(value) => value
    | Error(diagnostics) => raise(Invalid_module(name, diagnostics))
    };
  let module_env = Grist_body.create_module_env(linked_program);
  let programs = with_dependencies(linked_program);
  let {grist_header, plans} =
    compile_header(module_env, linked_program, programs);
  let stream =
    check(
      Grist.Stream.start(
        ~names=names(),
        ~reuse_slots=false,
        ~features=features(),
        ~dwarf=?dwarf_options(),
        grist_header,
      ),
    );
  let define = func =>
    switch (
      Grist.Stream.define(
        ~types=Grist_types.take_pending(module_env.types),
        ~datas=Grist_body.take_pending_datas(module_env.data_segments),
        stream,
        func,
      )
    ) {
    | Ok () => ()
    | Error(diagnostics) =>
      if (Config.verbose^) {
        prerr_string(Grist.dump(func));
      };
      raise(Invalid_module(name, diagnostics));
    };
  List.iter(
    plan => define(Grist_body.compile_function(module_env, plan)),
    plans,
  );
  define(compile_start(programs));
  List.iter(define, export_wrappers(module_env, linked_program, programs));
  let memory_export: Grist.core_export = {
    export_name: Grist_body.memory_name,
    export_desc: ExportMemory(Grist_body.memory_name),
  };
  check(
    Grist.Stream.finish(
      ~exports=Config.import_memory^ ? [memory_export] : [],
      ~start=?Config.use_start_section^ ? Some(start_name) : None,
      stream,
    ),
  );
};

let () =
  Printexc.register_printer(exn =>
    switch (exn) {
    | Invalid_module(name, diagnostics) =>
      Some(
        Printf.sprintf(
          "Grist produced an invalid module for %s:\n%s",
          name,
          Grist.Diagnostics.to_string_all(diagnostics),
        ),
      )
    | _ => None
    }
  );
