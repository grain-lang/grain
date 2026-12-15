open Grain_typed;
open Grain_utils;
open Mashtree;

type linked_program = {
  programs: list(mash_program),
  main_program: mash_program,
  func_import_resolutions: Hashtbl.t(string, string),
  global_import_resolutions: Hashtbl.t(string, string),
  tag_import_resolutions: Hashtbl.t(string, string),
  signature: Cmi_format.cmi_infos,
};

let stack_size_zero = {
  stack_size_ref: 0,
  stack_size_i32: 0,
  stack_size_i64: 0,
  stack_size_f32: 0,
  stack_size_f64: 0,
};
let max_stack_size = (s1, s2) => {
  {
    stack_size_ref: max(s1.stack_size_ref, s2.stack_size_ref),
    stack_size_i32: max(s1.stack_size_i32, s2.stack_size_i32),
    stack_size_i64: max(s1.stack_size_i64, s2.stack_size_i64),
    stack_size_f32: max(s1.stack_size_f32, s2.stack_size_f32),
    stack_size_f64: max(s1.stack_size_f64, s2.stack_size_f64),
  };
};

let rec contains_try = block =>
  List.exists(
    ({instr_desc}) =>
      switch (instr_desc) {
      | MTry(_) => true
      | MIf(_, thn, els) => contains_try(thn) || contains_try(els)
      | MFor(cond, inc, body) =>
        Option.fold(~none=false, ~some=contains_try, cond)
        || Option.fold(~none=false, ~some=contains_try, inc)
        || contains_try(body)
      | MSwitch(_, branches, default, _) =>
        List.exists(((_, branch)) => contains_try(branch), branches)
        || contains_try(default)
      | MStore(binds) => contains_try(List.map(snd, binds))
      | MSet(_, instr)
      | MDrop(instr) => contains_try([instr])
      | _ => false
      },
    block,
  );

let has_catch = ({mash_code: {functions, main_body}}) =>
  contains_try(main_body)
  || List.exists(({body}: mash_function) => contains_try(body), functions);

let wasi_module = "wasi_snapshot_preview1";

// Generates the name for the internal symbol. Symbols are scoped using the
// dependency ID for that module.
let internal_name = (id, dep_id) => {
  Printf.sprintf("%s_%d", id, dep_id);
};

let link = (~main_object, dependencies) => {
  let resolve = (~base_dir=?, mod_name) =>
    Module_resolution.locate_unit_object_file(~base_dir?, mod_name);

  let wasi_polyfill =
    Option.map(
      p => Module_resolution.get_object_name(Fp.toString(p)),
      Config.wasi_polyfill^,
    );

  let dependencies =
    switch (wasi_polyfill) {
    | Some(polyfill) => [polyfill, ...dependencies]
    | None => dependencies
    };

  let rec resolve_implicit_modules = (acc, modules) => {
    switch (modules) {
    | [mod_, ...rest] =>
      switch (resolve(Config.get_implicit_filepath(mod_))) {
      | file => resolve_implicit_modules([file, ...acc], rest)
      | exception _ => resolve_implicit_modules(acc, rest)
      }
    | [] => acc
    };
  };

  let implicit_modules =
    resolve_implicit_modules([], Config.all_implicit_opens);

  let func_import_resolutions = Hashtbl.create(2048);
  let global_import_resolutions = Hashtbl.create(2048);
  let tag_import_resolutions = Hashtbl.create(2048);
  let func_export_resolutions = Hashtbl.create(2048);
  let global_export_resolutions = Hashtbl.create(2048);
  let tag_export_resolutions = Hashtbl.create(2048);

  let dep_id = ref(0);

  let rec resolve_tag = name =>
    switch (Hashtbl.find_opt(tag_import_resolutions, name)) {
    | Some(resolution) => resolve_tag(resolution)
    | None => name
    };

  let check_tag_imports = (dep, imports) => {
    let resolved_tags = Hashtbl.create(16);
    List.iter(
      import =>
        switch (import.mimp_kind, import.mimp_type) {
        | (MImportGrain, MTagImport) =>
          let tag =
            resolve_tag(
              internal_name(Ident.unique_name(import.mimp_id), dep_id^),
            );
          if (Hashtbl.mem(resolved_tags, tag)) {
            failwith(
              Printf.sprintf(
                "Impossible: %s imports exception tag %s more than once",
                dep,
                tag,
              ),
            );
          };
          Hashtbl.add(resolved_tags, tag, ());
        | _ => ()
        },
      imports,
    );
  };

  let process_mashtree = (~main, dep, tree) => {
    let globals = tree.mash_code.globals;
    let dep_base_dir =
      Fp.toString(Fp.dirName(Filepath.String.derelativize(dep)));

    let imports =
      List.fold_left(
        (imports, import) => {
          let process_import = resolved_module => {
            let global =
              Hashtbl.find_opt(
                global_export_resolutions,
                (resolved_module, import.mimp_name),
              );
            let func =
              Hashtbl.find_opt(
                func_export_resolutions,
                (resolved_module, import.mimp_name),
              );
            let tag =
              Hashtbl.find_opt(
                tag_export_resolutions,
                (resolved_module, import.mimp_name),
              );
            let import_name =
              internal_name(Ident.unique_name(import.mimp_id), dep_id^);
            Option.iter(
              global =>
                Hashtbl.add(global_import_resolutions, import_name, global),
              global,
            );
            Option.iter(
              func => Hashtbl.add(func_import_resolutions, import_name, func),
              func,
            );
            Option.iter(
              tag => Hashtbl.add(tag_import_resolutions, import_name, tag),
              tag,
            );
          };

          switch (import.mimp_kind) {
          | MImportWasm =>
            switch (wasi_polyfill) {
            | Some(polyfill)
                when import.mimp_mod == wasi_module && dep != polyfill =>
              process_import(polyfill);
              imports;
            | _ => [import, ...imports]
            }
          | MImportGrain =>
            let resolved_module =
              resolve(~base_dir=dep_base_dir, import.mimp_mod);
            process_import(resolved_module);
            imports;
          };
        },
        [],
        tree.mash_code.imports,
      );
    check_tag_imports(dep, tree.mash_code.imports);

    List.iter(
      export => {
        switch (export) {
        | WasmFunctionExport({ex_function_name, ex_function_internal_name}) =>
          let internal_name =
            internal_name(ex_function_internal_name, dep_id^);
          Hashtbl.add(
            func_export_resolutions,
            (dep, ex_function_name),
            internal_name,
          );

          if (List.mem(dep, implicit_modules)) {
            Hashtbl.add(
              func_import_resolutions,
              Ident.unique_name(Ident.create_persistent(ex_function_name)),
              internal_name,
            );
          };
        | WasmGlobalExport({ex_global_name, ex_global_internal_name}) =>
          let internal_name = internal_name(ex_global_internal_name, dep_id^);
          Hashtbl.add(
            global_export_resolutions,
            (dep, ex_global_name),
            internal_name,
          );

          if (List.mem(dep, implicit_modules)) {
            Hashtbl.add(
              global_import_resolutions,
              Ident.unique_name(Ident.create_persistent(ex_global_name)),
              internal_name,
            );
          };
        | WasmTagExport({ex_tag_name, ex_tag_internal_name}) =>
          let internal_name = internal_name(ex_tag_internal_name, dep_id^);
          Hashtbl.add(
            tag_export_resolutions,
            (dep, ex_tag_name),
            internal_name,
          );

          if (List.mem(dep, implicit_modules)) {
            Hashtbl.add(
              tag_import_resolutions,
              Ident.unique_name(Ident.create_persistent(ex_tag_name)),
              internal_name,
            );
          };
        }
      },
      tree.mash_code.exports,
    );

    let exports =
      if (main) {
        tree.mash_code.exports;
      } else {
        [];
      };

    incr(dep_id);

    {
      ...tree,
      mash_code: {
        ...tree.mash_code,
        globals,
        imports,
        exports,
      },
    };
  };

  let programs =
    List.rev_map(
      dep => process_mashtree(~main=false, dep, Emitmod.load_object(dep)),
      dependencies,
    );

  let main_mashtree = Emitmod.load_object(main_object);
  let main_program = process_mashtree(~main=true, main_object, main_mashtree);
  let programs = List.rev([main_program, ...programs]);
  let signature = main_mashtree.signature;

  {
    programs,
    main_program,
    func_import_resolutions,
    global_import_resolutions,
    tag_import_resolutions,
    signature,
  };
};
