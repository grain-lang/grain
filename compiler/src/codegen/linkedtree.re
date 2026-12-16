open Grain_typed;
open Grain_utils;
open Mashtree;

type linked_program = {
  programs: list(mash_program),
  func_import_resolutions: String_tbl.t(string),
  global_import_resolutions: String_tbl.t(string),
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

let wasi_module = "wasi_snapshot_preview1";

// Generates the name for the internal symbol. Symbols are scoped using the
// dependency ID for that module.
let internal_name_suffix = dep_id => "_" ++ string_of_int(dep_id);

let internal_name = (id, dep_id) => id ++ internal_name_suffix(dep_id);

let link = (~main_object, ~main_program, dependencies) => {
  let resolved_objects = Hashtbl.create(64);
  let resolve = (~base_dir=?, mod_name) =>
    switch (Hashtbl.find_opt(resolved_objects, (base_dir, mod_name))) {
    | Some(object_file) => object_file
    | None =>
      let object_file =
        Module_resolution.locate_unit_object_file(~base_dir?, mod_name);
      Hashtbl.add(resolved_objects, (base_dir, mod_name), object_file);
      object_file;
    };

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

  let func_import_resolutions = String_tbl.create(2048);
  let global_import_resolutions = String_tbl.create(2048);
  let func_export_resolutions = Hashtbl.create(2048);
  let global_export_resolutions = Hashtbl.create(2048);

  let dep_id = ref(0);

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
            let import_name =
              internal_name(Ident.unique_name(import.mimp_id), dep_id^);
            Option.iter(
              global =>
                String_tbl.add(
                  global_import_resolutions,
                  import_name,
                  global,
                ),
              global,
            );
            Option.iter(
              func =>
                String_tbl.add(func_import_resolutions, import_name, func),
              func,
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
            String_tbl.add(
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
            String_tbl.add(
              global_import_resolutions,
              Ident.unique_name(Ident.create_persistent(ex_global_name)),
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

  let programs =
    List.rev([
      process_mashtree(~main=true, main_object, main_program),
      ...programs,
    ]);
  let signature = main_program.signature;

  {
    programs,
    func_import_resolutions,
    global_import_resolutions,
    signature,
  };
};
