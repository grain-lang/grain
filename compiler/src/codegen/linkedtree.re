open Grain_typed;
open Grain_utils;
open Mashtree;

type linked_program = {
  programs: list(mash_program),
  func_import_resolutions: Hashtbl.t(string, string),
  global_import_resolutions: Hashtbl.t(string, string),
  signature: Cmi_format.cmi_infos,
};

type module_exports = {
  function_exports: Hashtbl.t(string, string),
  global_exports: Hashtbl.t(string, string),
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
let internal_name = (id, dep_id) => {
  Printf.sprintf("%s_%d", id, dep_id);
};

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

  let func_import_resolutions = Hashtbl.create(2048);
  let global_import_resolutions = Hashtbl.create(2048);
  let exports_by_object = Hashtbl.create(128);

  let dep_id = ref(0);

  let process_mashtree = (~main, dep, tree) => {
    let globals = tree.mash_code.globals;
    let dep_base_dir =
      Fp.toString(Fp.dirName(Filepath.String.derelativize(dep)));

    let imported_exports = Hashtbl.create(8);
    let exports_of_module = mod_name =>
      switch (Hashtbl.find_opt(imported_exports, mod_name)) {
      | Some(exports) => exports
      | None =>
        let exports =
          Hashtbl.find_opt(
            exports_by_object,
            resolve(~base_dir=dep_base_dir, mod_name),
          );
        Hashtbl.add(imported_exports, mod_name, exports);
        exports;
      };

    let imports =
      List.fold_left(
        (imports, import) => {
          let process_import = exports =>
            switch (exports) {
            | Some({function_exports, global_exports}) =>
              let import_name =
                internal_name(Ident.unique_name(import.mimp_id), dep_id^);
              Option.iter(
                global =>
                  Hashtbl.add(global_import_resolutions, import_name, global),
                Hashtbl.find_opt(global_exports, import.mimp_name),
              );
              Option.iter(
                func =>
                  Hashtbl.add(func_import_resolutions, import_name, func),
                Hashtbl.find_opt(function_exports, import.mimp_name),
              );
            | None => ()
            };

          switch (import.mimp_kind) {
          | MImportWasm =>
            switch (wasi_polyfill) {
            | Some(polyfill)
                when import.mimp_mod == wasi_module && dep != polyfill =>
              process_import(Hashtbl.find_opt(exports_by_object, polyfill));
              imports;
            | _ => [import, ...imports]
            }
          | MImportGrain =>
            process_import(exports_of_module(import.mimp_mod));
            imports;
          };
        },
        [],
        tree.mash_code.imports,
      );

    let {function_exports, global_exports} as module_exports = {
      function_exports: Hashtbl.create(64),
      global_exports: Hashtbl.create(64),
    };
    Hashtbl.add(exports_by_object, dep, module_exports);
    let implicit = List.mem(dep, implicit_modules);
    List.iter(
      export => {
        switch (export) {
        | WasmFunctionExport({ex_function_name, ex_function_internal_name}) =>
          let internal_name =
            internal_name(ex_function_internal_name, dep_id^);
          Hashtbl.add(function_exports, ex_function_name, internal_name);

          if (implicit) {
            Hashtbl.add(
              func_import_resolutions,
              Ident.unique_name(Ident.create_persistent(ex_function_name)),
              internal_name,
            );
          };
        | WasmGlobalExport({ex_global_name, ex_global_internal_name}) =>
          let internal_name = internal_name(ex_global_internal_name, dep_id^);
          Hashtbl.add(global_exports, ex_global_name, internal_name);

          if (implicit) {
            Hashtbl.add(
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
      dep =>
        process_mashtree(
          ~main=false,
          dep,
          {
            signature: Module_resolution.read_file_cmi(dep),
            mash_code: Emitmod.load_code(dep),
          },
        ),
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
