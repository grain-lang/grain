open TestFramework;
open WarningExtensions;
open BinaryFileExtensions;
open Grain.Compile;
open Grain_utils;
open Grain_typed;
open Grain_middle_end.Anftree;
open Grain_middle_end.Anf_helper;

type customMatchers = {
  warning: warningExtensions,
  binaryFile: string => binaryFileExtensions,
};

let customMatchers = createMatcher => {
  warning: warningExtensions(createMatcher),
  binaryFile: str => binaryFileExtensions(str, createMatcher),
};

let grainfile = name =>
  Filepath.to_string(Fp.At.(test_input_dir / (name ++ ".gr")));
let grainfile_relative = name =>
  Filepath.String.concat(
    "test",
    Filepath.String.concat("input", name ++ ".gr"),
  );
let stdlibfile = name =>
  Filepath.to_string(Fp.At.(test_stdlib_dir / (name ++ ".gr")));
let runtimefile = name =>
  Filepath.to_string(Fp.At.(test_runtime_dir / (name ++ ".gr")));
let objectfile = name =>
  Filepath.to_string(
    Fp.At.(test_target_dir / "debug" / "build" / "input" / (name ++ ".gro")),
  );
let wasmfile = name =>
  Filepath.to_string(Fp.At.(test_output_dir / (name ++ ".wasm")));
let mashfile = name =>
  Filepath.to_string(
    Fp.At.(
      test_target_dir / "debug" / "build" / "input" / (name ++ ".mashtree")
    ),
  );

let grainfmt_out_file = name =>
  Filepath.to_string(Fp.At.(test_grainfmt_dir / (name ++ ".expected.gr")));

let grainfmt_in_file = name =>
  Filepath.to_string(Fp.At.(test_grainfmt_dir / (name ++ ".input.gr")));

let graindoc_out_file = name =>
  Filepath.to_string(Fp.At.(test_graindoc_dir / (name ++ ".expected.md")));

let graindoc_in_file = name =>
  Filepath.to_string(Fp.At.(test_graindoc_dir / (name ++ ".input.gr")));

let compile_dependency = filename => {
  let hook = stop_after_object_emitted;
  Env.clear_persistent_structures();
  ignore(compile_file(~hook, filename));
};

let test_setup = () => {
  Config.target_dir := test_target_dir;
  Config.project_root := test_dir;
  Config.libraries := [("test-libs", test_libs_dir)];
};

let compile =
    (
      ~num_pages=?,
      ~max_pages=?,
      ~config_fn=?,
      ~hook=?,
      ~link=false,
      name,
      prog,
    ) => {
  Config.preserve_all_configs(() => {
    Config.with_config(
      Config.empty,
      () => {
        test_setup();
        switch (config_fn) {
        | Some(fn) => fn()
        | None => ()
        };
        switch (num_pages) {
        | Some(pages) => Config.initial_memory_pages := pages
        | None => ()
        };
        Config.maximum_memory_pages := max_pages;
        let outfile = wasmfile(name);

        Config.set_root_config();
        reset_compiler_state();

        switch (Config.wasi_polyfill^) {
        | Some(name) =>
          let name = Fp.toString(name);
          Config.preserve_config(() => {
            Config.compilation_mode := Grain_utils.Config.Runtime;
            Module_resolution.load_dependency_graph(name);
            let to_compile = Module_resolution.get_out_of_date_dependencies();
            List.iter(compile_dependency, to_compile);
            compile_dependency(name);
          });
        | None => ()
        };

        Module_resolution.load_dependency_graph_from_string(
          grainfile(name),
          prog,
        );
        let to_compile = Module_resolution.get_out_of_date_dependencies();
        List.iter(compile_dependency, to_compile);
        Env.clear_persistent_structures();

        let main_object = default_object_filename(grainfile(name));
        let cstate =
          compile_string(
            ~hook?,
            ~name=grainfile_relative(name),
            ~object_outfile=main_object,
            prog,
          );

        if (link) {
          let dependencies = Module_resolution.get_dependencies();
          Grain.Link.link(~main_object, ~outfile, dependencies);
        };

        cstate;
      },
    )
  });
};

let compile_file =
    (
      ~num_pages=?,
      ~max_pages=?,
      ~config_fn=?,
      ~hook=?,
      ~link=false,
      filename,
      outfile,
    ) => {
  Config.preserve_all_configs(() => {
    Config.with_config(
      Config.empty,
      () => {
        test_setup();
        switch (config_fn) {
        | Some(fn) => fn()
        | None => ()
        };
        switch (num_pages) {
        | Some(pages) => Config.initial_memory_pages := pages
        | None => ()
        };
        Config.maximum_memory_pages := max_pages;

        Config.set_root_config();
        reset_compiler_state();

        switch (Config.wasi_polyfill^) {
        | Some(name) =>
          let name = Fp.toString(name);
          Config.preserve_config(() => {
            Config.compilation_mode := Grain_utils.Config.Runtime;
            Module_resolution.load_dependency_graph(name);
            let to_compile = Module_resolution.get_out_of_date_dependencies();
            List.iter(compile_dependency, to_compile);
            compile_dependency(name);
          });
        | None => ()
        };

        Module_resolution.load_dependency_graph(filename);
        let to_compile = Module_resolution.get_out_of_date_dependencies();
        List.iter(compile_dependency, to_compile);
        Env.clear_persistent_structures();

        let main_object = default_object_filename(filename);
        let cstate = compile_file(~hook?, filename);

        if (link) {
          let dependencies = Module_resolution.get_dependencies();
          Grain.Link.link(~main_object, ~outfile, dependencies);
        };

        cstate;
      },
    )
  });
};

let extract_anf = ({cstate_desc}) =>
  switch (cstate_desc) {
  | Linearized(anf)
  | Optimized(anf) => anf
  | _ => raise(Invalid_argument("Expected ANF-containing state"))
  };

let compile_string_to_final_anf = (name, s) =>
  extract_anf(compile_string(~hook=stop_after_optimization, ~name, s));

let open_process = (~stdin_input=?, args) => {
  // We need to run the tests in powershell on Windows to have the correct environment
  let program = Sys.win32 ? "powershell.exe" : "/usr/bin/env";

  // This differs based on the shell we are using
  let pre_command = [|Sys.win32 ? "-command" : "-c"|];

  // Powershell doesn't exit with the script's exit code so we need to do this
  let exit = Sys.win32 ? [|";", "exit", "$LastExitCode"|] : [||];

  let (stdout, stdin, stderr) =
    Unix.open_process_args_full(
      program,
      Array.concat([pre_command, args, exit]),
      Unix.environment(),
    );

  switch (stdin_input) {
  | None => ()
  | Some(input) =>
    output_string(stdin, input);
    flush(stdin);
    close_out(stdin);
  };

  let current_time = Unix.time();

  let out_eof = ref(false);
  let err_eof = ref(false);

  let out_buf = Buffer.create(1024);
  let err_buf = Buffer.create(1024);

  // Windows buffers output, so read channels as the subprocess is running
  while ((! out_eof^ || ! err_eof^) && Unix.time() < current_time +. 15.) {
    try(Buffer.add_channel(out_buf, stdout, 1024)) {
    | End_of_file => out_eof := true
    };
    try(Buffer.add_channel(err_buf, stderr, 1024)) {
    | End_of_file => err_eof := true
    };
  };

  let timed_out = Unix.time() > current_time +. 15.;

  let status = Unix.close_process_full((stdout, stdin, stderr));
  let out = Buffer.contents(out_buf);
  let err = Buffer.contents(err_buf);

  let code =
    switch (status) {
    | Unix.WEXITED(code) => code
    | _ => failwith("process did not exit properly")
    };

  let out =
    if (timed_out) {
      "Timed out!\n" ++ out;
    } else {
      out;
    };

  (code, out, err);
};

let run = (~extra_args=[||], ~stdin_input=?, file) => {
  let stdlib =
    Filepath.to_string(Option.get(Grain_utils.Config.stdlib_dir^));

  let preopen =
    Printf.sprintf(
      "--dir=%s=%s",
      "/test/test-data",
      Filepath.to_string(test_data_dir),
    );

  let extra_args =
    Array.map(
      arg =>
        switch (Sys.win32, arg) {
        | (true, "--") => "`--"
        | _ => arg
        },
      extra_args,
    );
  let cmd =
    Array.concat([
      [|"grain", "run"|],
      [|"-S", stdlib, "-I", Filepath.to_string(test_libs_dir), preopen|],
      [|file|],
      extra_args,
    ]);

  let (code, out, err) = open_process(~stdin_input?, cmd);

  (out ++ err, code);
};

let call_exports = (file, export_names) => {
  let host = Filepath.to_string(Fp.At.(test_dir / "call_exports.js"));
  let cmd =
    Array.concat([
      [|"node", "--no-warnings", host, file|],
      Array.of_list(export_names),
    ]);

  let (code, out, err) = open_process(cmd);

  (out ++ err, code);
};

let format = file => {
  let cmd = [|"grain", "format", file|];

  let (code, out, err) = open_process(cmd);

  (out ++ err, code);
};

let doc = (file, arguments) => {
  let cmd =
    Array.concat([
      [|
        "grain",
        "doc",
        "--target-dir",
        Filepath.to_string(test_target_dir),
        file,
      |],
      arguments,
    ]);

  let (code, out, err) = open_process(cmd);

  (out ++ err, code);
};

let lsp = stdin_input => {
  let cmd = [|
    "grain",
    "lsp",
    "--target-dir",
    Filepath.to_string(test_target_dir),
  |];

  let (code, out, err) = open_process(~stdin_input, cmd);

  (out ++ err, code);
};

let module_header = "module Test; ";

let makeSnapshotRunner =
    (test, ~config_fn=?, ~module_header=module_header, name, prog) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      Config.sexp_locs_enabled := false;
      ignore @@
      compile(
        ~hook=stop_after_object_emitted,
        ~config_fn?,
        name,
        module_header ++ prog,
      );
      expect.file(mashfile(name)).toMatchSnapshot();
    })
  });
};

let makeFilesizeRunner =
    (test, ~config_fn=?, ~module_header=module_header, name, prog, size) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      ignore @@ compile(~config_fn?, ~link=true, name, module_header ++ prog);
      let ic = open_in_bin(wasmfile(name));
      let filesize = in_channel_length(ic);
      close_in(ic);
      expect.int(filesize).toBe(size);
    })
  });
};

let makeSnapshotFileRunner = (test, ~config_fn=?, name, filename) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      Config.sexp_locs_enabled := false;
      let infile = grainfile(filename);
      let outfile = objectfile(filename);
      ignore @@
      compile_file(
        ~hook=stop_after_object_emitted,
        ~config_fn?,
        infile,
        outfile,
      );
      expect.file(mashfile(filename)).toMatchSnapshot();
    })
  });
};

let makeCompileErrorRunner =
    (test, ~module_header=module_header, ~link=false, name, prog, msg) => {
  test(
    name,
    ({expect}) => {
      let error =
        try(
          {
            ignore @@ compile(~link, name, module_header ++ prog);
            "";
          }
        ) {
        | exn => Printexc.to_string(exn)
        };
      expect.string(error).toMatch(msg);
    },
  );
};

let makeWarningRunner =
    (test, ~module_header=module_header, name, prog, warning) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      Config.print_warnings := false;
      ignore @@
      compile(~hook=stop_after_typed_well_formed, name, module_header ++ prog);
      expect.ext.warning.toHaveTriggered(warning);
    })
  });
};

let makeNoWarningRunner = (test, ~module_header=module_header, name, prog) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      Config.print_warnings := false;
      ignore @@
      compile(~hook=stop_after_typed_well_formed, name, module_header ++ prog);
      expect.ext.warning.toHaveTriggeredNoWarnings();
    })
  });
};

let makeRunner =
    (
      test,
      ~num_pages=?,
      ~max_pages=?,
      ~config_fn=?,
      ~extra_args=?,
      ~module_header=module_header,
      name,
      prog,
      expected,
    ) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      ignore @@
      compile(
        ~num_pages?,
        ~max_pages?,
        ~config_fn?,
        ~link=true,
        name,
        module_header ++ prog,
      );
      let (result, _) = run(~extra_args?, wasmfile(name));
      expect.string(result).toEqual(expected);
    })
  });
};

let makeExportRunner =
    (
      test,
      ~config_fn=?,
      ~module_header=module_header,
      name,
      prog,
      export_names,
      expected,
    ) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      ignore @@ compile(~config_fn?, ~link=true, name, module_header ++ prog);
      let (result, _) = call_exports(wasmfile(name), export_names);
      expect.string(result).toEqual(expected);
    })
  });
};

let makeErrorRunner =
    (
      test,
      ~check_exists=true,
      ~num_pages=?,
      ~max_pages=?,
      ~config_fn=?,
      ~module_header=module_header,
      name,
      prog,
      expected,
    ) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      ignore @@
      compile(
        ~num_pages?,
        ~max_pages?,
        ~config_fn?,
        ~link=true,
        name,
        module_header ++ prog,
      );
      let (result, _) = run(wasmfile(name));
      if (check_exists) {
        expect.string(result).toMatch(expected);
      } else {
        expect.string(result).not.toMatch(expected);
      };
    })
  });
};

let makeFileRunner =
    (test, ~num_pages=?, ~max_pages=?, ~config_fn=?, name, filename, expected) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      let infile = grainfile(filename);
      let outfile = wasmfile(name);
      ignore @@
      compile_file(
        ~num_pages?,
        ~max_pages?,
        ~config_fn?,
        ~link=true,
        infile,
        outfile,
      );
      let (result, _) = run(outfile);
      expect.string(result).toEqual(expected);
    })
  });
};

let makeFileCompileErrorRunner = (test, name, filename, expected) => {
  test(
    name,
    ({expect}) => {
      let error =
        try({
          let infile = grainfile(filename);
          let outfile = wasmfile(name);
          ignore @@ compile_file(infile, outfile);
          "";
        }) {
        | exn => Printexc.to_string(exn)
        };
      expect.string(error).toMatch(expected);
    },
  );
};

let makeFileErrorRunner = (test, name, filename, expected) => {
  test(
    name,
    ({expect}) => {
      let infile = grainfile(filename);
      let outfile = wasmfile(name);
      ignore @@ compile_file(~link=true, infile, outfile);
      let (result, _) = run(outfile);
      expect.string(result).toMatch(expected);
    },
  );
};

let makeStdlibRunner = (test, ~code=0, ~stdin_input=?, ~snapshot=false, name) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      // Run stdlib suites in release mode
      Config.profile := Release;
      let infile = stdlibfile(name);
      let outfile = wasmfile(name);
      ignore @@ compile_file(~link=true, infile, outfile);
      let (result, exit_code) = run(~stdin_input?, outfile);
      if (snapshot) {
        expect.string(result).toMatchSnapshot();
      } else {
        expect.string(result).toEqual("");
      };
      expect.int(exit_code).toBe(code);
    })
  });
};

let makeRuntimeRunner = (test, ~code=0, ~elide_type_info=false, name) => {
  test(name, ({expect}) => {
    Config.preserve_all_configs(() => {
      // Run stdlib suites in release mode
      Config.profile := Release;
      Config.elide_type_info := elide_type_info;
      let infile = runtimefile(name);
      let outfile = wasmfile(name);
      ignore @@ compile_file(~link=true, infile, outfile);
      let (result, exit_code) = run(outfile);
      expect.string(result).toEqual("");
      expect.int(exit_code).toBe(code);
    })
  });
};

let parse = (name, lexbuf, source) => {
  let ret = Grain_parsing.Driver.parse(~name, lexbuf, source);
  open Grain_parsing;
  open Location;
  assert(ret.Parsetree.prog_loc.loc_start.pos_fname == name);
  ret;
};

let parseString = (name, s) => {
  let lexbuf = Sedlexing.Utf8.from_string(s);
  let source = () => s;
  parse(name, lexbuf, source);
};

let makeParseRunner =
    (
      ~keep_locs=false,
      test,
      name,
      input,
      expected:
        (~content_hash: Digest.t) => Grain_parsing.Parsetree.parsed_program,
    ) => {
  test(
    name,
    ({expect}) => {
      open Grain_parsing;
      let location_stripper = {
        ...Ast_mapper.default_mapper,
        location: (_, _) => Location.dummy_loc,
      };
      let comment_loc_stripper: Parsetree.comment => Parsetree.comment =
        comment => {
          switch (comment) {
          | Line(desc) =>
            Line({
              ...desc,
              cmt_loc: Location.dummy_loc,
            })
          | Shebang(desc) =>
            Shebang({
              ...desc,
              cmt_loc: Location.dummy_loc,
            })
          | Block(desc) =>
            Block({
              ...desc,
              cmt_loc: Location.dummy_loc,
            })
          | Doc(desc) =>
            Doc({
              ...desc,
              cmt_loc: Location.dummy_loc,
            })
          };
        };
      let strip_locs =
          (
            {content_hash, attributes, module_name, statements, comments}: Parsetree.parsed_program,
          ) =>
        Parsetree.{
          content_hash,
          attributes,
          module_name: {
            ...module_name,
            loc: Location.dummy_loc,
          },
          statements:
            List.map(
              location_stripper.toplevel(location_stripper),
              statements,
            ),
          comments: List.map(comment_loc_stripper, comments),
          prog_loc: Location.dummy_loc,
          prog_core_loc: Location.dummy_loc,
        };
      let parsed =
        if (keep_locs) {
          parseString(name, input);
        } else {
          strip_locs @@ parseString(name, input);
        };
      let conv = p =>
        Sexplib.Sexp.to_string_hum @@
        Grain_parsing.Parsetree.sexp_of_parsed_program(p);
      expect.string(conv(parsed)).toEqual(
        conv(expected(~content_hash=Digest.string(input))),
      );
    },
  );
};

let makeFormatterRunner = (test, name, filename) => {
  test(
    name,
    ({expect}) => {
      let infile = grainfmt_in_file(filename);
      let (result, _) = format(infile);

      // we need do a binary content comparison to ensure the EOL is correct

      expect.ext.binaryFile(result).toBinaryMatch(grainfmt_out_file(name));
    },
  );
};

let makeGrainDocRunner = (test, name, filename, arguments) => {
  test(
    name,
    ({expect}) => {
      let infile = graindoc_in_file(filename);
      let (result, _) = doc(infile, arguments);

      // we need do a binary content comparison to ensure the EOL is correct

      expect.ext.binaryFile(result).toBinaryMatch(graindoc_out_file(name));
    },
  );
};

let makeGrainDocErrorRunner = (test, name, filename, expected, arguments) => {
  test(
    name,
    ({expect}) => {
      let infile = graindoc_in_file(filename);
      let (result, _) = doc(infile, arguments);
      expect.string(result).toMatch(expected);
    },
  );
};

let lsp_request = json => {
  let str = Yojson.Safe.to_string(json);
  let request_len = String.length(str);
  "Content-Length: " ++ string_of_int(request_len) ++ "\r\n" ++ str ++ "\r\n";
};

let lsp_expected_response = json => {
  let str = Yojson.Safe.to_string(json);
  let request_len = String.length(str);
  "Content-Length: " ++ string_of_int(request_len) ++ "\r\n\r\n" ++ str;
};

let lsp_input = (method, params) => {
  `Assoc([
    ("jsonrpc", `String("2.0")),
    ("id", `Int(1)),
    ("method", `String(method)),
    ("params", params),
  ]);
};

let lsp_notification = (method, params) => {
  `Assoc([
    ("jsonrpc", `String("2.0")),
    ("method", `String(method)),
    ("params", params),
  ]);
};

let lsp_success_response = result => {
  `Assoc([
    ("jsonrpc", `String("2.0")),
    ("id", `Int(1)),
    ("result", result),
  ]);
};

let lsp_default_initialize_params =
  Yojson.Safe.from_string(
    {|{"processId":1,"clientInfo":null,"locale":null,"rootUri":null,"trace":"off","capabilities":{"textDocument":{"definition":{"linkSupport":true},"typeDefinition":{"linkSupport":true}}}}|},
  );

let lsp_initialize_params_without_link_support =
  Yojson.Safe.from_string(
    {|{"processId":1,"clientInfo":null,"locale":null,"rootUri":null,"trace":"off"}|},
  );

let lsp_initialize_params_definition_plain_type_link =
  Yojson.Safe.from_string(
    {|{"processId":1,"clientInfo":null,"locale":null,"rootUri":null,"trace":"off","capabilities":{"textDocument":{"definition":{"linkSupport":false},"typeDefinition":{"linkSupport":true}}}}|},
  );

let lsp_initialize_params_utf8 =
  Yojson.Safe.from_string(
    {|{"processId":1,"clientInfo":null,"locale":null,"rootUri":null,"trace":"off","capabilities":{"general":{"positionEncodings":["utf-8","utf-16"]},"textDocument":{"definition":{"linkSupport":true},"typeDefinition":{"linkSupport":true}}}}|},
  );

let lsp_initialize_params_utf16_and_utf8 =
  Yojson.Safe.from_string(
    {|{"processId":1,"clientInfo":null,"locale":null,"rootUri":null,"trace":"off","capabilities":{"general":{"positionEncodings":["utf-16","utf-8"]},"textDocument":{"definition":{"linkSupport":true},"typeDefinition":{"linkSupport":true}}}}|},
  );

let lsp_setup_teardown_requests =
    (~initialize_params=lsp_default_initialize_params, code_uri, code) => {
  let init_request = lsp_input("initialize", initialize_params);

  let open_request =
    lsp_input(
      "textDocument/didOpen",
      `Assoc([
        (
          "textDocument",
          `Assoc([
            ("uri", `String(code_uri)),
            ("languageId", `String("grain")),
            ("version", `Int(1)),
            ("text", `String(code)),
          ]),
        ),
      ]),
    );

  let shutdown_request =
    Yojson.Safe.from_string({|{"jsonrpc":"2.0","id":1,"method":"shutdown"}|});

  let exit_notification =
    Yojson.Safe.from_string({|{"jsonrpc":"2.0","method":"exit"}|});

  (
    lsp_request(init_request) ++ lsp_request(open_request),
    lsp_request(shutdown_request) ++ lsp_request(exit_notification),
  );
};

let assert_lsp_responses =
    (
      expect,
      expected_open_diagnostics,
      ~expected_output=?,
      ~expected_notification=?,
      ~position_encoding="utf-16",
      result,
    ) => {
  let expected_init_response =
    lsp_expected_response(
      lsp_success_response(
        Yojson.Safe.from_string(
          Printf.sprintf(
            {|{
            "capabilities": {
              "documentFormattingProvider":true,
              "textDocumentSync":2,
              "hoverProvider":true,
              "definitionProvider":true,
              "typeDefinitionProvider":true,
              "referencesProvider":false,
              "documentSymbolProvider":true,
              "codeActionProvider":true,
              "codeLensProvider":{"resolveProvider":false},
              "documentHighlightProvider":false,
              "documentRangeFormattingProvider":false,
              "renameProvider":false,
              "inlayHintProvider":{"resolveProvider":false},
              "positionEncoding":"%s"
            }
          }|},
            position_encoding,
          ),
        ),
      ),
    );
  let expected_open_response =
    lsp_expected_response(
      lsp_notification(
        "textDocument/publishDiagnostics",
        expected_open_diagnostics,
      ),
    );
  let expected_begin_response =
    expected_init_response ++ expected_open_response;

  let expected_middle_response =
    switch (expected_output, expected_notification) {
    | (None, None) => ""
    | (Some(expected_output), None) =>
      lsp_expected_response(lsp_success_response(expected_output))
    | (None, Some(expected_notification)) =>
      lsp_expected_response(expected_notification)
    | (Some(_), Some(_)) =>
      failwith(
        "assert_lsp_responses: expected_output and expected_notification are mutually exclusive",
      )
    };

  let expected_shutdown_response =
    lsp_expected_response(lsp_success_response(`Null));

  expect.string(result).toEqual(
    expected_begin_response
    ++ expected_middle_response
    ++ expected_shutdown_response,
  );
};

let makeLspRunner =
    (
      test,
      ~initialize_params=lsp_default_initialize_params,
      ~position_encoding="utf-16",
      name,
      code_uri,
      code,
      request_params,
      expected_output,
    ) => {
  test(
    name,
    ({expect}) => {
      let (setup_request, teardown_request) =
        lsp_setup_teardown_requests(~initialize_params, code_uri, code);

      let (result, code) =
        lsp(
          setup_request ++ lsp_request(request_params) ++ teardown_request,
        );

      assert_lsp_responses(
        expect,
        `Assoc([("uri", `String(code_uri)), ("diagnostics", `List([]))]),
        ~expected_output,
        ~position_encoding,
        result,
      );

      expect.int(code).toBe(0);
    },
  );
};

let makeLspDiagnosticsRunner =
    (
      test,
      ~initialize_params=lsp_default_initialize_params,
      ~position_encoding="utf-16",
      name,
      code_uri,
      code,
      expected_diagnostics,
    ) => {
  test(
    name,
    ({expect}) => {
      let (setup_request, teardown_request) =
        lsp_setup_teardown_requests(~initialize_params, code_uri, code);

      let (result, code) = lsp(setup_request ++ teardown_request);

      assert_lsp_responses(
        expect,
        expected_diagnostics,
        ~position_encoding,
        result,
      );

      expect.int(code).toBe(0);
    },
  );
};

let makeLspDidCloseRunner =
    (test, name, code_uri, code, expected_open_diagnostics) => {
  test(
    name,
    ({expect}) => {
      let (setup_request, teardown_request) =
        lsp_setup_teardown_requests(code_uri, code);

      let close_request =
        lsp_input(
          "textDocument/didClose",
          `Assoc([
            ("textDocument", `Assoc([("uri", `String(code_uri))])),
          ]),
        );

      let (result, exit_code) =
        lsp(setup_request ++ lsp_request(close_request) ++ teardown_request);

      assert_lsp_responses(
        expect,
        expected_open_diagnostics,
        ~expected_notification=
          lsp_notification(
            "textDocument/publishDiagnostics",
            `Assoc([
              ("uri", `String(code_uri)),
              ("diagnostics", `List([])),
            ]),
          ),
        result,
      );

      expect.int(exit_code).toBe(0);
    },
  );
};

let makeLspDidChangeRunner =
    (
      test,
      ~initialize_params=lsp_default_initialize_params,
      ~position_encoding="utf-16",
      name,
      code_uri,
      code,
      content_changes,
      expected_change_diagnostics,
    ) => {
  test(
    name,
    ({expect}) => {
      let (setup_request, teardown_request) =
        lsp_setup_teardown_requests(~initialize_params, code_uri, code);

      let change_request =
        lsp_notification(
          "textDocument/didChange",
          `Assoc([
            (
              "textDocument",
              `Assoc([("uri", `String(code_uri)), ("version", `Int(2))]),
            ),
            ("contentChanges", `List(content_changes)),
          ]),
        );

      let (result, exit_code) =
        lsp(
          setup_request ++ lsp_request(change_request) ++ teardown_request,
        );

      assert_lsp_responses(
        expect,
        `Assoc([("uri", `String(code_uri)), ("diagnostics", `List([]))]),
        ~expected_notification=
          lsp_notification(
            "textDocument/publishDiagnostics",
            expected_change_diagnostics,
          ),
        ~position_encoding,
        result,
      );

      expect.int(exit_code).toBe(0);
    },
  );
};
