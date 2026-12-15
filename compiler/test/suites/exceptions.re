open Grain_tests.TestFramework;
open Grain_tests.Runner;

describe("exceptions", ({test, testSkip}) => {
  let test_or_skip =
    Sys.backend_type == Other("js_of_ocaml") ? testSkip : test;

  let assertSnapshot = makeSnapshotRunner(test);
  let assertRun = makeRunner(test_or_skip);
  let copy_file = (source, destination) => {
    let contents = In_channel.with_open_bin(source, In_channel.input_all);
    let destination = Grain_utils.Filepath.to_string(destination);
    Grain_utils.Fs_access.ensure_parent_directory_exists(destination);
    let oc = Grain_utils.Fs_access.open_file_for_writing(destination);
    output_string(oc, contents);
    close_out(oc);
  };
  let assertRunError = makeErrorRunner(test_or_skip);
  let assertTry = (name, prog, expected) => {
    let config_fn = (profile, ()) => {
      Grain_utils.Config.print_warnings := false;
      Grain_utils.Config.profile := profile;
    };
    assertRun(~config_fn=config_fn(Debug), name, prog, expected);
    assertRun(
      ~config_fn=config_fn(Release),
      name ++ "_release",
      prog,
      expected,
    );
  };

  assertRun("exception_1", "exception Foo; print(Foo)", "Foo\n");
  assertSnapshot("exception_2", "provide exception Foo; Foo");
  assertRun(
    "exception_3",
    "provide exception Foo(Bool, Number); print(Foo(false, 6))",
    "Foo(false, 6)\n",
  );
  assertSnapshot(
    "exception_4",
    "provide exception Foo(Bool, Number); provide exception Bar; Bar",
  );
  assertRunError(
    "throw_exception_1",
    "exception HorribleError; let _ = throw HorribleError",
    "HorribleError",
  );
  assertRunError(
    "throw_exception_2",
    "exception HorribleError(String, Bool, Number); let _ = throw HorribleError(\"oh no\", false, 1/3)",
    "HorribleError\\(\"oh no\", false, 1/3\\)",
  );
  assertRunError(
    ~check_exists=false,
    "throw_exception_3",
    "exception HorribleError(String, Bool, Number); let _ = throw HorribleError(\"oh no\", false, 1/3); print(\"shouldn't be printed\")",
    "shouldn't be printed",
  );
  assertRunError(
    "exception_register_1",
    {|from "@std/exception" include Exception; exception HorribleError; Exception.registerPrinter(e => match (e) { HorribleError => Some("Spooky error"), _ => None }); let _ = throw HorribleError|},
    "Spooky error",
  );
  assertRunError(
    "exception_register_2",
    {|
    from "@std/exception" include Exception
    exception HorribleError
    Exception.registerPrinter(e => match (e) { HorribleError => Some("Spooky error 1"), _ => None })
    Exception.registerPrinter(e => match (e) { HorribleError => Some("Spooky error 2"), _ => None })
    let _ = throw HorribleError
    |},
    "Spooky error 2",
  );
  assertRun(
    "record_exception_1",
    {|exception Foo { msg: String, bar: Number }; print(Foo{msg: "Oops", bar: 1})|},
    "Foo{ msg: \"Oops\", bar: 1 }\n",
  );
  assertRunError(
    "record_exception_2",
    {|from "@std/exception" include Exception; exception Foo { msg: String, bar: Number }; Exception.registerPrinter(e => match (e) { Foo { msg, bar } => Some(msg ++ toString(bar)), _ => None }); let _ = throw Foo{msg: "Oops", bar: 1}|},
    "Oops1",
  );

  assertTry("try_1", {|print(try { 5 + 3 } catch { _ => 0 })|}, "8\n");

  assertTry(
    "try_2",
    {|exception E; print(try { throw E } catch { E => "caught", _ => "other" })|},
    "caught\n",
  );

  assertTry(
    "try_4",
    {|
      exception E { code: Number, msg: String }
      print(try { throw E { code: 42, msg: "hi" } } catch { E { code, msg } => msg ++ toString(code), _ => "other" })
    |},
    "hi42\n",
  );

  assertTry(
    "try_or_1",
    {|
      exception A
      exception B
      exception C
      let f = e => try { throw e } catch { A | B => "ab", C => "c", _ => "other" }
      print((f(A), f(B), f(C), f(Failure(""))))
    |},
    "(\"ab\", \"ab\", \"c\", \"other\")\n",
  );

  assertTry(
    "try_or_2",
    {|
      from "@std/exception" include Exception
      exception A
      exception B
      print(try { throw B } catch { (A | _) as e => Exception.toString(e) })
    |},
    "B\n",
  );

  assertTry(
    "try_payload_1",
    {|
      exception E(Number)
      let f = n => try { throw E(n) } catch { E(0) => "zero", e => toString(e) }
      print((f(0), f(1)))
    |},
    "(\"zero\", \"E(1)\")\n",
  );

  assertTry(
    "try_guard_1",
    {|
      exception E(Number)
      let f = x => {
        try {
          throw E(x)
        } catch {
          _ when false => "never",
          e when e == E(1) => "one",
          E(n) when n == 2 => "two",
          _ => "other",
        }
      }
      print((f(1), f(2), f(3)))
    |},
    "(\"one\", \"two\", \"other\")\n",
  );

  assertRunError(
    "try_uncaught_2",
    {|exception E(Number); let _ = try { throw E(42) } catch { E(0) => 0 }|},
    "E\\(42\\)",
  );

  assertRunError(
    "try_uncaught_3",
    {|
      from "@std/exception" include Exception
      let zero = () => 0
      let _ = try { fail "" } catch { _ => 1 / zero() }
    |},
    "DivisionByZero",
  );

  assertTry(
    "try_nested_2",
    {|
      exception E(Number)
      let f = n => {
        try {
          try { throw E(n) } catch { E(0) => "zero", E(_) when false => "never" }
        } catch {
          E(n) => "outer " ++ toString(n),
        }
      }
      print((f(0), f(42)))
    |},
    "(\"zero\", \"outer 42\")\n",
  );

  assertTry(
    "try_rethrow_1",
    {|
      exception E(Number)
      print(try { try { throw E(99) } catch { e => throw e } } catch { E(n) => n, _ => 0 })
    |},
    "99\n",
  );

  assertTry(
    "try_control_flow_1",
    {|
      exception E
      let f = x => {
        for (let mut i = 0; i < 5; i += 1) {
          try {
            if (i == 0) continue
            if (i == x) return i
            if (i == 3) throw E
          } catch {
            E => break,
          }
        }
        return -1
      }
      print((f(2), f(4)))
    |},
    "(2, -1)\n",
  );

  assertTry(
    "try_return_1",
    {|
      exception E(Number)
      let raise = n => if (n > 0) throw E(n) else n
      let f = n => {
        try {
          return raise(n)
        } catch {
          E(n) => return n * 10,
        }
      }
      print((f(0), f(2)))
    |},
    "(0, 20)\n",
  );

  assertTry(
    "try_return_2",
    {|
      exception E
      let raise = () => if (true) throw E else 5
      let f = try {
        () => {
          return raise()
        }
      } catch {
        _ => () => 0,
      }
      print(try { f() } catch { E => 1 })
    |},
    "1\n",
  );

  assertTry(
    "try_tail_call_2",
    {|
      exception E
      let rec loop = n => {
        if (n == 0) "done" else try { throw E } catch { E => loop(n - 1) }
      }
      print(loop(100000))
    |},
    "done\n",
  );

  assertTry(
    "try_functions_1",
    {|
      exception A(Number)
      exception B
      let test = thunk => {
        try {
          thunk()
        } catch {
          A(0) => "zero",
          A(_) | B => {
            let f = x => x ++ "!"
            f("shared")
          },
          _ => {
            let rec f = n => if (n == 0) "other" else f(n - 1)
            f(3)
          },
        }
      }
      print((test(() => throw A(0)), test(() => throw A(1)), test(() => throw B), test(() => fail "")))
    |},
    "(\"zero\", \"shared!\", \"shared!\", \"other\")\n",
  );

  assertTry(
    "try_index_1",
    {|
      let f = i => {
        try {
          let _ = [> 1][i]
          "in bounds"
        } catch {
          IndexOutOfBounds => "out of bounds",
          IndexNonInteger => "non-integer",
        }
      }
      print((f(0), f(5), f(0.5)))
    |},
    "(\"in bounds\", \"out of bounds\", \"non-integer\")\n",
  );

  assertTry(
    "try_match_failure_1",
    {|
      let f = x => try { match (x) { Some(n) when n > 5 => n } } catch { MatchFailure => 0 }
      print((f(Some(6)), f(Some(1)), f(None)))
    |},
    "(6, 0, 0)\n",
  );

  assertTry(
    "try_match_failure_2",
    {|
      let f = x => try { let Some(y) = x; y } catch { MatchFailure => 12 }
      print((f(Some(1)), f(None)))
    |},
    "(1, 12)\n",
  );

  assertTry(
    "try_division_1",
    {|
      from "@std/exception" include Exception
      from "@std/int32" include Int32
      let f = thunk => {
        try {
          thunk()
          "ok"
        } catch {
          Exception.DivisionByZero => "div",
          Exception.ModuloByZero => "mod",
        }
      }
      let zero = () => 0
      print((f(() => ignore(1 / zero())), f(() => ignore(1 % zero()))))
      print((f(() => ignore(Int32.(/)(1l, 0l))), f(() => ignore(Int32.rem(1l, 0l)))))
    |},
    "(\"div\", \"mod\")\n(\"div\", \"mod\")\n",
  );

  assertTry(
    "try_invalid_argument_1",
    {|
      from "@std/array" include Array
      from "@std/char" include Char
      let f = thunk => try { thunk() } catch { InvalidArgument(msg) => msg }
      print(f(() => toString(Array.make(-1, 0))))
      print(f(() => toString(Char.fromCode(-5))))
    |},
    "Length argument must be non-negative\nInvalid character code\n",
  );

  assertTry(
    "try_module_2",
    {|
      module Outer {
        provide exception A(Number)
        provide module Inner {
          provide exception B
        }
      }
      let f = e => try { throw e } catch { Outer.A(n) => n, Outer.Inner.B => 7, _ => 0 }
      print((f(Outer.A(1)), f(Outer.Inner.B)))
    |},
    "(1, 7)\n",
  );

  assertTry(
    "try_module_3",
    {|
      from "test-libs/provideExceptionSubmodule" include ProvideExceptionSubmodule
      from "test-libs/reprovideExceptionSubmodule" include ReprovideExceptionSubmodule
      use ProvideExceptionSubmodule.{ module Errors }
      use ReprovideExceptionSubmodule.{ module Errors as Reprovided }
      let f = e => {
        try {
          throw e
        } catch {
          Errors.Invalid(0) => "zero",
          Reprovided.Invalid(1) => "one",
          Errors.Invalid(_) => "many",
          Reprovided.Nested.Missing => "missing",
          _ => "other",
        }
      }
      print((f(Reprovided.Invalid(0)), f(Errors.Invalid(1)), f(Reprovided.Invalid(2))))
      print((f(Errors.Nested.Missing), f(MatchFailure)))
    |},
    "(\"zero\", \"one\", \"many\")\n(\"missing\", \"other\")\n",
  );

  assertTry(
    "match_module_1",
    {|
      from "test-libs/provideExceptionSubmodule" include ProvideExceptionSubmodule
      from "test-libs/reprovideExceptionSubmodule" include ReprovideExceptionSubmodule
      use ProvideExceptionSubmodule.{ module Errors }
      use ReprovideExceptionSubmodule.{ module Errors as Reprovided }
      let f = e => {
        match (e) {
          Errors.Invalid(0) => "zero",
          Reprovided.Invalid(1) | Errors.Invalid(2) => "one or two",
          Errors.Invalid(_) => "many",
          _ => "other",
        }
      }
      print((f(Reprovided.Invalid(0)), f(Errors.Invalid(1)), f(Reprovided.Invalid(2))))
      print((f(Reprovided.Invalid(3)), f(MatchFailure)))
    |},
    "(\"zero\", \"one or two\", \"one or two\")\n(\"many\", \"other\")\n",
  );

  assertTry(
    "match_module_3",
    {|
      from "@std/list" include List
      from "test-libs/provideException" include ProvideException
      from "test-libs/reprovideException" include ReprovideException
      from "test-libs/reprovideExceptionAgain" include ReprovideExceptionAgain
      exception MyException
      let matched = e => {
        match (e) {
          ReprovideExceptionAgain.MyException => "again",
          ReprovideException.MyException => "once",
          MyException => "local",
          _ => "other",
        }
      }
      let caught = e => {
        try {
          throw e
        } catch {
          ReprovideException.MyException => "once",
          ReprovideExceptionAgain.MyException => "again",
          MyException => "local",
          _ => "other",
        }
      }
      let values = [
        ProvideException.MyException,
        ReprovideException.excVal1,
        ReprovideException.excVal2,
        ReprovideExceptionAgain.MyException,
        MyException,
      ]
      print(List.map(matched, values))
      print(List.map(caught, values))
    |},
    "[\"again\", \"again\", \"again\", \"again\", \"local\"]\n[\"once\", \"once\", \"once\", \"once\", \"local\"]\n",
  );

  assertTry(
    "try_unmarshaled_1",
    {|
      from "@std/marshal" include Marshal
      from "@std/result" include Result
      exception E(Number)
      let e: Exception = Result.unwrap(Marshal.unmarshal(Marshal.marshal(E(4))))
      print(try { throw e } catch { E(n) => n, _ => 0 })
    |},
    "4\n",
  );

  assertRunError(
    "try_stack_trace_1",
    {|
      exception E
      let f = () => {
        try {
          return 0
        } catch {
          E => return 1,
        }
      }
      let crash = () => {
        throw E
        void
      }
      f()
      crash()
    |},
    "E\n(.*\n)*.*crash",
  );

  assertTry(
    "match_module_2",
    {|
      from "test-libs/provideExceptionSubmodule" include ProvideExceptionSubmodule
      from "test-libs/reprovideExceptionSubmodule" include ReprovideExceptionSubmodule
      use ProvideExceptionSubmodule.{ module Errors as A }
      use ReprovideExceptionSubmodule.{ module Errors as B }
      let f = e => {
        match (e) {
          |}
    ++ String.concat(
         "\n          ",
         List.init(20, n =>
           Printf.sprintf(
             "A.Invalid(%d) => %d, B.Invalid(%d) => %d,",
             2 * n,
             2 * n,
             2 * n + 1,
             2 * n + 1,
           )
         ),
       )
    ++ {|
          _ => -1,
        }
      }
      print((f(B.Invalid(0)), f(A.Invalid(39)), f(A.Invalid(40))))
    |},
    "(0, 39, -1)\n",
  );

  assertTry(
    "try_exit_1",
    {|
      from "@std/wasi/process" include Process
      try {
        ignore(Process.exit(0))
      } catch {
        _ => print("caught"),
      }
      print("still running")
    |},
    "",
  );

  assertRun(
    "print_builtin_exceptions",
    {|print((MatchFailure, IndexOutOfBounds, IndexNonInteger, AssertionError("a")))|},
    "(MatchFailure, IndexOutOfBounds, IndexNonInteger, AssertionError(\"a\"))\n",
  );

  List.iter(
    ((name, profile)) =>
      test_or_skip(
        name,
        ({expect}) => {
          ignore @@
          compile(
            ~link=true,
            ~config_fn=() => Grain_utils.Config.profile := profile,
            name,
            {|
              module Test
              exception E(Number)
              foreign wasm callBoom: () => Void from "env"
              foreign wasm hostThrow: () => Void from "env"
              let mut calls = 0
              provide let boom = () => {
                calls += 1
                if (calls > 0) throw E(calls)
                void
              }
              provide let mut keep = [boom]
              try { callBoom() } catch { _ => print("caught") }
              try { hostThrow() } catch { _ => print("caught") }
            |},
          );
          let (_, out, err) =
            open_process([|
              "node",
              "--no-warnings",
              Grain_utils.Filepath.to_string(
                Fp.At.(test_data_dir / "exception-host.js"),
              ),
              wasmfile(name),
            |]);
          expect.string(out ++ err).toEqual(
            "boom trapped\nstart threw from host\nboom trapped\nE(1)\nE(2)\n",
          );
        },
      ),
    [
      ("exception_host", Grain_utils.Config.Debug),
      ("exception_host_release", Release),
    ],
  );

  assertTry(
    "try_colliding_exceptions",
    {|
      from "test-libs/numberError" include Errors as A
      from "test-libs/stringError" include Errors as B
      let f = e => {
        try {
          throw e
        } catch {
          A.Error(1) | B.Error("one") => "one",
          B.Error(s) => "b " ++ s,
          A.Error(n) => "a " ++ toString(n),
          _ => "other",
        }
      }
      let onlyA = e => try { throw e } catch { A.Error(_) => true, _ => false }
      let matched = e => match (e) { B.Error(_) => "b", A.Error(_) => "a", _ => "other" }
      print((f(A.Error(1)), f(A.Error(2)), f(B.Error("one")), f(B.Error("two"))))
      print((onlyA(A.Error(1)), onlyA(B.Error("one"))))
      print((matched(A.Error(1)), matched(B.Error("one"))))
    |},
    "(\"one\", \"a 2\", \"one\", \"b two\")\n(true, false)\n(\"a\", \"b\")\n",
  );

  test_or_skip("try_moved_reprovided_exception", ({expect}) => {
    let name = "try_moved_reprovided_exception";
    let built_dir = Fp.At.(test_output_dir / name / "built");
    let moved_dir = Fp.At.(test_output_dir / name / "moved");
    let built_object = lib => Fp.At.(built_dir / lib / (lib ++ ".gro"));
    let compile_lib = (lib, prog) => {
      ignore @@
      compile(
        ~hook=Grain.Compile.stop_after_object_emitted,
        ~config_fn=() => Grain_utils.Config.include_dirs := [built_dir],
        name,
        prog,
      );
      copy_file(objectfile(name), built_object(lib));
    };
    let move_lib = (lib, destination) =>
      copy_file(
        Grain_utils.Filepath.to_string(built_object(lib)),
        Fp.At.(moved_dir / destination / lib / (lib ++ ".gro")),
      );
    compile_lib("errors", "module Errors; provide exception Error(Number)");
    compile_lib(
      "reprovide",
      {|
        module Reprovide
        from "errors/errors" include Errors
        use Errors.{ exception Error }
        provide { exception Error }
      |},
    );
    move_lib("errors", "one");
    move_lib("reprovide", "two");
    ignore @@
    compile(
      ~link=true,
      ~config_fn=
        () =>
          Grain_utils.Config.include_dirs :=
            [Fp.At.(moved_dir / "one"), Fp.At.(moved_dir / "two")],
      name,
      {|
        module Test
        from "errors/errors" include Errors
        from "reprovide/reprovide" include Reprovide
        let caught = e => try { throw e } catch { Reprovide.Error(n) => n, _ => -1 }
        let matched = e => match (e) { Errors.Error(n) => n, _ => -1 }
        print((caught(Errors.Error(1)), matched(Reprovide.Error(2))))
      |},
    );
    let (result, _) = run(wasmfile(name));
    expect.string(result).toEqual("(1, 2)\n");
  });

  test_or_skip("try_stale_reprovided_exception", ({expect}) => {
    let name = "try_stale_reprovided_exception";
    let libs_dir = Fp.At.(test_output_dir / name);
    let compile_lib = (lib, prog) => {
      ignore @@
      compile(
        ~hook=Grain.Compile.stop_after_object_emitted,
        ~config_fn=() => Grain_utils.Config.include_dirs := [libs_dir],
        name,
        prog,
      );
      copy_file(objectfile(name), Fp.At.(libs_dir / lib / (lib ++ ".gro")));
    };
    compile_lib("errors", "module Errors; provide exception Error(Number)");
    compile_lib(
      "reprovide",
      {|
        module Reprovide
        from "errors/errors" include Errors
        use Errors.{ exception Error }
        provide { exception Error }
      |},
    );
    compile_lib("errors", "module Errors; provide exception Other(Number)");
    let error =
      try(
        {
          ignore @@
          compile(
            ~config_fn=() => Grain_utils.Config.include_dirs := [libs_dir],
            name,
            {|
              module Test
              from "reprovide/reprovide" include Reprovide
              print(Reprovide.Error(1))
            |},
          );
          "";
        }
      ) {
      | exn => Printexc.to_string(exn)
      };
    expect.string(error).toMatch(
      "make inconsistent assumptions over interface Errors",
    );
  });
});
