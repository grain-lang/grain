open Grain_tests.TestFramework;
open Grain_tests.Runner;

// Cleanup files created by fs tests
let cleanupFsTest = () => {
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "baz.txt"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "foobar.txt"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "foocopy.txt"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "boofar.txt"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "newfile.txt"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "contentscopy.txt"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "symlink"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "linkcopy"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "linktodir"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "copied-link"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "test-dir" / "in-directory.txt"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "test-dir" / "symlink"));
  Fs.rmIfExistsExn(Fp.At.(test_data_dir / "test-dir" / "newfile.txt"));
  switch (Fs.rmDir(Fp.At.(test_data_dir / "newdir"))) {
    | Ok(_) | Error(Invalid_argument(_)) => ()
    | Error(exn) => raise(exn)
  }
  switch (Fs.rmDir(Fp.At.(test_data_dir / "dir2"))) {
    | Ok(_) | Error(Invalid_argument(_)) => ()
    | Error(exn) => raise(exn)
  }
  switch (Fs.rmDir(Fp.At.(test_data_dir / "copied-dir"))) {
    | Ok(_) | Error(Invalid_argument(_)) => ()
    | Error(exn) => raise(exn) 
  }
  switch (Fs.rmDir(Fp.At.(test_data_dir / "copied-link-to-dir"))) {
    | Ok(_) | Error(Invalid_argument(_)) => ()
    | Error(exn) => raise(exn)
  }
};

describe("stdlib", ({test, testSkip}) => {
  let test_or_skip =
    Sys.backend_type == Other("js_of_ocaml") ? testSkip : test;

  let assertSnapshot = makeSnapshotRunner(test);
  let assertCompileError = makeCompileErrorRunner(test);
  let assertRun = makeRunner(test_or_skip);
  let assertRunError = makeErrorRunner(test_or_skip);
  let assertFileRun = makeFileRunner(test_or_skip);
  let assertStdlib = makeStdlibRunner(test_or_skip);

  assertSnapshot("stdlib_cons", "[1, 2, 3]");
  assertSnapshot("stdlib_equal_1", "(1, 2) is (1, 2)");
  assertSnapshot(
    "stdlib_equal_2",
    "from \"@std/pervasives\" include Pervasives; use Pervasives.*; (1, 2) == (1, 2)",
  );
  assertSnapshot("stdlib_equal_3", "[1, 2, 3] == [1, 2, 3]");
  assertSnapshot("stdlib_equal_4", "1 == 1");
  assertSnapshot("stdlib_equal_5", "1 == 2");
  assertSnapshot("stdlib_equal_6", "true == true");
  assertSnapshot("stdlib_equal_7", "true == false");
  assertSnapshot("stdlib_equal_8", "[>] == [>]");
  assertSnapshot("stdlib_equal_9", "[>] == [> 1]");
  assertSnapshot("stdlib_equal_10", "[> 1] == [> 1]");
  assertSnapshot("stdlib_equal_11", "[> 1, 2] == [> 1]");
  assertSnapshot("stdlib_equal_12", "[> 1, 2, 3, 4] == [> 1, 2, 3, 4]");
  assertSnapshot("stdlib_equal_13", "\"\" == \"\"");
  assertSnapshot("stdlib_equal_14", "\" \" == \"\"");
  assertSnapshot("stdlib_equal_15", "\"f\" == \"\"");
  assertSnapshot("stdlib_equal_16", "\"foo\" == \"foo\"");
  assertSnapshot("stdlib_equal_17", "\"foo 😂\" == \"foo 😂\"");
  assertSnapshot("stdlib_equal_18", "\"foo 😂\" == \"foo 🙄\"");
  assertSnapshot(
    "stdlib_equal_19",
    "record Rec {foo: Number, bar: String, baz: Bool}; {foo: 4, bar: \"boo\", baz: true} == {foo: 4, bar: \"boo\", baz: true}",
  );
  assertSnapshot(
    "stdlib_equal_20",
    "record Rec {foo: Number, bar: String, baz: Bool}; {foo: 4, bar: \"boo\", baz: true} == {foo: 4, bar: \"bar\", baz: true}",
  );
  assertSnapshot(
    "stdlib_equal_21",
    "record Rec {foo: Number, bar: String, baz: Bool}; {foo: 4, bar: \"boo\", baz: true} == {foo: 78, bar: \"boo\", baz: true}",
  );
  assertSnapshot(
    "stdlib_equal_22",
    "record Rec {foo: Number, bar: String, baz: Bool}; {foo: 4, bar: \"boo\", baz: true} == {foo: 4, bar: \"boo\", baz: false}",
  );
  assertFileRun("recursive_equal_box", "recursive-equal-box", "OK\n");
  assertFileRun("recursive_equal_mut", "recursive-equal-mut", "OK\n");
  assertCompileError(
    "stdlib_length_err",
    "from \"@std/list\" include List; use List.*; length(true)",
    "This expression has type Bool but",
  );
  assertCompileError(
    "stdlib_reverse_err",
    "from \"@std/list\" include List; use List.*; reverse(1)",
    "This expression has type Number but",
  );
  // logging to the stdout file descriptor
  assertRun(
    "stdlib_file_stdout",
    {|
      from "@std/bytes" include Bytes
      from "@std/wasi/file" include File
      ignore(File.fdWrite(File.stdout, Bytes.fromString("enterthe")))
      print(void)
    |},
    "enterthevoid\n",
  );
  assertStdlib("array.test");
  assertStdlib("bigint.test");
  assertStdlib("bytes.test");
  assertStdlib("buffer.test");
  assertStdlib("char.test");
  assertStdlib(
    ~stdin_input=
      "line input\nprompt input\n12.5\n12\nnot a number\n42\nff\nnot a number\n3.14\ntrue\nTruE\nyes\nt\ny\n1\nfalse\nfALSe\nno\nf\nn\n0\nmaybe\nlast line",
    ~snapshot=true,
    "console.test",
  );
  assertStdlib("exception.test");
  assertStdlib("float32.test");
  assertStdlib("float64.test");

  cleanupFsTest();
  assertStdlib("fs.test");
  cleanupFsTest();

  assertStdlib("hash.test");
  assertStdlib("int8.test");
  assertStdlib("int16.test");
  assertStdlib("int32.test");
  assertRunError(
    "int32_division_by_zero",
    {|from "@std/int32" include Int32; use Int32.{ (/) }; print(9l / 0l)|},
    "DivisionByZero: Division by zero",
  );
  assertStdlib("int64.test");
  assertRunError(
    "int64_division_by_zero",
    {|from "@std/int64" include Int64; use Int64.{ (/) }; print(9L / 0L)|},
    "DivisionByZero: Division by zero",
  );
  assertStdlib("json.test");
  assertStdlib("uint8.test");
  assertStdlib("uint16.test");
  assertStdlib("uint32.test");
  assertStdlib("uint64.test");
  assertStdlib("uri.test");
  assertStdlib("list.test");
  assertStdlib("map.test");
  assertStdlib("marshal.test");
  assertStdlib("number.test");
  assertStdlib("option.test");
  assertStdlib("path.test");
  assertStdlib("pervasives.test");
  assertStdlib("queue.test");
  assertStdlib("random.test");
  assertStdlib("range.test");
  assertStdlib("rational.test");
  assertStdlib("result.test");
  assertStdlib("set.test");
  assertStdlib("regex.test");
  assertStdlib("stack.test");
  assertStdlib("priorityqueue.test");
  assertStdlib("string.test");
  assertStdlib("wasi/event.test");
  assertStdlib("wasi/file.test");
  assertStdlib(~code=5, "wasi/process.test");
  assertStdlib("wasi/random.test");
  assertStdlib("wasi/time.test");
});
