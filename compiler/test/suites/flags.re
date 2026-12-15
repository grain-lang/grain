open Grain_tests.TestFramework;
open Grain_tests.Runner;
open Grain_codegen;
open Binaryen;

let read_file = fullpath => {
  let ic = open_in_bin(fullpath);
  let length = in_channel_length(ic);
  let contents = Bytes.create(length);
  really_input(ic, contents, 0, length);
  close_in(ic);
  contents;
};

let load_module = fullpath => Module.read(read_file(fullpath));

let custom_sections = fullpath =>
  switch (Wain_decoder.Decode.decode(read_file(fullpath))) {
  | Ok(wasm_mod) =>
    List.map(
      (section: Wain_syntax.Core.custom_section) =>
        (section.custom_name, section.custom_data),
      wasm_mod.customs,
    )
  | Error(error) => failwith(Wain_syntax.Error.to_string(error))
  };

let contains = (haystack, needle) => {
  let last = String.length(haystack) - String.length(needle);
  let rec search = index =>
    index <= last
    && (
      String.sub(haystack, index, String.length(needle)) == needle
      || search(index + 1)
    );
  search(0);
};

describe("flags", ({test, testSkip}) => {
  // Test --no-bulk-memory polyfill
  test("no_bulk_memory_calls", ({expect}) => {
    let name = "no_bulk_memory_calls";
    let outfile = wasmfile(name);
    ignore @@
    compile(
      ~link=true,
      ~config_fn=() => {Grain_utils.Config.bulk_memory := false},
      name,
      {|
      @runtimeMode
      module NoBulkMemoryCalls

      from "@runtime/unsafe/memory" include Memory
      @unsafe
      provide let foo = Memory.fill
      @unsafe
      provide let bar = Memory.copy
      |},
    );
    let wasm_mod = load_module(outfile);
    Module.set_features(
      wasm_mod,
      List.filter(
        f =>
          f != Module.Feature.bulk_memory
          && f != Module.Feature.bulk_memory_opt,
        Optimize_mod.default_features,
      ),
    );
    expect.bool(
      List.mem(Module.Feature.bulk_memory, Module.get_features(wasm_mod)),
    ).
      toBe(
      false,
    );
    // The module will fail validation if bulk memory opcodes are still present
    expect.int(Module.validate(wasm_mod)).toBe(1);
  });

  test("wat", ({expect}) => {
    let name = "wat";
    ignore @@
    compile(
      ~link=true,
      ~config_fn=
        () => {
          Grain_utils.Config.wat := true;
          Grain_utils.Config.color_enabled := true;
        },
      name,
      "module Wat; print(1)",
    );
    let wat =
      Bytes.to_string(
        read_file(
          Grain_utils.Filepath.String.replace_extension(
            wasmfile(name),
            "wat",
          ),
        ),
      );
    expect.string(String.sub(wat, 0, 7)).toEqual("(module");
    expect.bool(String.contains(wat, '\027')).toBe(false);
  });

  test("dwarf", ({expect}) => {
    let program = {|
      module Dwarf
      let addTwice = (a, b) => {
        let doubled = a * 2
        doubled + b
      }
      print(addTwice(3, 4))
    |};
    let compile_with_dwarf = (name, dwarf) => {
      ignore @@
      compile(
        ~link=true,
        ~config_fn=() => {Grain_utils.Config.dwarf := dwarf},
        name,
        program,
      );
      custom_sections(wasmfile(name));
    };
    let with_dwarf = compile_with_dwarf("dwarf", true);
    let debug_info = List.assoc(".debug_info", with_dwarf);
    let debug_line = List.assoc(".debug_line", with_dwarf);
    expect.bool(contains(debug_info, "addTwice")).toBe(true);
    expect.bool(contains(debug_info, "doubled")).toBe(true);
    expect.bool(contains(debug_line, "dwarf.gr\000")).toBe(true);
    let without_dwarf = compile_with_dwarf("no_dwarf", false);
    expect.bool(List.mem_assoc(".debug_info", without_dwarf)).toBe(false);
  });
});
