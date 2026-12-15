open Grain_typed;
open Grain_utils;

type compiled_program = {
  bytes,
  signature: Cmi_format.cmi_infos,
};

exception Rejected_by_binaryen(string);

let cross_validate = Sys.getenv_opt("GRAIN_CROSS_VALIDATE") == Some("1");

let compile_wasm_module = (~name, {Linkedtree.signature} as linked_program) => {
  let bytes = Gristgen.compile_wasm_module(~name, linked_program);
  if (cross_validate && !Optimize_mod.validate_bytes(bytes)) {
    raise(Rejected_by_binaryen(name));
  };
  let bytes =
    Config.bulk_memory^ ? bytes : Optimize_mod.lower_bulk_memory_bytes(bytes);
  let bytes =
    switch (Config.profile^) {
    | Release => Optimize_mod.optimize_bytes(bytes)
    | Debug => bytes
    };
  {
    bytes,
    signature,
  };
};

let () =
  Printexc.register_printer(exn =>
    switch (exn) {
    | Rejected_by_binaryen(name) =>
      Some(
        Printf.sprintf(
          "Binaryen rejected the module Grist produced for %s",
          name,
        ),
      )
    | _ => None
    }
  );
