open Grain_typed;
open Grain_utils;
open Mashtree;

/*
 Grain object files follow this layout:

 | magic               | version length | version | cmi length | cmi   | mash_code   | locations   |
 | 0xF0 0x9F 0x8C 0xBE | 5              | 0.6.3   | 1024       | <cmi> | <mash_code> | <locations> |
 */

type bad_object =
  | InvalidMagic
  | InvalidVersion
  | Corrupted;

exception BadObject(bad_object);

let emit_object = (mashed: mash_program, outfile) => {
  Grain_utils.Fs_access.ensure_parent_directory_exists(outfile);
  if (Config.debug^) {
    let mash_string =
      Sexplib.Sexp.to_string_hum @@ Mashtree.sexp_of_mash_program(mashed);
    let mashfile = Filepath.String.replace_extension(outfile, "mashtree");
    let oc = open_out(mashfile);
    output_string(oc, mash_string);
    close_out(oc);
  };

  let oc = Fs_access.open_file_for_writing(outfile);

  output_bytes(oc, Cmi_format.magic);
  let version_length = String.length(Config.object_version);
  output_binary_int(oc, version_length);
  output_string(oc, Config.object_version);
  let cmi = Marshal.to_bytes(mashed.signature, []);
  output_binary_int(oc, Bytes.length(cmi));
  output_bytes(oc, cmi);
  Marshal.to_channel(
    oc,
    {
      ...mashed.mash_code,
      locations: [||],
    },
    [],
  );
  Marshal.to_channel(oc, mashed.mash_code.locations, []);

  close_out(oc);
};

let load_code = (ic): mash_code => {
  let read_magic = Bytes.create(4);
  really_input(ic, read_magic, 0, 4);
  if (read_magic != Cmi_format.magic) {
    raise(BadObject(InvalidMagic));
  };
  let version_length = input_binary_int(ic);
  let read_version = really_input_string(ic, version_length);
  if (read_version != Config.object_version) {
    raise(BadObject(InvalidVersion));
  };
  let cmi_length = input_binary_int(ic);
  seek_in(ic, pos_in(ic) + cmi_length);
  try({
    let code: mash_code = input_value(ic);
    if (Config.dwarf^) {
      {
        ...code,
        locations: input_value(ic),
      };
    } else {
      code;
    };
  }) {
  | _ => raise(BadObject(Corrupted))
  };
};
let load_code = object_file => {
  let ic = open_in_bin(object_file);
  let code =
    try(load_code(ic)) {
    | BadObject(_) as exn =>
      close_in(ic);
      raise(exn);
    | Failure(_)
    | End_of_file =>
      close_in(ic);
      raise(BadObject(Corrupted));
    };
  close_in(ic);
  code;
};

let wat_of_bytes = bytes =>
  switch (Wain_decoder.Decode.decode(bytes)) {
  | Ok(wasm_mod) => Wain_syntax.Print.to_string(~color=false, wasm_mod)
  | Error(error) =>
    failwith(
      "Unable to decode the compiled module: "
      ++ Wain_syntax.Error.to_string(error),
    )
  };

let emit_binary = (bytes, signature, outfile) => {
  Fs_access.ensure_parent_directory_exists(outfile);
  if (Config.debug^) {
    let sig_string =
      Sexplib.Sexp.to_string_hum(Cmi_format.sexp_of_cmi_infos(signature));
    let sig_file = Filepath.String.replace_extension(outfile, "modsig");
    let oc = open_out(sig_file);
    output_string(oc, sig_string);
    close_out(oc);
  };
  if (Config.wat^) {
    let wat_file = Filepath.String.replace_extension(outfile, "wat");
    let oc = open_out(wat_file);
    output_string(oc, wat_of_bytes(bytes));
    close_out(oc);
  };
  let oc = Fs_access.open_file_for_writing(outfile);
  output_bytes(oc, bytes);
  close_out(oc);
};
