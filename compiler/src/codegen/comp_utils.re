open Mashtree;
open Grain_parsing;

type error =
  | InvalidStartExport;
exception Error(Location.t, error);

let grain_main = "_gmain";
let grain_start = "_start";

let page_size = 65536;

type int_type =
  | Int8Type
  | Int16Type
  | Uint8Type
  | Uint16Type;

type encoded_constant =
  | EncodedI31(int32)
  | EncodedI32(int32)
  | EncodedI64(int64)
  | EncodedF32(float)
  | EncodedF64(int64);

let encode_constant = c => {
  let conv_simple_number = n => Int32.(add(mul(2l, n), 1l));
  let conv_char = char => {
    let uchar = List.hd @@ Utf8.decodeUtf8String(char);
    let uchar_int: int = Utf8__Uchar.toInt(uchar);
    Int32.of_int(uchar_int lsl 8 lor 0b010);
  };
  let conv_short_int = (int, int_type) => {
    let tag =
      switch (int_type) {
      | Int8Type => 1l
      | Int16Type => 2l
      | Uint8Type => 3l
      | Uint16Type => 4l
      };
    let (<<) = Int32.shift_left;
    let (||) = Int32.logor;
    let shifted_tag = tag << 3;
    int << 8 || shifted_tag || 0b010l;
  };
  switch (c) {
  | MConstTrue => EncodedI31(const_true)
  | MConstFalse => EncodedI31(const_false)
  | MConstVoid => EncodedI31(const_void)
  | MConstSimpleNumber(n) => EncodedI31(conv_simple_number(n))
  | MConstI8(n) => EncodedI31(conv_short_int(n, Int8Type))
  | MConstI16(n) => EncodedI31(conv_short_int(n, Int16Type))
  | MConstU8(n) => EncodedI31(conv_short_int(n, Uint8Type))
  | MConstU16(n) => EncodedI31(conv_short_int(n, Uint16Type))
  | MConstChar(c) => EncodedI31(conv_char(c))
  | MConstWasmI32(n) => EncodedI32(n)
  | MConstWasmI64(n) => EncodedI64(n)
  | MConstWasmF32(n) => EncodedF32(Int64.float_of_bits(n))
  | MConstWasmF64(n) => EncodedF64(n)
  };
};

open Format;

let report_error = ppf =>
  fun
  | InvalidStartExport =>
    fprintf(
      ppf,
      "The export `_start` is only allowed when compiling with `--use-start-section`.",
    );

let () =
  Location.register_error_of_exn(
    fun
    | Error(loc, err) =>
      Some(Location.error_of_printer(loc, report_error, err))
    | _ => None,
  );
