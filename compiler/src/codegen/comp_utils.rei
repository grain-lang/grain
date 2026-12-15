open Mashtree;

type error =
  | InvalidStartExport;
exception Error(Grain_parsing.Location.t, error);

let grain_main: string;
let grain_start: string;

let page_size: int;

type encoded_constant =
  | EncodedI31(int32)
  | EncodedI32(int32)
  | EncodedI64(int64)
  | EncodedF32(float)
  | EncodedF64(int64);

let encode_constant: constant => encoded_constant;
