open Binaryen;

let default_features: list(Module.Feature.t);

let validate_bytes: bytes => bool;
let lower_bulk_memory_bytes: bytes => bytes;
let optimize_bytes: bytes => bytes;
