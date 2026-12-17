open Anftree;
open Grain_typed;

let anf_free_vars: anf_expression => Ident.Set.t;
let get_captured_vars: unit => Ident.Set.t;

let analyze: Analysis_pass.t;
