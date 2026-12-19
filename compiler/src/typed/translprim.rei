open Typedtree;

type primitive_constant =
  | ElideTypeInfo;

type primitive =
  | PrimitiveConstant(primitive_constant)
  | Primitive0(prim0)
  | Primitive1(prim1)
  | Primitive2(prim2)
  | PrimitiveN(primn);

module PrimMap: Hashtbl.S with type key = string;

let prim_map: PrimMap.t(primitive);

type immediate_argument =
  | Literal
  | LaneIndex(int)
  | LaneValue({bits: int});

let immediate_arguments: primitive => list(option(immediate_argument));

let transl_prim:
  (Env.t, Grain_parsing.Parsetree.primitive_description) =>
  (list(value_binding), Ident.t, Types.value_description, Env.t);
