open Grain_typed;

module Grist = Wain_grist;

let i32 = Grist.Ty.i32;
let i64 = Grist.Ty.i64;
let f32 = Grist.Ty.f32;
let f64 = Grist.Ty.f64;
let ref_any = Grist.Types.Reftype(Grist.Ty.rt_any);
let ref_i31 = Grist.Types.Reftype(Grist.Ty.rt_i31);

let valtype_of_repr = (repr: Types.wasm_repr) =>
  switch (repr) {
  | WasmI32 => i32
  | WasmI64 => i64
  | WasmF32 => f32
  | WasmF64 => f64
  | WasmRef => ref_any
  };

let repr_of_allocation_type = (allocation_type: Types.allocation_type) =>
  switch (allocation_type) {
  | GrainValue => Types.WasmRef
  | WasmValue(repr) => repr
  };

let valtype_of_allocation_type = allocation_type =>
  valtype_of_repr(repr_of_allocation_type(allocation_type));

let returns_i32 = Grist.returns(i32);
let returns_i64 = Grist.returns(i64);
let returns_f32 = Grist.returns(f32);
let returns_f64 = Grist.returns(f64);
let returns_ref_any = Grist.returns(ref_any);

let block_type_of_repr = (repr: Types.wasm_repr) =>
  switch (repr) {
  | WasmI32 => returns_i32
  | WasmI64 => returns_i64
  | WasmF32 => returns_f32
  | WasmF64 => returns_f64
  | WasmRef => returns_ref_any
  };

let array_mut_any = "ArrayMutAny";
let array_mut_i8 = "ArrayMutI8";
let array_mut_i64 = "ArrayMutI64";
let grain_value = "GrainValue";
let grain_compound_value = "GrainCompoundValue";
let grain_tuple = "GrainTuple";
let grain_array = "GrainArray";
let grain_record = "GrainRecord";
let grain_variant = "GrainVariant";
let grain_closure = "GrainClosure";
let grain_string = "GrainString";
let grain_bytes = "GrainBytes";
let grain_number = "GrainBoxedNumber";
let grain_int64 = "GrainInt64";
let grain_float64 = "GrainFloat64";
let grain_rational = "GrainRational";
let grain_big_int = "GrainBigInt";
let grain_int32 = "GrainInt32";
let grain_float32 = "GrainFloat32";
let grain_uint32 = "GrainUint32";
let grain_uint64 = "GrainUint64";

let value_tag_field = "valueTag";
let cycle_marker_field = "cycleMarker";
let data_field = "data";
let wasm_func_field = "wasmFunc";
let type_hash_field = "typeHash";
let type_id_field = "typeId";
let variant_tag_field = "variantTag";
let number_tag_field = "numberTag";
let value_field = "value";
let numerator_field = "numerator";
let denominator_field = "denominator";
let flags_field = "flags";
let limbs_field = "limbs";

let field = (~mutable_=false, name, field_type): Grist.field => {
  field_name: Grist.sym(name),
  field_mut: mutable_,
  field_type,
};

let array_type = (name, element_type): Grist.typedecl => {
  ...Grist.type0,
  type_name: Grist.sym(name),
  type_final: true,
  type_body:
    ArrayType({
      mut: true,
      ty: element_type,
    }),
};

let struct_type = (~open_=false, ~supertype=?, name, fields): Grist.typedecl => {
  ...Grist.type0,
  type_name: Grist.sym(name),
  type_super: supertype,
  type_final: !open_,
  type_body: StructType(fields),
};

let value_field_of = valtype => field(value_field, Val(valtype));
let i31_field = name => field(name, Val(ref_i31));

let core_types = [
  array_type(array_mut_any, Val(ref_any)),
  array_type(array_mut_i8, I8),
  array_type(array_mut_i64, Val(i64)),
  struct_type(
    ~open_=true,
    grain_value,
    [field(value_tag_field, Val(i32))],
  ),
  struct_type(
    ~open_=true,
    ~supertype=grain_value,
    grain_compound_value,
    [
      field(~mutable_=true, cycle_marker_field, I8),
      field(data_field, Val(Grist.Ty.ref_(array_mut_any))),
    ],
  ),
  struct_type(~supertype=grain_compound_value, grain_tuple, []),
  struct_type(~supertype=grain_compound_value, grain_array, []),
  struct_type(
    ~supertype=grain_compound_value,
    grain_record,
    [i31_field(type_hash_field), i31_field(type_id_field)],
  ),
  struct_type(
    ~supertype=grain_compound_value,
    grain_variant,
    [
      i31_field(type_hash_field),
      i31_field(type_id_field),
      i31_field(variant_tag_field),
    ],
  ),
  struct_type(
    ~open_=true,
    ~supertype=grain_compound_value,
    grain_closure,
    [],
  ),
  struct_type(
    ~supertype=grain_value,
    grain_string,
    [field(data_field, Val(Grist.Ty.ref_(array_mut_i8)))],
  ),
  struct_type(
    ~supertype=grain_value,
    grain_bytes,
    [field(data_field, Val(Grist.Ty.ref_(array_mut_i8)))],
  ),
  struct_type(
    ~open_=true,
    ~supertype=grain_value,
    grain_number,
    [field(number_tag_field, Val(i32))],
  ),
  struct_type(~supertype=grain_number, grain_int64, [value_field_of(i64)]),
  struct_type(
    ~supertype=grain_number,
    grain_float64,
    [value_field_of(f64)],
  ),
  struct_type(
    ~supertype=grain_number,
    grain_rational,
    [
      field(numerator_field, Val(ref_any)),
      field(denominator_field, Val(ref_any)),
    ],
  ),
  struct_type(
    ~supertype=grain_number,
    grain_big_int,
    [
      field(~mutable_=true, flags_field, I8),
      field(limbs_field, Val(Grist.Ty.ref_(array_mut_i64))),
    ],
  ),
  struct_type(~supertype=grain_value, grain_int32, [value_field_of(i32)]),
  struct_type(~supertype=grain_value, grain_float32, [value_field_of(f32)]),
  struct_type(~supertype=grain_value, grain_uint32, [value_field_of(i32)]),
  struct_type(~supertype=grain_value, grain_uint64, [value_field_of(i64)]),
];

type signature = {
  params: list(Types.wasm_repr),
  results: list(Types.wasm_repr),
};

let signature_of_allocation_types = (params, results) => {
  params: List.map(repr_of_allocation_type, params),
  results: List.map(repr_of_allocation_type, results),
};

type closure_type = {
  function_type: string,
  cast: Grist.located,
  get_func: Grist.located,
  set_func: Grist.located,
  new_closure: Grist.located,
  null_func: Grist.located,
  call_func: Grist.located,
  return_call_func: Grist.located,
};

type t = {
  function_types: Hashtbl.t(signature, string),
  closure_types: Hashtbl.t(signature, closure_type),
  mutable reversed_pending: list(Grist.typedecl),
};

let create = () => {
  function_types: Hashtbl.create(64),
  closure_types: Hashtbl.create(64),
  reversed_pending: List.rev(core_types),
};

let declare = (types, declaration) =>
  types.reversed_pending = [declaration, ...types.reversed_pending];

let take_pending = types => {
  let pending = List.rev(types.reversed_pending);
  types.reversed_pending = [];
  pending;
};

let function_type = (types, signature) =>
  switch (Hashtbl.find_opt(types.function_types, signature)) {
  | Some(name) => name
  | None =>
    let name =
      "func." ++ string_of_int(Hashtbl.length(types.function_types));
    declare(
      types,
      {
        ...Grist.type0,
        type_name: Grist.sym(name),
        type_final: true,
        type_body:
          FuncType({
            functype_params: List.map(valtype_of_repr, signature.params),
            functype_results: List.map(valtype_of_repr, signature.results),
          }),
      },
    );
    Hashtbl.add(types.function_types, signature, name);
    name;
  };

let located = Grist.at(Grist.unknown_loc);

let closure_type = (types, signature) =>
  switch (Hashtbl.find_opt(types.closure_types, signature)) {
  | Some(closure_type) => closure_type
  | None =>
    let function_type = function_type(types, signature);
    let name =
      "closure." ++ string_of_int(Hashtbl.length(types.closure_types));
    declare(
      types,
      struct_type(
        ~supertype=grain_closure,
        name,
        [
          field(
            ~mutable_=true,
            wasm_func_field,
            Val(Grist.Ty.refnull(function_type)),
          ),
        ],
      ),
    );
    let closure_type = {
      function_type,
      cast: located(RefCast(Grist.Ty.rt(name))),
      get_func:
        located(
          StructGet({
            ty: name,
            field: wasm_func_field,
          }),
        ),
      set_func:
        located(
          StructSet({
            ty: name,
            field: wasm_func_field,
          }),
        ),
      new_closure: located(StructNew(name)),
      null_func: located(RefNull(Grist.Ty.ht(function_type))),
      call_func: located(CallRef(Named(function_type))),
      return_call_func: located(ReturnCallRef(Named(function_type))),
    };
    Hashtbl.add(types.closure_types, signature, closure_type);
    closure_type;
  };
