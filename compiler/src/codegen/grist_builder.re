open Grain_typed;

module Grist = Wain_grist;

type t = {
  mutable reversed_instrs: list(Grist.located),
  mutable label_count: int,
  mutable loc: Grist.loc,
};

let create = () => {
  reversed_instrs: [],
  label_count: 0,
  loc: Grist.unknown_loc,
};

let located = Grist.at(Grist.unknown_loc);

let emit_located = (builder, located: Grist.located) => {
  let located =
    if (builder.loc === Grist.unknown_loc) {
      located;
    } else {
      {
        ...located,
        located_loc: builder.loc,
      };
    };
  builder.reversed_instrs = [located, ...builder.reversed_instrs];
};

let emit = (builder, instr) => emit_located(builder, located(instr));

let with_block = (builder, compile) => {
  let enclosing = builder.reversed_instrs;
  builder.reversed_instrs = [];
  let result = compile();
  let block = List.rev(builder.reversed_instrs);
  builder.reversed_instrs = enclosing;
  (block, result);
};

let finish = builder => List.rev(builder.reversed_instrs);

let memoize_by_index = make => {
  let cache = ref([||]);
  index => {
    let current = cache^;
    if (index >= Array.length(current)) {
      let length = max(index + 1, 2 * Array.length(current));
      cache :=
        Array.init(length, i =>
          i < Array.length(current) ? current[i] : make(i)
        );
    };
    cache^[index];
  };
};

let label_name = memoize_by_index(n => "b" ++ string_of_int(n));

let fresh_label = builder => {
  let label = label_name(builder.label_count);
  builder.label_count = builder.label_count + 1;
  label;
};

let local_name = memoize_by_index(string_of_int);

let local_declaration_of = valtype =>
  memoize_by_index(index => (Grist.sym(local_name(index)), valtype));

let local_i32 = local_declaration_of(Grist_types.i32);
let local_i64 = local_declaration_of(Grist_types.i64);
let local_f32 = local_declaration_of(Grist_types.f32);
let local_f64 = local_declaration_of(Grist_types.f64);
let local_ref_any = local_declaration_of(Grist_types.ref_any);

let local_declaration = (repr: Types.wasm_repr, index) =>
  switch (repr) {
  | WasmI32 => local_i32(index)
  | WasmI64 => local_i64(index)
  | WasmF32 => local_f32(index)
  | WasmF64 => local_f64(index)
  | WasmRef => local_ref_any(index)
  };

let local_get =
  memoize_by_index(index => located(LocalGet(local_name(index))));
let local_set =
  memoize_by_index(index => located(LocalSet(local_name(index))));

let i32_const = memoize_by_index(n => located(I32(Int32.of_int(n))));
