open Anftree;
open Grain_typed;

type analysis +=
  | Pure(bool);

let rec get_purity = lst =>
  switch (lst) {
  | [] => None
  | [Pure(x), ..._] => Some(x)
  | [_, ...tl] => get_purity(tl)
  };

module StringHash =
  Hashtbl.Make({
    type t = string;
    let hash = x => Hashtbl.hash(x);
    let equal = (a, b) => String.compare(a, b) === 0;
  });

let comp_expression_purity = ({comp_analyses}) =>
  get_purity(comp_analyses^);

let push_purity = (lref, p) => {
  lref := [Pure(p), ...lref^];
  p;
};

let rec analyze_comp_expression =
        ({comp_desc: desc, comp_analyses: analyses}) =>
  push_purity(analyses) @@
  (
    switch (desc) {
    | CImmExpr({imm_desc: ImmTrap}) => false
    | CImmExpr(_) => true
    | CPrim0(WasmMemorySize | HeapStart | HeapTypeMetadata) => true
    | CPrim0(Unreachable) => false
    | CPrim1(
        AllocateTuple | AllocateBytes | AllocateString | AllocateBigInt |
        BuiltinId |
        NewInt32 |
        NewInt64 |
        NewUint32 |
        NewUint64 |
        NewFloat32 |
        NewFloat64 |
        LoadRecordTypeHash |
        LoadVariantTypeHash |
        LoadRecordTypeId |
        LoadVariantTypeId |
        LoadAdtVariant |
        LoadValueTag |
        LoadCycleMarker |
        StringSize |
        BytesSize |
        BigIntSize |
        BigIntFlags |
        StringArrayRef |
        BytesArrayRef |
        CompoundValueArrayRef |
        BigIntArrayRef |
        TagSimpleNumber |
        UntagSimpleNumber |
        TagChar |
        UntagChar |
        TagInt8 |
        UntagInt8 |
        TagInt16 |
        UntagInt16 |
        TagUint8 |
        UntagUint8 |
        TagUint16 |
        UntagUint16 |
        BoxedNumberTag |
        BoxedInt32Value |
        BoxedUint32Value |
        BoxedFloat32Value |
        BoxedInt64Value |
        BoxedUint64Value |
        BoxedFloat64Value |
        BoxedRationalNumerator |
        BoxedRationalDenominator |
        IsRefI31 |
        IsGrainHeapValue |
        I31Get(_) |
        I31Make |
        Magic |
        Not |
        Box |
        Unbox |
        BoxBind |
        UnboxBind |
        Ignore |
        ArrayLength |
        WasmFromGrain |
        WasmToGrain |
        WasmUnaryI32(_) |
        WasmUnaryI64(_) |
        WasmUnaryF32(_) |
        WasmUnaryF64(_) |
        WasmUnaryV128(_) |
        WasmRefArrayLen,
        _,
      ) =>
      true
    | CPrim1(Assert | Throw | WasmMemoryGrow, _) => false
    | CPrim2(
        AllocateArray | AllocateWasmArrayAnyRef | NewRational | Is | Eq | And |
        Or |
        WasmLoadI32(_) |
        WasmLoadI64(_) |
        WasmLoadF32 |
        WasmLoadF64 |
        WasmLoadV128 |
        WasmSimdLoad(_) |
        WasmBinaryI32(_) |
        WasmBinaryI64(_) |
        WasmBinaryF32(_) |
        WasmBinaryF64(_) |
        WasmBinaryV128(_) |
        WasmSimdExtract(_) |
        WasmSimdShift(_) |
        WasmSimdConstI64x2 |
        WasmSimdConstF64x2 |
        WasmRefArrayGet(_),
        _,
        _,
      ) =>
      true
    | CPrim2(BigIntSetFlags | StoreCycleMarker, _, _) => false
    | CPrimN(
        WasmStoreI32(_) | WasmStoreI64(_) | WasmStoreF32 | WasmStoreF64 |
        WasmStoreV128 |
        WasmMemoryCopy |
        WasmMemoryFill |
        WasmSimdStoreLane(_) |
        WasmRefArraySet(_) |
        WasmRefArrayCopy(_) |
        WasmRefArrayFill(_),
        _,
      ) =>
      false
    | CPrimN(
        AllocateAdt | AllocateRecord | WasmTernaryV128(_) | WasmSimdReplace(_) |
        WasmSimdShuffle |
        WasmSimdLoadLane(_) |
        WasmSimdConstI8x16 |
        WasmSimdConstI16x8 |
        WasmSimdConstI32x4 |
        WasmSimdConstF32x4,
        _,
      ) =>
      true
    | CArraySet(_)
    | CBoxAssign(_)
    | CAssign(_)
    | CLocalAssign(_) => false
    | CArrayGet(_)
    | CArray(_)
    | CTuple(_)
    | CAdt(_)
    | CRecord(_)
    | CGetTupleItem(_) => true
    | CSetTupleItem(_) => false
    | CGetAdtItem(_)
    | CGetAdtTag(_)
    | CGetRecordItem(_) => true
    | CSetRecordItem(_) => false
    | CIf(_, t, f) =>
      let t = analyze_anf_expression(t);
      let f = analyze_anf_expression(f);
      t && f;
    | CFor(c, inc, body) =>
      let c = Option.fold(~none=true, ~some=analyze_anf_expression, c);
      let inc = Option.fold(~none=true, ~some=analyze_anf_expression, inc);
      let body = analyze_anf_expression(body);
      c && inc && body;
    | CContinue
    | CBreak
    | CReturn(_) => false
    | CSwitch(_, branches, default) =>
      let branches_purities =
        List.map(((_, b)) => {analyze_anf_expression(b)}, branches);
      let default_purity = analyze_anf_expression(default);
      List.for_all(x => x, branches_purities) && default_purity;
    | CApp(_) => false
    | CLambda(_, _, (body, _), _) =>
      ignore(analyze_anf_expression(body));
      true;
    | CNumber(_)
    | CInt32(_)
    | CInt64(_)
    | CUint32(_)
    | CUint64(_)
    | CFloat32(_)
    | CFloat64(_)
    | CBytes(_)
    | CString(_) => true
    }
  )

and analyze_anf_expression = anf => analyze_rest_of_block(true, anf)

and analyze_rest_of_block = (pure_so_far, {anf_desc: desc}) =>
  switch (desc) {
  | AELet(_, _, _, binds, body) =>
    let binds_pure =
      List.fold_left(
        (binds_pure, (_, bind)) =>
          analyze_comp_expression(bind) && binds_pure,
        true,
        binds,
      );
    analyze_rest_of_block(pure_so_far && binds_pure, body);
  | AESeq(hd, tl) =>
    let hd_pure = analyze_comp_expression(hd);
    analyze_rest_of_block(pure_so_far && hd_pure, tl);
  | AEComp(comp) => analyze_comp_expression(comp) && pure_so_far
  };

let analyze = ({body}) => ignore(analyze_anf_expression(body));
