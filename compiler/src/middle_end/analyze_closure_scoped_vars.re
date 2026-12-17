open Anftree;
open Grain_typed;

let closure_scoped_vars = ref(Ident.Set.empty);

let is_closure_scoped_var = id => {
  Ident.Set.mem(id, closure_scoped_vars^);
};

let analyze = ({signature: {cmi_sign}}) => {
  closure_scoped_vars := Analyze_free_vars.get_captured_vars();
  let rec process_sig =
    Types.(
      fun
      | TSigValue(_, {val_fullpath: PIdent(id)})
      | TSigTypeExt(_, {ext_name: id}, _) =>
        closure_scoped_vars := Ident.Set.add(id, closure_scoped_vars^)
      | TSigType(_, {type_kind: TDataVariant(cds)}, _) =>
        List.iter(
          ({cd_id}) =>
            closure_scoped_vars := Ident.Set.add(cd_id, closure_scoped_vars^),
          cds,
        )
      | TSigType(_) => ()
      | TSigValue(_) => failwith("NYI: external val_fullpath")
      | TSigModule(_, {md_type: TModSignature(signature)}, _) =>
        List.iter(process_sig, signature)
      | TSigModule(_) => ()
      | TSigModType(_) => failwith("NYI: module types in module signatures")
    );
  List.iter(process_sig, cmi_sign);
};
