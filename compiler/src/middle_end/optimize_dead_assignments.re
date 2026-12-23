open Anftree;
open Grain_typed;

let used_symbols: Ident_tbl.t(unit) = Ident_tbl.create(1024);
let exported_symbols: Ident_tbl.t(unit) = Ident_tbl.create(256);

let mark_used = id => Ident_tbl.replace(used_symbols, id, ());
let mark_exported = id => Ident_tbl.replace(exported_symbols, id, ());

let get_comp_purity = c =>
  Option.value(~default=false) @@ Analyze_purity.comp_expression_purity(c);

let safe_to_remove_import = i =>
  switch (i.imp_desc) {
  | GrainValue(_, _) => true
  | _ => false
  };

let is_used = ident => Ident_tbl.mem(used_symbols, ident);
let is_exported = ident => Ident_tbl.mem(exported_symbols, ident);

let can_remove = (ident, value) =>
  if (is_used(ident) || is_exported(ident)) {
    false;
  } else {
    get_comp_purity(value);
  };

let can_remove_import = import =>
  if (is_used(import.imp_use_id) || is_exported(import.imp_use_id)) {
    false;
  } else {
    safe_to_remove_import(import);
  };

module DAEArg: Anf_mapper.MapArgument = {
  include Anf_mapper.DefaultMapArgument;

  let enter_anf_program = ({signature: {cmi_sign}, imports} as p) => {
    Ident_tbl.reset(used_symbols);
    Ident_tbl.reset(exported_symbols);
    open Types;
    // Consider exported values as used so they are not removed
    let rec process_sig =
      fun
      | TSigValue(id, {val_internalpath: PIdent(full_id)}) => {
          mark_exported(full_id);
        }
      | TSigValue(id, {val_internalpath}) => {
          let id =
            switch (Path_tbl.find_opt(imports.path_map, val_internalpath)) {
            | Some(id) => id
            | None =>
              failwith(
                "Impossible: import path not found "
                ++ Path.name(val_internalpath),
              )
            };
          mark_exported(id);
        }
      | TSigTypeExt(_, {ext_name: id}, _) => {
          mark_exported(id);
        }
      | TSigType(_, {type_kind: TDataVariant(cds)}, _) =>
        List.iter(({cd_id}) => mark_exported(cd_id), cds)
      | TSigType(_) => ()
      | TSigModule(_, {md_type: TModSignature(signature)}, _) =>
        List.iter(process_sig, signature)
      | TSigModule(_) => ()
      | TSigModType(_) => failwith("NYI: module types in module signatures");
    List.iter(process_sig, cmi_sign);
    p;
  };

  let leave_imm_expression = ({imm_desc: desc} as i) => {
    switch (desc) {
    | ImmId(i) => mark_used(i)
    | _ => ()
    };
    i;
  };

  let leave_anf_expression = ({anf_desc: desc} as a) =>
    switch (desc) {
    | AELet(_, _, Mutable, _, _)
    | AESeq(_)
    | AEComp(_) => a
    | AELet(g, Nonrecursive, _, [(bind, value)], body) =>
      switch (body.anf_desc) {
      | AEComp({comp_desc: CImmExpr({imm_desc: ImmId(id)})})
          when Ident.same(id, bind) && !is_exported(id) => {
          ...a,
          anf_desc: AEComp(value),
        }
      | _ =>
        if (can_remove(bind, value)) {
          body;
        } else {
          a;
        }
      }
    | AELet(g, r, m, binds, body) =>
      let new_binds =
        List.fold_right(
          ((id, v), tl) =>
            if (can_remove(id, v)) {
              tl;
            } else {
              [(id, v), ...tl];
            },
          binds,
          [],
        );
      switch (new_binds) {
      | [] => body
      | _ when List.compare_lengths(new_binds, binds) == 0 => a
      | _ => {
          ...a,
          anf_desc: AELet(g, r, m, new_binds, body),
        }
      };
    };

  let leave_anf_program = program =>
    if (List.exists(can_remove_import, program.imports.specs)) {
      {
        ...program,
        imports: {
          ...program.imports,
          specs:
            List.filter(
              import => !can_remove_import(import),
              program.imports.specs,
            ),
        },
      };
    } else {
      program;
    };
};
