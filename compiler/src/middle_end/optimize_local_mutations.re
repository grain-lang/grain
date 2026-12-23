open Anftree;
open Grain_typed;
open Analyze_closure_scoped_vars;

let imported_vars = ref(Ident.Set.empty);

let is_optimizable_var = id =>
  // Imported vars should be treated as closure scoped wrt this optimization as
  // they must always be unboxed
  !is_closure_scoped_var(id) && !Ident.Set.mem(id, imported_vars^);

module LocalMutationsArg: Anf_mapper.MapArgument = {
  include Anf_mapper.DefaultMapArgument;

  let enter_anf_program = program => {
    imported_vars :=
      Ident.Set.of_list(
        List.map(({imp_use_id}) => imp_use_id, program.imports.specs),
      );
    program;
  };

  let is_optimizable_box_bind = ((bind_id, expr)) =>
    switch (expr.comp_desc) {
    | CPrim1(BoxBind, _) => is_optimizable_var(bind_id)
    | _ => false
    };

  let leave_anf_expression = ({anf_desc: desc} as a) => {
    switch (desc) {
    | AELet(g, r, _, binds, b)
        when List.exists(is_optimizable_box_bind, binds) =>
      let binds =
        List.map(
          ((bind_id, expr) as bind) => {
            switch (expr.comp_desc) {
            | CPrim1(BoxBind, arg) when is_optimizable_var(bind_id) => (
                bind_id,
                {
                  ...expr,
                  comp_desc: CImmExpr(arg),
                },
              )
            | _ => bind
            }
          },
          binds,
        );
      {
        ...a,
        anf_desc: AELet(g, r, Mutable, binds, b),
      };
    | _ => a
    };
  };

  let leave_comp_expression = ({comp_desc: desc} as c) =>
    switch (desc) {
    | CAssign({imm_desc: ImmId(id)}, arg) when is_optimizable_var(id) => {
        ...c,
        comp_desc: CLocalAssign(id, arg),
      }
    | CPrim1(UnboxBind, {imm_desc: ImmId(id)} as arg)
        when is_optimizable_var(id) => {
        ...c,
        comp_desc: CImmExpr(arg),
      }
    | _ => c
    };
};
