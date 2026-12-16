open Anftree;
open Grain_typed;
open Grain_utils;
open Types;

let known_constants: Ident_tbl.t(imm_expression_desc) =
  Ident_tbl.create(256);

let mutable_vars: Ident_tbl.t(unit) = Ident_tbl.create(256);

let add_constant = (id, value) =>
  Ident_tbl.replace(known_constants, id, value);

let add_mutable_var = ((id, _)) => Ident_tbl.replace(mutable_vars, id, ());

module ConstantPropagationArg: Anf_mapper.MapArgument = {
  include Anf_mapper.DefaultMapArgument;

  let enter_anf_program = program => {
    Ident_tbl.reset(known_constants);
    Ident_tbl.reset(mutable_vars);
    program;
  };

  let enter_anf_expression = ({anf_desc: desc} as a) => {
    switch (desc) {
    | AELet(_, _, Mutable, binds, _) => List.iter(add_mutable_var, binds)
    | AELet(g, r, Immutable, binds, body) =>
      List.iter(
        ((id, v)) =>
          switch (v) {
          | {comp_desc: CNumber(Const_number_int(n) as c')}
              when
                n <= Literals.simple_number_max
                && n >= Literals.simple_number_min =>
            add_constant(id, ImmConst(Const_number(c')))
          | {comp_desc: CImmExpr({imm_desc})} =>
            switch (imm_desc) {
            // We don't substitute mutable variables, since we do pass-by-value, not pass-by-reference
            | ImmId(rhs_id) when Ident_tbl.mem(mutable_vars, rhs_id) => ()
            | _ => add_constant(id, imm_desc)
            }
          | _ => ()
          },
        binds,
      )
    | AESeq(_)
    | AEComp(_) => ()
    };
    a;
  };

  let leave_imm_expression = ({imm_desc: desc} as i) =>
    switch (desc) {
    | ImmId(id) =>
      switch (Ident_tbl.find_opt(known_constants, id)) {
      | Some(value) => {
          ...i,
          imm_desc: value,
        }
      | None => i
      }
    | _ => i
    };
};
