/* Modelled off of typetreeMap.ml; see note about OCaml copyright */
open Anftree;

let rec map_sharing = (f, list) =>
  switch (list) {
  | [] => list
  | [hd, ...tl] =>
    let new_hd = f(hd);
    let new_tl = map_sharing(f, tl);
    if (new_hd === hd && new_tl === tl) {
      list;
    } else {
      [new_hd, ...new_tl];
    };
  };

let same_option = (new_value, value) =>
  switch (new_value, value) {
  | (Some(new_value), Some(value)) => new_value === value
  | (None, None) => true
  | _ => false
  };

// js_of_ocaml has a small stack, so we finish longer blocks with a heap-allocated list
let max_recursion_depth = 256;

type enclosing_anf =
  | EnclosingLet(
      anf_expression,
      list((Grain_typed.Ident.t, comp_expression)),
    )
  | EnclosingSeq(anf_expression, comp_expression);

module type MapArgument = {
  let enter_imm_expression: imm_expression => imm_expression;
  let leave_imm_expression: imm_expression => imm_expression;

  let enter_comp_expression: comp_expression => comp_expression;
  let leave_comp_expression: comp_expression => comp_expression;

  let enter_anf_expression: anf_expression => anf_expression;
  let leave_anf_expression: anf_expression => anf_expression;

  let enter_anf_program: anf_program => anf_program;
  let leave_anf_program: anf_program => anf_program;
};

module DefaultMapArgument: MapArgument = {
  let enter_imm_expression = e => e;
  let leave_imm_expression = e => e;

  let enter_comp_expression = e => e;
  let leave_comp_expression = e => e;

  let enter_anf_expression = e => e;
  let leave_anf_expression = e => e;

  let enter_anf_program = p => p;
  let leave_anf_program = p => p;
};

module MakeMap = (Iter: MapArgument) => {
  let map_imm_expression = imm =>
    Iter.leave_imm_expression(Iter.enter_imm_expression(imm));

  let leave_comp = (comp, new_desc) =>
    Iter.leave_comp_expression(
      if (new_desc === comp.comp_desc) {
        comp;
      } else {
        {
          ...comp,
          comp_desc: new_desc,
        };
      },
    );

  let leave_anf = (anf, new_desc) =>
    Iter.leave_anf_expression(
      if (new_desc === anf.anf_desc) {
        anf;
      } else {
        {
          ...anf,
          anf_desc: new_desc,
        };
      },
    );

  let leave_let = (anf, new_bindings, new_body) =>
    switch (anf.anf_desc) {
    | AELet(global, recursive, mutable_, bindings, body) as desc =>
      leave_anf(
        anf,
        if (new_bindings === bindings && new_body === body) {
          desc;
        } else {
          AELet(global, recursive, mutable_, new_bindings, new_body);
        },
      )
    | _ => failwith("Impossible: expected a let expression")
    };

  let leave_seq = (anf, new_hd, new_tl) =>
    switch (anf.anf_desc) {
    | AESeq(hd, tl) as desc =>
      leave_anf(
        anf,
        if (new_hd === hd && new_tl === tl) {
          desc;
        } else {
          AESeq(new_hd, new_tl);
        },
      )
    | _ => failwith("Impossible: expected a sequence expression")
    };

  let leave_block_end = (anf, new_comp) =>
    switch (anf.anf_desc) {
    | AEComp(comp) as desc =>
      leave_anf(
        anf,
        if (new_comp === comp) {
          desc;
        } else {
          AEComp(new_comp);
        },
      )
    | _ =>
      failwith("Impossible: expected a computation at the end of a block")
    };

  let finish_enclosing = (new_tail, enclosing) =>
    switch (enclosing) {
    | EnclosingLet(anf, new_bindings) =>
      leave_let(anf, new_bindings, new_tail)
    | EnclosingSeq(anf, new_hd) => leave_seq(anf, new_hd, new_tail)
    };

  let map_operands = desc =>
    switch (desc) {
    | CImmExpr(imm) =>
      let new_imm = map_imm_expression(imm);
      if (new_imm !== imm) {
        CImmExpr(new_imm);
      } else {
        desc;
      };
    | CPrim0(_) => desc
    | CPrim1(prim1, arg) =>
      let new_arg = map_imm_expression(arg);
      if (new_arg !== arg) {
        CPrim1(prim1, new_arg);
      } else {
        desc;
      };
    | CPrim2(prim2, arg1, arg2) =>
      let new_arg1 = map_imm_expression(arg1);
      let new_arg2 = map_imm_expression(arg2);
      if (new_arg1 !== arg1 || new_arg2 !== arg2) {
        CPrim2(prim2, new_arg1, new_arg2);
      } else {
        desc;
      };
    | CPrimN(primn, args) =>
      let new_args = map_sharing(map_imm_expression, args);
      if (new_args !== args) {
        CPrimN(primn, new_args);
      } else {
        desc;
      };
    | CBoxAssign(lhs, rhs) =>
      let new_lhs = map_imm_expression(lhs);
      let new_rhs = map_imm_expression(rhs);
      if (new_lhs !== lhs || new_rhs !== rhs) {
        CBoxAssign(new_lhs, new_rhs);
      } else {
        desc;
      };
    | CAssign(lhs, rhs) =>
      let new_lhs = map_imm_expression(lhs);
      let new_rhs = map_imm_expression(rhs);
      if (new_lhs !== lhs || new_rhs !== rhs) {
        CAssign(new_lhs, new_rhs);
      } else {
        desc;
      };
    | CLocalAssign(id, rhs) =>
      let new_rhs = map_imm_expression(rhs);
      if (new_rhs !== rhs) {
        CLocalAssign(id, new_rhs);
      } else {
        desc;
      };
    | CTuple(elements) =>
      let new_elements = map_sharing(map_imm_expression, elements);
      if (new_elements !== elements) {
        CTuple(new_elements);
      } else {
        desc;
      };
    | CArray(elements) =>
      let new_elements = map_sharing(map_imm_expression, elements);
      if (new_elements !== elements) {
        CArray(new_elements);
      } else {
        desc;
      };
    | CArrayGet(arg1, arg2) =>
      let new_arg1 = map_imm_expression(arg1);
      let new_arg2 = map_imm_expression(arg2);
      if (new_arg1 !== arg1 || new_arg2 !== arg2) {
        CArrayGet(new_arg1, new_arg2);
      } else {
        desc;
      };
    | CArraySet(arg1, arg2, arg3) =>
      let new_arg1 = map_imm_expression(arg1);
      let new_arg2 = map_imm_expression(arg2);
      let new_arg3 = map_imm_expression(arg3);
      if (new_arg1 !== arg1 || new_arg2 !== arg2 || new_arg3 !== arg3) {
        CArraySet(new_arg1, new_arg2, new_arg3);
      } else {
        desc;
      };
    | CRecord(type_hash, ttag, elements) =>
      let new_type_hash = map_imm_expression(type_hash);
      let new_ttag = map_imm_expression(ttag);
      let new_elements =
        map_sharing(
          ((name, element) as field) => {
            let new_element = map_imm_expression(element);
            if (new_element === element) {
              field;
            } else {
              (name, new_element);
            };
          },
          elements,
        );
      if (new_type_hash !== type_hash
          || new_ttag !== ttag
          || new_elements !== elements) {
        CRecord(new_type_hash, new_ttag, new_elements);
      } else {
        desc;
      };
    | CAdt(type_hash, ttag, vtag, elements) =>
      let new_type_hash = map_imm_expression(type_hash);
      let new_ttag = map_imm_expression(ttag);
      let new_vtag = map_imm_expression(vtag);
      let new_elements = map_sharing(map_imm_expression, elements);
      if (new_type_hash !== type_hash
          || new_ttag !== ttag
          || new_vtag !== vtag
          || new_elements !== elements) {
        CAdt(new_type_hash, new_ttag, new_vtag, new_elements);
      } else {
        desc;
      };
    | CGetTupleItem(index, tup) =>
      let new_tup = map_imm_expression(tup);
      if (new_tup !== tup) {
        CGetTupleItem(index, new_tup);
      } else {
        desc;
      };
    | CSetTupleItem(index, tup, value) =>
      let new_tup = map_imm_expression(tup);
      let new_value = map_imm_expression(value);
      if (new_tup !== tup || new_value !== value) {
        CSetTupleItem(index, new_tup, new_value);
      } else {
        desc;
      };
    | CGetAdtItem(index, adt) =>
      let new_adt = map_imm_expression(adt);
      if (new_adt !== adt) {
        CGetAdtItem(index, new_adt);
      } else {
        desc;
      };
    | CGetAdtTag(adt) =>
      let new_adt = map_imm_expression(adt);
      if (new_adt !== adt) {
        CGetAdtTag(new_adt);
      } else {
        desc;
      };
    | CGetRecordItem(index, record) =>
      let new_record = map_imm_expression(record);
      if (new_record !== record) {
        CGetRecordItem(index, new_record);
      } else {
        desc;
      };
    | CSetRecordItem(index, record, arg) =>
      let new_record = map_imm_expression(record);
      let new_arg = map_imm_expression(arg);
      if (new_record !== record || new_arg !== arg) {
        CSetRecordItem(index, new_record, new_arg);
      } else {
        desc;
      };
    | CContinue
    | CBreak => desc
    | CReturn(expr) =>
      let new_expr = Option.map(map_imm_expression, expr);
      if (!same_option(new_expr, expr)) {
        CReturn(new_expr);
      } else {
        desc;
      };
    | CApp((func, func_type), args, tail) =>
      let new_func = map_imm_expression(func);
      let new_args = map_sharing(map_imm_expression, args);
      if (new_func !== func || new_args !== args) {
        CApp((new_func, func_type), new_args, tail);
      } else {
        desc;
      };
    | CBytes(_)
    | CString(_)
    | CNumber(_)
    | CInt32(_)
    | CInt64(_)
    | CUint32(_)
    | CUint64(_)
    | CFloat32(_)
    | CFloat64(_) => desc
    | CIf(_)
    | CFor(_)
    | CSwitch(_)
    | CLambda(_) =>
      failwith("Impossible: compound expression mapped as a simple one")
    };

  let rec map_comp_expression = comp => {
    let comp = Iter.enter_comp_expression(comp);
    switch (comp.comp_desc) {
    | CIf(cond, true_branch, false_branch) as desc =>
      let new_cond = map_imm_expression(cond);
      let new_true_branch = map_anf_expression(true_branch);
      let new_false_branch = map_anf_expression(false_branch);
      leave_comp(
        comp,
        if (new_cond === cond
            && new_true_branch === true_branch
            && new_false_branch === false_branch) {
          desc;
        } else {
          CIf(new_cond, new_true_branch, new_false_branch);
        },
      );
    | CFor(cond, inc, body) as desc =>
      let new_cond = Option.map(map_anf_expression, cond);
      let new_inc = Option.map(map_anf_expression, inc);
      let new_body = map_anf_expression(body);
      leave_comp(
        comp,
        if (same_option(new_cond, cond)
            && same_option(new_inc, inc)
            && new_body === body) {
          desc;
        } else {
          CFor(new_cond, new_inc, new_body);
        },
      );
    | CSwitch(cond, branches, default) as desc =>
      let new_cond = map_imm_expression(cond);
      let new_branches = map_sharing(map_branch, branches);
      let new_default = map_anf_expression(default);
      leave_comp(
        comp,
        if (new_cond === cond
            && new_branches === branches
            && new_default === default) {
          desc;
        } else {
          CSwitch(new_cond, new_branches, new_default);
        },
      );
    | CLambda(name, idents, (body, allocation_type), closure_status) as desc =>
      let new_body = map_anf_expression(body);
      leave_comp(
        comp,
        if (new_body === body) {
          desc;
        } else {
          CLambda(name, idents, (new_body, allocation_type), closure_status);
        },
      );
    | desc => leave_comp(comp, map_operands(desc))
    };
  }

  and map_binding = ((name, comp) as binding) => {
    let new_comp = map_comp_expression(comp);
    if (new_comp === comp) {
      binding;
    } else {
      (name, new_comp);
    };
  }

  and map_branch = ((tag, branch) as tagged_branch) => {
    let new_branch = map_anf_expression(branch);
    if (new_branch === branch) {
      tagged_branch;
    } else {
      (tag, new_branch);
    };
  }

  and map_anf_expression = anf =>
    finish_block_recursively(0, Iter.enter_anf_expression(anf))

  and finish_block_recursively = (depth, {anf_desc: desc} as anf) =>
    if (depth == max_recursion_depth) {
      finish_block_iteratively([], anf);
    } else {
      switch (desc) {
      | AELet(_, _, _, bindings, body) =>
        let new_bindings = map_sharing(map_binding, bindings);
        let new_body =
          finish_block_recursively(
            depth + 1,
            Iter.enter_anf_expression(body),
          );
        leave_let(anf, new_bindings, new_body);
      | AESeq(hd, tl) =>
        let new_hd = map_comp_expression(hd);
        let new_tl =
          finish_block_recursively(depth + 1, Iter.enter_anf_expression(tl));
        leave_seq(anf, new_hd, new_tl);
      | AEComp(comp) => leave_block_end(anf, map_comp_expression(comp))
      };
    }

  and finish_block_iteratively = (enclosing, {anf_desc: desc} as anf) =>
    switch (desc) {
    | AELet(_, _, _, bindings, body) =>
      finish_block_iteratively(
        [
          EnclosingLet(anf, map_sharing(map_binding, bindings)),
          ...enclosing,
        ],
        Iter.enter_anf_expression(body),
      )
    | AESeq(hd, tl) =>
      finish_block_iteratively(
        [EnclosingSeq(anf, map_comp_expression(hd)), ...enclosing],
        Iter.enter_anf_expression(tl),
      )
    | AEComp(comp) =>
      List.fold_left(
        finish_enclosing,
        leave_block_end(anf, map_comp_expression(comp)),
        enclosing,
      )
    };

  let map_anf_program = prog => {
    let prog = Iter.enter_anf_program(prog);
    let body = map_anf_expression(prog.body);
    Iter.leave_anf_program(
      if (body === prog.body) {
        prog;
      } else {
        {
          ...prog,
          body,
        };
      },
    );
  };
};
