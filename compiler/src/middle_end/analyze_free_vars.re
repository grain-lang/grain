open Anftree;
open Grain_typed;

type analysis +=
  | FreeVars(Ident.Set.t);

let rec get_free_vars = lst =>
  switch (lst) {
  | [] => None
  | [FreeVars(x), ..._] => Some(x)
  | [_, ...tl] => get_free_vars(tl)
  };

let anf_free_vars = ({anf_analyses}) =>
  Option.get(get_free_vars(anf_analyses^));

let push_free_vars = (analyses, free_vars) =>
  analyses := [FreeVars(free_vars), ...analyses^];

let captured_vars = ref(Ident.Set.empty);

let get_captured_vars = () => captured_vars^;

let capture = free_vars =>
  captured_vars := Ident.Set.union(captured_vars^, free_vars);

let add_imm_free_var = (bound, free_vars, {imm_desc}) =>
  switch (imm_desc) {
  | ImmId(x) when !Ident.Set.mem(x, bound) => Ident.Set.add(x, free_vars)
  | _ => free_vars
  };

let add_imm_free_vars = (bound, free_vars, imms) =>
  List.fold_left(add_imm_free_var(bound), free_vars, imms);

let rec compute_lambda_free_vars = (args, body) => {
  let body_free_vars =
    add_anf_free_vars(Ident.Set.empty, Ident.Set.empty, body);
  push_free_vars(body.anf_analyses, body_free_vars);
  let free_vars =
    Ident.Set.diff(
      body_free_vars,
      Ident.Set.of_list(List.map(((arg, _)) => arg, args)),
    );
  capture(free_vars);
  free_vars;
}

and add_comp_free_vars = (bound, free_vars, {comp_desc}) =>
  switch (comp_desc) {
  | CLambda(_, args, (body, _), _) =>
    Ident.Set.fold(
      (x, free_vars) =>
        if (Ident.Set.mem(x, bound)) {
          free_vars;
        } else {
          Ident.Set.add(x, free_vars);
        },
      compute_lambda_free_vars(args, body),
      free_vars,
    )
  | CIf(cond, thn, els) =>
    let free_vars = add_imm_free_var(bound, free_vars, cond);
    let free_vars = add_anf_free_vars(bound, free_vars, thn);
    add_anf_free_vars(bound, free_vars, els);
  | CFor(cond, inc, body) =>
    let add_optional_free_vars = (free_vars, anf) =>
      Option.fold(
        ~none=free_vars,
        ~some=add_anf_free_vars(bound, free_vars),
        anf,
      );
    let free_vars = add_optional_free_vars(free_vars, cond);
    let free_vars = add_optional_free_vars(free_vars, inc);
    add_anf_free_vars(bound, free_vars, body);
  | CContinue
  | CBreak => free_vars
  | CReturn(expr) =>
    Option.fold(
      ~none=free_vars,
      ~some=add_imm_free_var(bound, free_vars),
      expr,
    )
  | CSwitch(arg, branches, default) =>
    let free_vars = add_imm_free_var(bound, free_vars, arg);
    List.fold_left(
      (free_vars, (_, branch)) =>
        add_anf_free_vars(bound, free_vars, branch),
      add_anf_free_vars(bound, free_vars, default),
      branches,
    );
  | CPrim0(_) => free_vars
  | CPrim1(_, arg)
  | CLocalAssign(_, arg)
  | CGetTupleItem(_, arg)
  | CGetAdtItem(_, arg)
  | CGetAdtTag(arg)
  | CGetRecordItem(_, arg)
  | CImmExpr(arg) => add_imm_free_var(bound, free_vars, arg)
  | CPrim2(_, arg1, arg2)
  | CBoxAssign(arg1, arg2)
  | CAssign(arg1, arg2)
  | CArrayGet(arg1, arg2)
  | CSetRecordItem(_, arg1, arg2)
  | CSetTupleItem(_, arg1, arg2) =>
    add_imm_free_vars(bound, free_vars, [arg1, arg2])
  | CArraySet(arg1, arg2, arg3) =>
    add_imm_free_vars(bound, free_vars, [arg1, arg2, arg3])
  | CApp((fn, _), args, _) =>
    add_imm_free_vars(bound, free_vars, [fn, ...args])
  | CPrimN(_, args)
  | CTuple(args)
  | CArray(args)
  | CAdt(_, _, _, args) => add_imm_free_vars(bound, free_vars, args)
  | CRecord(_, _, fields) =>
    List.fold_left(
      (free_vars, (_, arg)) => add_imm_free_var(bound, free_vars, arg),
      free_vars,
      fields,
    )
  | CNumber(_)
  | CInt32(_)
  | CInt64(_)
  | CUint32(_)
  | CUint64(_)
  | CFloat32(_)
  | CFloat64(_)
  | CBytes(_)
  | CString(_) => free_vars
  }

and add_anf_free_vars = (bound, free_vars, {anf_desc}) =>
  switch (anf_desc) {
  | AESeq(fst, rest) =>
    add_anf_free_vars(bound, add_comp_free_vars(bound, free_vars, fst), rest)
  | AEComp(comp) => add_comp_free_vars(bound, free_vars, comp)
  | AELet(_, recflag, _, binds, body) =>
    let body_bound =
      List.fold_left(
        (bound, (id, _)) => Ident.Set.add(id, bound),
        bound,
        binds,
      );
    let binds_bound =
      switch (recflag) {
      | Recursive => body_bound
      | Nonrecursive => bound
      };
    let free_vars =
      List.fold_left(
        (free_vars, (_, bind)) =>
          add_comp_free_vars(binds_bound, free_vars, bind),
        free_vars,
        binds,
      );
    add_anf_free_vars(body_bound, free_vars, body);
  };

let rec analyze_comp_lambdas = ({comp_desc}) =>
  switch (comp_desc) {
  | CLambda(_, args, (body, _), _) =>
    ignore(compute_lambda_free_vars(args, body))
  | CIf(_, thn, els) =>
    analyze_anf_lambdas(thn);
    analyze_anf_lambdas(els);
  | CFor(cond, inc, body) =>
    Option.iter(analyze_anf_lambdas, cond);
    Option.iter(analyze_anf_lambdas, inc);
    analyze_anf_lambdas(body);
  | CSwitch(_, branches, default) =>
    List.iter(((_, branch)) => analyze_anf_lambdas(branch), branches);
    analyze_anf_lambdas(default);
  | _ => ()
  }

and analyze_anf_lambdas = ({anf_desc}) =>
  switch (anf_desc) {
  | AESeq(fst, rest) =>
    analyze_comp_lambdas(fst);
    analyze_anf_lambdas(rest);
  | AEComp(comp) => analyze_comp_lambdas(comp)
  | AELet(_, _, _, binds, body) =>
    List.iter(((_, bind)) => analyze_comp_lambdas(bind), binds);
    analyze_anf_lambdas(body);
  };

let analyze = ({body}) => {
  captured_vars := Ident.Set.empty;
  analyze_anf_lambdas(body);
};
