open Anftree;
open Grain_typed;

let closure_status = (id, args, body) => {
  let globals = Analyze_globals.get_globals();
  let free_vars =
    Ident.Set.filter(
      var =>
        !Ident.Set.mem(var, globals)
        && !List.exists(((arg, _)) => Ident.compare(arg, var) == 0, args),
      Ident.Set.remove(id, Analyze_free_vars.anf_free_vars(body)),
    );
  if (Ident.Set.is_empty(free_vars)) {
    Unnecessary;
  } else {
    Precomputed(Ident.Set.elements(free_vars));
  };
};

let optimize_binding = ((id, value) as binding) =>
  switch (value.comp_desc) {
  | CLambda(name, args, (body, body_type), Uncomputed)
      when !Analyze_function_calls.has_indirect_call(id) => (
      id,
      {
        ...value,
        comp_desc:
          CLambda(
            name,
            args,
            (body, body_type),
            closure_status(id, args, body),
          ),
      },
    )
  | _ => binding
  };

module ClosuresArg: Anf_mapper.MapArgument = {
  include Anf_mapper.DefaultMapArgument;

  let leave_anf_expression = ({anf_desc: desc} as anf) =>
    switch (desc) {
    | AELet(_, _, Mutable, _, _)
    | AESeq(_)
    | AEComp(_) => anf
    | AELet(global, recursive, mutable_, bindings, body) =>
      let new_bindings = List.map(optimize_binding, bindings);
      if (List.for_all2((===), new_bindings, bindings)) {
        anf;
      } else {
        {
          ...anf,
          anf_desc: AELet(global, recursive, mutable_, new_bindings, body),
        };
      };
    };
};

module ClosuresMapper = Anf_mapper.MakeMap(ClosuresArg);

let optimize = anfprog => {
  ClosuresMapper.map_anf_program(anfprog);
};
