open Anftree;

let analysis_passes = [
  Analyze_purity.analyze,
  Analyze_free_vars.analyze,
  Analyze_closure_scoped_vars.analyze,
];

let translation_analysis_passes = [
  Analyze_free_vars.analyze,
  Analyze_globals.analyze,
  Analyze_function_calls.analyze,
];

module PropagationArg: Anf_mapper.MapArgument = {
  include Anf_mapper.DefaultMapArgument;

  let enter_anf_program = program =>
    Optimize_dead_assignments.DAEArg.enter_anf_program(
      Optimize_constants.ConstantPropagationArg.enter_anf_program(program),
    );

  let enter_anf_expression = Optimize_constants.ConstantPropagationArg.enter_anf_expression;

  let leave_imm_expression = imm =>
    Optimize_dead_assignments.DAEArg.leave_imm_expression(
      Optimize_constants.ConstantPropagationArg.leave_imm_expression(imm),
    );

  let leave_comp_expression = Optimize_simple_expressions.ConstantFoldingArg.leave_comp_expression;

  let leave_anf_expression = Optimize_dead_assignments.DAEArg.leave_anf_expression;

  let leave_anf_program = Optimize_dead_assignments.DAEArg.leave_anf_program;
};

module PropagationMapper = Anf_mapper.MakeMap(PropagationArg);

module CleanupArg: Anf_mapper.MapArgument = {
  include Anf_mapper.DefaultMapArgument;

  let enter_anf_program = Optimize_local_mutations.LocalMutationsArg.enter_anf_program;

  let enter_anf_expression = Optimize_dead_branches.BranchArg.enter_anf_expression;

  let leave_comp_expression = Optimize_local_mutations.LocalMutationsArg.leave_comp_expression;

  let leave_anf_expression = anf =>
    Optimize_local_mutations.LocalMutationsArg.leave_anf_expression(
      Optimize_dead_statements.DSEArg.leave_anf_expression(anf),
    );
};

module CleanupMapper = Anf_mapper.MakeMap(CleanupArg);

module TailCallsMapper = Anf_mapper.MakeMap(Optimize_tail_calls.TailCallsArg);

let optimization_passes: list(Optimization_pass.t) = [
  PropagationMapper.map_anf_program,
  CleanupMapper.map_anf_program,
];

module ClearAnalysesArg: Anf_iterator.IterArgument = {
  include Anf_iterator.DefaultIterArgument;

  let leave_comp_expression = ({comp_analyses}) => comp_analyses := [];

  let leave_anf_expression = ({anf_analyses}) => anf_analyses := [];

  let leave_anf_program = ({analyses}) => analyses := [];
};

module ClearAnalyses = Anf_iterator.MakeIter(ClearAnalysesArg);

let clear_analyses = prog => {
  ClearAnalyses.iter_anf_program(prog);
  prog;
};

let analyze = prog => List.iter(f => f(prog), analysis_passes);

let run_optimization_pass = prog =>
  List.fold_left((prog, f) => f(prog), prog, optimization_passes);

let mark_tail_calls = prog => {
  Analyze_tail_calls.analyze(prog);
  TailCallsMapper.map_anf_program(prog);
};

let max_optimization_rounds = 4;

let optimize_program = (prog: Anftree.anf_program): Anftree.anf_program => {
  let rec optimize_to_fixpoint = (rounds_left, prog) => {
    analyze(clear_analyses(prog));
    let optimized = run_optimization_pass(prog);
    if (rounds_left == 1 || optimized === prog) {
      optimized;
    } else {
      optimize_to_fixpoint(rounds_left - 1, optimized);
    };
  };

  let optimized =
    mark_tail_calls(optimize_to_fixpoint(max_optimization_rounds, prog));
  List.iter(f => f(optimized), translation_analysis_passes);
  optimized;
};
