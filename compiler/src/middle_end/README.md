# Middle end

The middle end takes a typechecked program, converts it to
[A-normal form](https://en.wikipedia.org/wiki/A-normal_form) (ANF), and does
basic optimizations before passing it to codegen.

## Why ANF

ANF lets us translate directly to wasm easier, since wasm has functions. Grain
functions just map directly to wasm functions, and constructs like `CIf` and
`CFor` map directly to wasm's `if` and `loop`. CPS would make us do more work,
and we might as well avoid it if we can.

## The tree

The ANF tree is defined in `anftree.re` and has three kinds of expressions:

- `imm_expression`: an "immediate" expression that doesn't need any computation,
  like an identifier or a constant.
- `comp_expression`: a single operation, like a function call or an allocation.
  Operands are always immediates.
- `anf_expression`: a chain of bindings (`AELet`) and effects (`AESeq`), ending
  in a single value (`AEComp`).

## Linearization

`linearize.re` flattens nested expressions by creating an explicit sequence of
bindings.

## What we optimize and what's left to Binaryen

Since we also run Binaryen (wasm-opt) optimizations, we don't need to do every
optimization possible in the Grain compiler.

The optimizations we focus on are ones that are possible because of things we
know about Grain programs that Binaryen wouldn't, or ones that make it easier
for Binaryen to do its own optimizations. For example, we know which values are
closures, but Binaryen only sees the generated wasm. The main ones are:

- not allocating a closure when it's not needed
- turning boxed mutable variables into locals

We also do constant propagation and dead code elimination. Binaryen can do
those, but these allow the Grain optimizations to perform better (which in turn
means that we get better results from Binaryen).

## Optimization

`optimize.re` controls what runs and in what order. Some analyses are done
outside of the actual optimization passes, either because they can be shared or
because all of the information is needed before the optimization pass is run.

We run the analyses and then optimizations in a loop until the program doesn't
change or we hit `max_optimization_rounds`. Optimizations feed into each other,
like when propagating a constant leaves a branch dead.

### Analysis passes

- `analyze_purity`: determines which expressions have side effects.
- `analyze_free_vars`: finds free variables in each function body (which means
  they'll reference globals or be captured by a closure).
- `analyze_closure_scoped_vars`: finds captured or exported variables (meaning
  they can't just be locals).
- `analyze_tail_calls`: finds function calls in tail position.
- `analyze_globals`: determines which identifiers are globals or are imported
  identifiers.
- `analyze_function_calls`: determines whether a function is only called
  directly or if it's ever used in a first-class way.

### Optimizations

Instead of letting each optimization walk the whole tree on its own, each
optimization exposes hooks and we combine several optimizations into one
traversal. There are two traversals per round:

- Propagation
  - `optimize_constants`: propagates constants.
  - `optimize_simple_expressions`: does simple compile-time operations on
    constants.
  - `optimize_dead_assignments`: removes unused pure bindings and unused
    imports.
- Cleanup
  - `optimize_dead_branches`: replaces an `if` on a constant with the true or
    false branch.
  - `optimize_dead_statements`: removes pure expressions when the value isn't
    used.
  - `optimize_local_mutations`: turns boxed mutable variables into locals when
    they're never captured or exported.

Two optimizations run afterwards. `optimize_tail_calls` marks tail calls after
the loop, and `optimize_closures` decides which functions need a closure at the
start of codegen.

## Adding an optimization

`optimize_dead_statements.re` is an easy one to start from:

```reason
module DSEArg: Anf_mapper.MapArgument = {
  include Anf_mapper.DefaultMapArgument;

  let leave_anf_expression = ({anf_desc: desc} as a) =>
    switch (desc) {
    | AESeq(hd, tl) when get_comp_purity(hd) => tl
    | AESeq(_)
    | AELet(_)
    | AEComp(_) => a
    };
};
```

If your optimization needs information the existing analyses don't have, add a
new analysis pass for it. Then decide where it runs in `optimize.re` and add
tests in `compiler/test/suites/optimizations.re`.

This will change a ton of snapshot tests. A useful tip is to compile your test
program with `--verbose --hide-locs`, because it's easy to see what your
optimization is doing. Use `@noPervasives` (or `@runtimeMode`) to easily focus
on just your test program.

