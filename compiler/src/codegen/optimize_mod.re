open Binaryen;
open Grain_utils;

// Defaults from https://github.com/WebAssembly/binaryen/blob/version_134/src/pass.h#L254-L255
let default_optimize_level = 2;
let default_shrink_level = 1;

let has_gc = wasm_mod =>
  List.mem(Module.Feature.gc, Module.get_features(wasm_mod));
let has_multivalue = wasm_mod =>
  List.mem(Module.Feature.multivalue, Module.get_features(wasm_mod));
let has_strings = wasm_mod =>
  List.mem(Module.Feature.strings, Module.get_features(wasm_mod));
let has_bulk_memory = wasm_mod =>
  List.mem(Module.Feature.bulk_memory, Module.get_features(wasm_mod));

// Translation of https://github.com/WebAssembly/binaryen/blob/version_134/src/passes/pass.cpp#L785-L831
let default_global_optimization_pre_passes =
    (~optimize_level, ~shrink_level, wasm_mod) => {
  List.concat([
    // Removing duplicate functions is fast and saves work later.
    [Passes.duplicate_function_elimination],
    // Do a global cleanup before anything heavy, as it is fairly fast and can
    // save a lot of work if there is a significant amount of dead code.
    if (optimize_level >= 2) {
      [Passes.remove_unused_module_elements];
    } else {
      [];
    },
    [Passes.memory_packing],
    if (optimize_level >= 2) {
      [Passes.once_reduction];
    } else {
      [];
    },
    if (has_gc(wasm_mod) && optimize_level >= 2) {
      List.concat([
        if (Settings.get_closed_world()) {
          [
            Passes.type_refining,
            Passes.signature_pruning,
            Passes.signature_refining,
          ];
        } else {
          [];
        },
        [Passes.global_refining],
        if (Settings.get_closed_world()) {
          [
            // Global type optimization can remove fields that are not needed, which can
            // remove ref.funcs that were once assigned to vtables but are no longer
            // needed, which can allow more code to be removed globally. After those,
            // constant field propagation can be more effective.
            Passes.gto,
          ];
        } else {
          [];
        },
        [Passes.remove_unused_module_elements],
        if (Settings.get_closed_world()) {
          [
            Passes.remove_unused_types,
            // Allow ref.tests in cfp if we are aggressively optimizing for speed.
            if (optimize_level >= 3) {
              Passes.cfp_reftest;
            } else {
              Passes.cfp;
            },
          ];
        } else {
          [];
        },
        [Passes.gsi],
        if (Settings.get_closed_world()) {
          [Passes.abstract_type_refining, Passes.unsubtyping];
        } else {
          [];
        },
      ]);
    } else {
      [];
    },
  ]);
};

// Translation of https://github.com/WebAssembly/binaryen/blob/version_134/src/passes/pass.cpp#L667-L783
let default_function_optimization_passes =
    (~optimize_level, ~shrink_level, wasm_mod) => {
  List.concat([
    // All the additions here are optional if DWARF must be preserved. That is,
    // when DWARF is relevant we run fewer optimizations.
    // FIXME(BINARYEN): support DWARF in all of them.
    // Untangling to semi-ssa form is helpful (but best to ignore merges
    // so as to not introduce new copies).
    if (optimize_level >= 3 || shrink_level >= 1) {
      [Passes.ssa_nomerge];
    } else {
      [];
    },
    // if we are willing to work very very hard, flatten the IR and do opts
    // that depend on flat IR
    if (optimize_level >= 4) {
      [
        Passes.flatten,
        // LocalCSE is particularly useful after flatten (see comment in the pass
        // itself), but we must simplify locals a little first (as flatten adds many
        // new and redundant ones, which make things seem different if we do not
        // run some amount of simplify-locals first).
        Passes.simplify_locals_notee_nostructure,
        Passes.local_cse,
        // TODO(BINARYEN): add rereloop etc. here
      ];
    } else {
      [];
    },
    [
      // Add unreachables on noreturn calls before DCE, so DCE cleans them up.
      Passes.optimize_noreturn,
      Passes.dce,
      Passes.remove_unused_names,
      Passes.remove_unused_brs,
      Passes.remove_unused_names,
      Passes.optimize_instructions,
    ],
    if (has_gc(wasm_mod)) {
      [Passes.heap_store_optimization];
    } else {
      [];
    },
    if (optimize_level >= 2 || shrink_level >= 2) {
      [Passes.pick_load_signs];
    } else {
      [];
    },
    // early propagation
    if (optimize_level >= 3 || shrink_level >= 2) {
      [Passes.precompute_propagate];
    } else {
      [Passes.precompute];
    },
    if (Settings.get_low_memory_unused()) {
      if (optimize_level >= 3 || shrink_level >= 1) {
        [Passes.optimize_added_constants_propagate];
      } else {
        [Passes.optimize_added_constants];
      };
    } else {
      [];
    },
    if (optimize_level >= 2 || shrink_level >= 2) {
      [Passes.code_pushing];
    } else {
      [];
    },
    if (has_multivalue(wasm_mod)) {
      [
        // Optimize tuples before local opts (as splitting tuples can help local
        // opts), but also not too early, as we want to be after
        // optimize-instructions at least (which can remove tuple-related things).
        Passes.tuple_optimization,
      ];
    } else {
      [];
    },
    // don't create if/block return values yet, as coalesce can remove copies that
    // that could inhibit
    [
      Passes.simplify_locals_nostructure,
      Passes.vacuum, // previous pass creates garbage
      Passes.reorder_locals,
      // simplify-locals opens opportunities for optimizations
      Passes.remove_unused_brs,
    ],
    if (optimize_level > 1 && has_gc(wasm_mod)) {
      [Passes.multi_heap2local, Passes.heap2local];
    } else {
      [];
    },
    // if we are willing to work hard, also optimize copies before coalescing
    if (optimize_level >= 3 || shrink_level >= 2) {
      [
        Passes.merge_locals // very slow on e.g. sqlite
      ];
    } else {
      [];
    },
    if (optimize_level > 1 && has_gc(wasm_mod)) {
      [
        Passes.optimize_casts,
        // Coalescing may prevent subtyping (as a coalesced local must have the
        // supertype of all those combined into it), so subtype first.
        // TODO(BINARYEN): when optimizing for size, maybe the order should reverse?
        Passes.local_subtyping,
      ];
    } else {
      [];
    },
    [Passes.coalesce_locals],
    if (optimize_level >= 3 || shrink_level >= 1) {
      [Passes.local_cse];
    } else {
      [];
    },
    [
      Passes.simplify_locals,
      Passes.vacuum,
      Passes.reorder_locals,
      Passes.coalesce_locals,
      Passes.reorder_locals,
      Passes.vacuum,
    ],
    if (optimize_level >= 3 || shrink_level >= 1) {
      [Passes.code_folding];
    } else {
      [];
    },
    [
      Passes.merge_blocks, // makes remove-unused-brs more effective
      Passes.remove_unused_brs, // coalesce-locals opens opportunities
      Passes.remove_unused_names // remove-unused-brs opens opportunities
    ],
    if (optimize_level >= 3 || shrink_level >= 1) {
      [Passes.constraint_analysis];
    } else {
      [];
    },
    [
      Passes.merge_blocks // clean up new blocks from last passes
    ],
    // late propagation
    if (optimize_level >= 3 || shrink_level >= 2) {
      [Passes.precompute_propagate];
    } else {
      [Passes.precompute];
    },
    [Passes.optimize_instructions],
    if (has_gc(wasm_mod)) {
      [Passes.heap_store_optimization];
    } else {
      [];
    },
    if (optimize_level >= 2 || shrink_level >= 1) {
      [
        Passes.rse // after all coalesce-locals, and before a final vacuum
      ];
    } else {
      [];
    },
    [Passes.vacuum] // just to be safe
  ]);
};

// Translation of https://github.com/WebAssembly/binaryen/blob/version_134/src/passes/pass.cpp#L842-L883
let default_global_optimization_post_passes =
    (~optimize_level, ~shrink_level, wasm_mod) => {
  List.concat([
    if (optimize_level >= 2 || shrink_level >= 1) {
      [Passes.dae_optimizing];
    } else {
      [];
    },
    if (optimize_level >= 2 || shrink_level >= 2) {
      [Passes.inlining_optimizing];
    } else {
      [];
    },
    // Optimizations show more functions as duplicate, so run this here in Post.
    [
      Passes.duplicate_function_elimination,
      Passes.duplicate_import_elimination,
    ],
    // perform after the number of functions is reduced by inlining-optimizing
    if (shrink_level >= 2) {
      [Passes.merge_similar_functions];
    } else {
      [];
    },
    if (optimize_level >= 2 || shrink_level >= 2) {
      [Passes.simplify_globals_optimizing];
    } else {
      [Passes.simplify_globals];
    },
    [Passes.remove_unused_module_elements],
    if (has_gc(wasm_mod)
        && has_bulk_memory(wasm_mod)
        && (optimize_level >= 2 || shrink_level >= 1)) {
      [
        // Converting array.new_fixed to array.new_data inhibits optimizations that need constant expressions or know the contents of the array (and OptimizeInstructions may undo it), so only do it at the very end.
        Passes.constant_arrays_to_data,
      ];
    } else {
      [];
    },
    if (optimize_level >= 2 && has_strings(wasm_mod)) {
      [
        // Gather strings to globals right before reorder-globals, which will then
        // sort them properly.
        Passes.string_gathering,
      ];
    } else {
      [];
    },
    if (optimize_level >= 2 || shrink_level >= 1) {
      [Passes.reorder_globals];
    } else {
      [];
    },
    // may allow more inlining/dae/etc., need --converge for that
    [Passes.directize],
  ]);
};

// Lightweight global passes repeated after the initial full pass until fixed point.
// These converge hidden opportunities (e.g. directize -> inlining -> dead
// globals/types) without re-running expensive per-function passes on every iteration.
let global_convergence_passes = (~optimize_level, ~shrink_level, wasm_mod) => {
  let can_inline = optimize_level >= 2 || shrink_level >= 2;
  let can_gc_opt =
    has_gc(wasm_mod) && optimize_level >= 2 && Settings.get_closed_world();
  List.concat([
    // Recompute call-effect info so vacuum/dce can drop newly pure calls.
    [Passes.generate_global_effects],
    if (optimize_level >= 2 || shrink_level >= 1) {
      [Passes.dae_optimizing];
    } else {
      [];
    },
    if (can_inline) {
      [Passes.inlining_optimizing];
    } else {
      [];
    },
    [
      Passes.directize,
      Passes.duplicate_function_elimination,
      Passes.simplify_globals_optimizing,
      Passes.remove_unused_module_elements,
    ],
    if (can_gc_opt) {
      [
        Passes.gto,
        Passes.remove_unused_types,
        Passes.type_merging,
        if (optimize_level >= 3) {
          Passes.cfp_reftest;
        } else {
          Passes.cfp;
        },
      ];
    } else {
      [];
    },
  ]);
};

let optimize =
    (
      ~optimize_level=default_optimize_level,
      ~shrink_level=default_shrink_level,
      wasm_mod,
    ) => {
  let is_gc = has_gc(wasm_mod);

  // Stage 1: Initial full pass (Translation of Binaryen pass.cpp#L661-L665).
  // generate_global_effects is placed before function passes so vacuum/dce can
  // eliminate calls to pure functions whose results are dropped.
  let default_optimizations_passes =
    List.concat([
      default_global_optimization_pre_passes(
        ~optimize_level,
        ~shrink_level,
        wasm_mod,
      ),
      [Passes.generate_global_effects],
      default_function_optimization_passes(
        ~optimize_level,
        ~shrink_level,
        wasm_mod,
      ),
      default_global_optimization_post_passes(
        ~optimize_level,
        ~shrink_level,
        wasm_mod,
      ),
    ]);
  Module.run_passes(wasm_mod, default_optimizations_passes);

  // Stage 2: Converge global passes (directize/inlining/dae/gto/globals) up to 4
  // iterations, stopping early once function and global counts stabilize.
  let convergence_passes =
    global_convergence_passes(~optimize_level, ~shrink_level, wasm_mod);
  let get_counts = () => (
    Function.get_num_functions(wasm_mod),
    Global.get_num_globals(wasm_mod),
  );
  let rec converge = (remaining, prev_counts) =>
    if (remaining > 0) {
      Module.run_passes(wasm_mod, convergence_passes);
      let next_counts = get_counts();
      if (next_counts != prev_counts) {
        converge(remaining - 1, next_counts);
      };
    };
  converge(4, get_counts());

  // Stage 3: Run function-level passes once more to coalesce locals, fold blocks,
  // and clean up code exposed by Stage 2's inlining/devirtualization, then pack
  // constant arrays, reorder indices for smaller LEB128 encodings, and discard
  // temporary global effect metadata.
  Module.run_passes(
    wasm_mod,
    List.concat([
      default_function_optimization_passes(
        ~optimize_level,
        ~shrink_level,
        wasm_mod,
      ),
      if (is_gc
          && has_bulk_memory(wasm_mod)
          && (optimize_level >= 2 || shrink_level >= 1)) {
        [Passes.constant_arrays_to_data];
      } else {
        [];
      },
      if (is_gc) {
        [Passes.reorder_functions, Passes.reorder_types];
      } else {
        [Passes.reorder_functions];
      },
      [Passes.discard_global_effects],
      [Passes.tail_call],
    ]),
  );

  // Enable StackIR optimization for the final Module.write.
  Settings.set_generate_stack_ir(true);
  Settings.set_optimize_stack_ir(true);
};
