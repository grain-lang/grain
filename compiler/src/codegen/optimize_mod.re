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

let optimize =
    (
      ~optimize_level=default_optimize_level,
      ~shrink_level=default_shrink_level,
      wasm_mod,
    ) => {
  // Translation of https://github.com/WebAssembly/binaryen/blob/version_134/src/passes/pass.cpp#L661-L665
  let default_optimizations_passes =
    List.concat([
      default_global_optimization_pre_passes(
        ~optimize_level,
        ~shrink_level,
        wasm_mod,
      ),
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
};

let default_features = [
  Module.Feature.mvp,
  Module.Feature.multivalue,
  Module.Feature.tail_call,
  Module.Feature.sign_ext,
  Module.Feature.mutable_globals,
  Module.Feature.reference_types,
  Module.Feature.gc,
  Module.Feature.bulk_memory,
  Module.Feature.bulk_memory_opt,
];

let enabled_features = () =>
  if (Config.bulk_memory^) {
    default_features;
  } else {
    List.filter(
      feature =>
        feature != Module.Feature.bulk_memory
        && feature != Module.Feature.bulk_memory_opt,
      default_features,
    );
  };

let preamble_length = 8;
let target_features_name = "target_features";

let short_name = name =>
  String.make(1, Char.chr(String.length(name))) ++ name;

// binaryen.ml doesn't enable any features on read, so we enable gc with a target_features section
let gc_target_features =
  "\x00"
  ++ short_name(
       short_name(target_features_name) ++ "\x01+" ++ short_name("gc"),
     );

let with_gc_target_features = bytes =>
  Bytes.concat(
    Bytes.empty,
    [
      Bytes.sub(bytes, 0, preamble_length),
      Bytes.of_string(gc_target_features),
      Bytes.sub(
        bytes,
        preamble_length,
        Bytes.length(bytes) - preamble_length,
      ),
    ],
  );

let read_bytes = (~features, bytes) => {
  let wasm_mod = Module.read(with_gc_target_features(bytes));
  Module.set_features(wasm_mod, features);
  wasm_mod;
};

let write_bytes = wasm_mod => {
  Module.run_passes(wasm_mod, [Passes.strip_target_features]);
  Settings.set_debug_info(Config.profile^ != Config.Release);
  let (bytes, _) = Module.write(wasm_mod, None);
  Module.dispose(wasm_mod);
  bytes;
};

let validate_bytes = bytes => {
  let wasm_mod = read_bytes(~features=default_features, bytes);
  let valid = Module.validate(wasm_mod) == 1;
  Module.dispose(wasm_mod);
  valid;
};

let lower_bulk_memory_bytes = bytes => {
  let wasm_mod = read_bytes(~features=default_features, bytes);
  Module.run_passes(wasm_mod, [Passes.llvm_memory_copy_fill_lowering]);
  Module.set_features(wasm_mod, enabled_features());
  write_bytes(wasm_mod);
};

let optimize_bytes = bytes => {
  // Our compiler generates code that should never trap, so enabling this allows
  // Binaryen to perform more aggressive optimizations
  Settings.set_traps_never_happen(true);
  // Grain does not permit external edits to GC objects or function references
  // not directly exposed via imports or exports
  Settings.set_closed_world(true);
  // we set low_memory_unused := true if and only if the user has not specified a memory base.
  // This is because in many use cases in which this is specified (e.g. wasm4), users
  // will expect the static region of memory below the heap base to all be available.
  Settings.set_low_memory_unused(Option.is_none(Config.memory_base^));
  let wasm_mod = read_bytes(~features=enabled_features(), bytes);
  optimize(wasm_mod);
  Module.run_passes(wasm_mod, [Passes.strip_producers]);
  write_bytes(wasm_mod);
};
