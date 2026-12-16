type process =
  | Short_lived
  | Long_running;

let set_by_environment =
  Option.is_some(Sys.getenv_opt("OCAMLRUNPARAM"))
  || Option.is_some(Sys.getenv_opt("CAMLRUNPARAM"));

let configure = process =>
  if (!set_by_environment) {
    let settings = Gc.get();
    Gc.set(
      switch (process) {
      | Short_lived => {
          ...settings,
          minor_heap_size: 512 * 1024,
          space_overhead: 200,
        }
      | Long_running => {
          ...settings,
          minor_heap_size: 512 * 1024,
        }
      },
    );
  };
