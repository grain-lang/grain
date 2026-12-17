include Hashtbl.Make({
  type t = Ident.t;
  let equal = (i: Ident.t, j: Ident.t) =>
    i.stamp == j.stamp && i.name == j.name;
  let hash = (i: Ident.t) =>
    if (i.stamp == 0) {
      Hashtbl.hash(i.name);
    } else {
      i.stamp;
    };
});
