type t;

let of_string: string => t;
let text: t => string;
let replace: (t, string) => unit;
let apply_change: (t, Protocol.range, string) => unit;
