type t;

let of_string: string => t;
let text: t => string;
let replace: (t, string) => unit;
let apply_change: (t, Protocol.range, string) => unit;

let set_document: (Protocol.uri, string) => t;

let get_document: Protocol.uri => option(t);

let remove_document: Protocol.uri => unit;
