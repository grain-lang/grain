type encoding =
  | Utf8
  | Utf16;

let documents: Hashtbl.t(Protocol.uri, string);

let encoding_to_string: encoding => string;

let encoding_of_string: string => option(encoding);

let set_encoding: encoding => unit;

let decode_request: Yojson.Safe.t => Yojson.Safe.t;

let begin_request: Protocol.request_message => unit;

let encode_outbound: Yojson.Safe.t => Yojson.Safe.t;
