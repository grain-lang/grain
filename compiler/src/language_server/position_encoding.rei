type encoding =
  | Utf8
  | Utf16;

let set_document: (Protocol.uri, string) => Document.t;

let get_document: Protocol.uri => option(Document.t);

let remove_document: Protocol.uri => unit;

let encoding_to_yojson: encoding => Yojson.Safe.t;

let encoding_of_yojson: Yojson.Safe.t => result(encoding, string);

let set_encoding: encoding => unit;

let from_lsp_range_in_source: (string, Protocol.range) => Protocol.range;

let decode_request: Yojson.Safe.t => Yojson.Safe.t;

let begin_request: Protocol.request_message => unit;

let encode_outbound: Yojson.Safe.t => Yojson.Safe.t;
