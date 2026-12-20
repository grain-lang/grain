open Grain_utils;

type encoding =
  | Utf8
  | Utf16;

let documents: Hashtbl.t(Protocol.uri, string) = Hashtbl.create(128);

let line_cache: Hashtbl.t(string, (string, array(string))) =
  Hashtbl.create(64);

let request_uri: ref(option(Protocol.uri)) = ref(None);

let encoding = ref(Utf16);

let encoding_to_string = encoding =>
  switch (encoding) {
  | Utf8 => "utf-8"
  | Utf16 => "utf-16"
  };

let encoding_of_string = string =>
  switch (string) {
  | "utf-8" => Some(Utf8)
  | "utf-16" => Some(Utf16)
  | _ => None
  };

let set_encoding = value => {
  encoding := value;
};

let split_lines = source => {
  Array.of_list(
    List.map(
      line =>
        if (String.ends_with(~suffix="\r", line)) {
          String.sub(line, 0, String.length(line) - 1);
        } else {
          line;
        },
      String.split_on_char('\n', source),
    ),
  );
};

let find_open_document = filename => {
  switch (Hashtbl.find_opt(documents, Utils.filename_to_uri(filename))) {
  | Some(source) => Some(source)
  | None =>
    let found = ref(None);
    Hashtbl.iter(
      (uri, source) =>
        if (Utils.uri_to_filename(uri) == filename) {
          found := Some(source);
        },
      documents,
    );
    found^;
  };
};

let read_file = filename =>
  try({
    let ic = open_in_bin(filename);
    let source = really_input_string(ic, in_channel_length(ic));
    close_in(ic);
    Some(source);
  }) {
  | _ => None
  };

let source_for_filename = filename => {
  switch (find_open_document(filename)) {
  | Some(_) as src => src
  | None => read_file(filename)
  };
};

let lines_for = (filename, source) => {
  switch (Hashtbl.find_opt(line_cache, filename)) {
  | Some((cached, lines)) when cached === source => lines
  | _ =>
    let lines = split_lines(source);
    Hashtbl.replace(line_cache, filename, (source, lines));
    lines;
  };
};

let get_line = (filename, line) => {
  switch (source_for_filename(filename)) {
  | None => None
  | Some(source) =>
    let lines = lines_for(filename, source);
    if (line >= 1 && line <= Array.length(lines)) {
      Some(lines[line - 1]);
    } else {
      None;
    };
  };
};

let uri_of_json = json =>
  switch (Protocol.uri_of_yojson(json)) {
  | Ok(uri) => Some(uri)
  | Error(_) => None
  };

let text_document_uri = fields =>
  switch (List.assoc_opt("textDocument", fields)) {
  | Some(`Assoc(td_fields)) =>
    switch (List.assoc_opt("uri", td_fields)) {
    | Some(uri_json) => uri_of_json(uri_json)
    | None => None
    }
  | _ => None
  };

let uri_from_params = json =>
  switch (json) {
  | `Assoc(fields) => text_document_uri(fields)
  | _ => None
  };

let from_lsp_character = (text, character) =>
  switch (encoding^) {
  | Utf8 => String_utils.Utf8.to_codepoint_offset(text, character)
  | Utf16 => String_utils.Utf16.to_codepoint_offset(text, character)
  };

let to_lsp_character = (text, character) =>
  switch (encoding^) {
  | Utf8 => String_utils.Utf8.of_codepoint_offset(text, character)
  | Utf16 => String_utils.Utf16.of_codepoint_offset(text, character)
  };

let from_lsp_position = (uri, position: Protocol.position) => {
  let filename = Utils.uri_to_filename(uri);
  let character =
    switch (get_line(filename, position.line + 1)) {
    | Some(text) => from_lsp_character(text, position.character)
    | None => position.character
    };
  Protocol.{
    line: position.line,
    character,
  };
};

let to_lsp_position = (uri, position: Protocol.position) => {
  let filename = Utils.uri_to_filename(uri);
  let character =
    switch (get_line(filename, position.line + 1)) {
    | Some(text) => to_lsp_character(text, position.character)
    | None => position.character
    };
  Protocol.{
    line: position.line,
    character,
  };
};

let is_position_shape = fields =>
  List.length(fields) == 2
  && (
    switch (
      List.assoc_opt("line", fields),
      List.assoc_opt("character", fields),
    ) {
    | (Some(`Int(_)), Some(`Int(_))) => true
    | _ => false
    }
  );

let scoped_uri = (fields, uri) =>
  switch (List.assoc_opt("uri", fields)) {
  | Some(uri_json) =>
    switch (uri_of_json(uri_json)) {
    | Some(_) as found => found
    | None => uri
    }
  | None =>
    switch (text_document_uri(fields)) {
    | Some(_) as found => found
    | None => uri
    }
  };

let target_uri_of = fields =>
  switch (List.assoc_opt("targetUri", fields)) {
  | Some(uri_json) => uri_of_json(uri_json)
  | None => None
  };

let is_target_key = key =>
  key == "targetRange" || key == "targetSelectionRange";

let rec map_positions = (~convert, ~uri, json) =>
  switch (json) {
  | `List(items) => `List(List.map(map_positions(~convert, ~uri), items))
  | `Assoc(fields) =>
    switch (is_position_shape(fields), uri) {
    | (true, Some(uri)) =>
      switch (Protocol.position_of_yojson(json)) {
      | Ok(position) => Protocol.position_to_yojson(convert(uri, position))
      | Error(_) => json
      }
    | _ =>
      let uri = scoped_uri(fields, uri);
      let target_uri = target_uri_of(fields);
      `Assoc(
        List.map(
          ((key, value)) => {
            let field_uri =
              if (is_target_key(key)) {
                switch (target_uri) {
                | Some(_) as found => found
                | None => uri
                };
              } else {
                uri;
              };
            (key, map_positions(~convert, ~uri=field_uri, value));
          },
          fields,
        ),
      );
    }
  | _ => json
  };

let decode_request = json =>
  map_positions(~convert=from_lsp_position, ~uri=None, json);

let begin_request = (msg: Protocol.request_message) => {
  request_uri :=
    (
      switch (msg.params) {
      | Some(params) => uri_from_params(params)
      | None => None
      }
    );
};

let encode_outbound = json =>
  map_positions(~convert=to_lsp_position, ~uri=request_uri^, json);
