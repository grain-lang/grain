open Grain_utils;
open Grain_typed;

[@deriving yojson({strict: false})]
type link_support_capability = {
  [@key "linkSupport"] [@default false]
  link_support: bool,
};

// https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocument_definition
// https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocument_typeDefinition
[@deriving yojson({strict: false})]
type text_document_client_capability = {
  [@key "definition"] [@default None]
  definition: option(link_support_capability),
  [@key "typeDefinition"] [@default None]
  type_definition: option(link_support_capability),
};

// https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#generalClientCapabilities
[@deriving yojson({strict: false})]
type general_client_capability = {
  [@key "positionEncodings"] [@default None]
  position_encodings: option(list(string)),
};

[@deriving yojson({strict: false})]
type client_capabilities = {
  [@key "textDocument"] [@default None]
  text_document: option(text_document_client_capability),
  [@default None]
  general: option(general_client_capability),
};

let client_definition_link_support = ref(false);
let client_type_definition_link_support = ref(false);

// https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#initializeParams
module RequestParams = {
  [@deriving yojson({strict: false})]
  type client_info = {
    name: string,
    [@default None]
    version: option(string),
  };

  // TODO: Implement the rest of the fields
  [@deriving yojson({strict: false})]
  type t = {
    [@key "processId"]
    process_id: option(int),
    [@key "clientInfo"] [@default None]
    client_info: option(client_info),
    [@default None]
    locale: option(string),
    [@key "rootUri"]
    root_uri: option(Protocol.uri),
    [@default "off"]
    trace: Protocol.trace_value,
    [@key "capabilities"] [@default None]
    capabilities: option(client_capabilities),
  };
};

// (definition linkSupport, typeDefinition linkSupport)
let take_text_document_link_support = (params: RequestParams.t) =>
  switch (params.capabilities) {
  | Some({text_document: Some({definition, type_definition}), general: _}) => (
      switch (definition) {
      | None => false
      | Some({link_support}) => link_support
      },
      switch (type_definition) {
      | None => false
      | Some({link_support}) => link_support
      },
    )
  | _ => (false, false)
  };

// https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#initializeResult
module ResponseResult = {
  [@deriving yojson]
  type code_values = {
    [@key "resolveProvider"]
    resolve_provider: bool,
  };

  [@deriving yojson]
  type lsp_capabilities = {
    [@key "documentFormattingProvider"]
    document_formatting_provider: bool,
    [@key "textDocumentSync"]
    text_document_sync: Protocol.text_document_sync_kind,
    [@key "hoverProvider"]
    hover_provider: bool,
    [@key "definitionProvider"]
    definition_provider: bool,
    [@key "typeDefinitionProvider"]
    type_definition_provider: bool,
    [@key "referencesProvider"]
    references_provider: bool,
    [@key "documentSymbolProvider"]
    document_symbol_provider: bool,
    [@key "codeActionProvider"]
    code_action_provider: bool,
    [@key "codeLensProvider"]
    code_lens_provider: code_values,
    [@key "documentHighlightProvider"]
    document_highlight_provider: bool,
    [@key "documentRangeFormattingProvider"]
    document_range_formatting_provider: bool,
    [@key "renameProvider"]
    rename_provider: bool,
    [@key "inlayHintProvider"]
    inlay_hint_provider: Protocol.inlay_hint_options,
    [@key "positionEncoding"]
    position_encoding: string,
  };
  [@deriving yojson]
  type t = {capabilities: lsp_capabilities};

  let capabilities = encoding => {
    document_formatting_provider: true,
    text_document_sync: Full,
    hover_provider: true,
    definition_provider: true,
    type_definition_provider: true,
    references_provider: false,
    document_symbol_provider: true,
    code_action_provider: true,
    code_lens_provider: {
      resolve_provider: false,
    },
    document_highlight_provider: false,
    document_range_formatting_provider: false,
    rename_provider: false,
    inlay_hint_provider: {
      resolve_provider: false,
    },
    position_encoding: Position_encoding.encoding_to_string(encoding),
  };
};

// Prefer UTF-8 when the client offers it. UTF-16 is required and is the default.
let choose_position_encoding = (params: RequestParams.t) =>
  switch (params.capabilities) {
  | Some({general: Some({position_encodings: Some(encodings)}), _}) =>
    if (List.exists(
          e =>
            Position_encoding.encoding_of_string(e)
            == Some(Position_encoding.Utf8),
          encodings,
        )) {
      Position_encoding.Utf8;
    } else {
      Position_encoding.Utf16;
    }
  | _ => Position_encoding.Utf16
  };

let set_project_root_from_uri = root_uri => {
  switch (root_uri) {
  | Some(uri) =>
    let path = Utils.uri_to_filename(uri);
    switch (Fp.absoluteCurrentPlatform(path)) {
    | Some(abs) => Config.project_root := abs
    | None => ()
    };
  | None => ()
  };
};

let process =
    (
      ~id: Protocol.message_id,
      ~compiled_code: Hashtbl.t(Protocol.uri, Lsp_types.code),
      ~documents: Hashtbl.t(Protocol.uri, string),
      params: RequestParams.t,
    ) => {
  let (definition_ls, type_definition_ls) =
    take_text_document_link_support(params);
  client_definition_link_support := definition_ls;
  client_type_definition_link_support := type_definition_ls;
  let encoding = choose_position_encoding(params);
  Position_encoding.set_encoding(encoding);
  // The initialize request can set up the initial trace level
  Trace.set_level(params.trace);
  set_project_root_from_uri(params.root_uri);
  Protocol.response(
    ~id,
    ResponseResult.to_yojson({
      capabilities: ResponseResult.capabilities(encoding),
    }),
  );
};
