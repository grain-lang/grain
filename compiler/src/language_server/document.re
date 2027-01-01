/** A zipper of a file plus an optional cached string of its current contents. */
type t = {
  mutable zipper: String_zipper.t,
  mutable text: option(string),
};

/** Cache of documents by URI. */
let documents: Hashtbl.t(Protocol.uri, t) = Hashtbl.create(128);

/** Create a new document from a string. */
let of_string = text => {
  zipper: String_zipper.of_string(text),
  text: Some(text),
};

/** Get the current text of the document. */
let text = doc =>
  switch (doc.text) {
  | Some(text) => text
  | None =>
    let (zipper, text) = String_zipper.squash(doc.zipper);
    doc.zipper = zipper;
    doc.text = Some(text);
    text;
  };

/** Replace the current text of the document with a new string. */
let replace = (doc, text) => {
  doc.zipper = String_zipper.of_string(text);
  doc.text = Some(text);
};

/** Apply a change to the document. */
let apply_change = (doc, range, replacement) => {
  doc.zipper = String_zipper.apply_change(doc.zipper, range, ~replacement);
  doc.text = None;
};

/** Set a document in the cache. */
let set_document = (uri, source) => {
  let doc = of_string(source);
  Hashtbl.replace(documents, uri, doc);
  doc;
};

/** Get a document from the cache. */
let get_document = uri => Hashtbl.find_opt(documents, uri);

/** Remove a document from the cache. */
let remove_document = uri => {
  Hashtbl.remove(documents, uri);
};
