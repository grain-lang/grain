/** A zipper of a file plus an optional cached string of its current contents. */
type t = {
  mutable zipper: String_zipper.t,
  mutable text: option(string),
};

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
