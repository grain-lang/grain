type t = {
  mutable zipper: String_zipper.t,
  mutable text: option(string),
};

let of_string = text => {
  zipper: String_zipper.of_string(text),
  text: Some(text),
};

let text = doc =>
  switch (doc.text) {
  | Some(text) => text
  | None =>
    let (zipper, text) = String_zipper.squash(doc.zipper);
    doc.zipper = zipper;
    doc.text = Some(text);
    text;
  };

let replace = (doc, text) => {
  doc.zipper = String_zipper.of_string(text);
  doc.text = Some(text);
};

let apply_change = (doc, range, replacement) => {
  doc.zipper = String_zipper.apply_change(doc.zipper, range, ~replacement);
  doc.text = None;
};
