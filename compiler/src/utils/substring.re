/* This file is largely adapted from the ocaml-lsp's substring.ml.
   The original copyright notice is reproduced below.
   https://github.com/ocaml/ocaml-lsp/blob/1e344cdede9435f6477aabd2a1a9e0dbf2881e6c/lsp/src/substring.ml */
/* ISC License

    Copyright (c) 2018-2019, the ocaml-lsp contributors
    https://github.com/ocaml/ocaml-lsp/graphs/contributors

    Permission to use, copy, modify, and distribute this software for any
    purpose with or without fee is hereby granted, provided that the above
    copyright notice and this permission notice appear in all copies.

    THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
    WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
    MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
    ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
    WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
    ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
    OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.

   */

/** A positioned substring within a larger document. */
type t = {
  pos: int,
  len: int,
  base: string,
};

/** Create a new substring from a string. */
let of_string = base => {
  base,
  pos: 0,
  len: String.length(base),
};

/** Get the length of the substring. */
let length = t => t.len;

/** Get the character at the given index. */
let get = (t, i) => t.base.[t.pos + i];

/** Take the given number of characters from the substring. */
let take = (t, len) => {
  let len = len < 0 ? 0 : len > t.len ? t.len : len;
  {
    ...t,
    len,
  };
};

/** Drop the given number of characters from the substring. */
let drop = (t, len) => {
  let len = len < 0 ? 0 : len > t.len ? t.len : len;
  {
    base: t.base,
    pos: t.pos + len,
    len: t.len - len,
  };
};

/** Split the substring at the given index. */
let split_at = (t, n) => (take(t, n), drop(t, n));

/** Find the index of the first occurrence of the given character in the substring. */
let index_from = (t, ~pos, c) => {
  let rec loop = i =>
    if (i >= t.len) {
      None;
    } else if (get(t, i) == c) {
      Some(i);
    } else {
      loop(i + 1);
    };
  loop(pos < 0 ? 0 : pos);
};

/** Find the index of the last occurrence of the given character in the substring. */
let rindex_from = (t, ~pos, c) => {
  let rec loop = i =>
    if (i < 0) {
      None;
    } else if (get(t, i) == c) {
      Some(i);
    } else {
      loop(i - 1);
    };
  let start = pos >= t.len ? t.len - 1 : pos;
  loop(start);
};

/** Blit the substring into a byte sequence. */
let blit = (t, ~dst, ~dst_pos) => {
  Bytes.blit_string(t.base, t.pos, dst, dst_pos, t.len);
};
