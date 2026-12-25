/* This file is largely adapted from the ocaml-lsp's substring.mli.
   The original copyright notice is reproduced below.
   https://github.com/ocaml/ocaml-lsp/blob/1e344cdede9435f6477aabd2a1a9e0dbf2881e6c/lsp/src/substring.mli */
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

type t;

let of_string: string => t;
let length: t => int;
let get: (t, int) => char;
let take: (t, int) => t;
let drop: (t, int) => t;
let split_at: (t, int) => (t, t);
let index_from: (t, ~pos: int, char) => option(int);
let rindex_from: (t, ~pos: int, char) => option(int);
let blit: (t, ~dst: bytes, ~dst_pos: int) => unit;
