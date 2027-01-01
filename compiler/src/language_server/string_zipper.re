/* This file is largely adapted from the ocaml-lsp's string_zipper.ml.
   The original copyright notice is reproduced below.
   https://github.com/ocaml/ocaml-lsp/blob/1e344cdede9435f6477aabd2a1a9e0dbf2881e6c/lsp/src/string_zipper.ml */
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

open Grain_utils;

type t = {
  left: list(Substring.t),
  rel_pos: int,
  abs_pos: int,
  current: Substring.t,
  line: int,
  right: list(Substring.t),
};

let of_string = s => {
  left: [],
  rel_pos: 0,
  abs_pos: 0,
  current: Substring.of_string(s),
  line: 0,
  right: [],
};

let empty = of_string("");

let length = t => {
  let init = Substring.length(t.current);
  let init =
    List.fold_left((acc, sub) => acc + Substring.length(sub), init, t.left);
  List.fold_left((acc, sub) => acc + Substring.length(sub), init, t.right);
};

let to_string = t => {
  let dst = Bytes.create(length(t));
  let dst_pos = ref(0);
  let blit = sub => {
    Substring.blit(sub, ~dst, ~dst_pos=dst_pos^);
    dst_pos := dst_pos^ + Substring.length(sub);
  };
  List.iter(blit, List.rev(t.left));
  blit(t.current);
  List.iter(blit, t.right);
  Bytes.to_string(dst);
};

let squash = t => {
  let text = to_string(t);
  let t = {
    ...of_string(text),
    rel_pos: t.abs_pos + t.rel_pos,
    line: t.line,
  };
  (t, text);
};

let cons = (sub, list) =>
  if (Substring.length(sub) == 0) {
    list;
  } else {
    [sub, ...list];
  };

let is_end = t =>
  Substring.length(t.current) == t.rel_pos
  && (
    switch (t.right) {
    | [] => true
    | _ => false
    }
  );

let is_begin = t =>
  switch (t.left) {
  | [] => t.rel_pos == 0
  | _ => false
  };

let insert = (t, x) =>
  if (String.length(x) == 0) {
    t;
  } else {
    let current = Substring.of_string(x);
    if (t.rel_pos == 0) {
      {
        ...t,
        current,
        right: cons(t.current, t.right),
      };
    } else if (t.rel_pos == Substring.length(t.current)) {
      let abs_pos = t.abs_pos + t.rel_pos;
      {
        ...t,
        current,
        rel_pos: 0,
        left: cons(t.current, t.left),
        abs_pos,
      };
    } else {
      let (l, r) = Substring.split_at(t.current, t.rel_pos);
      let abs_pos = t.abs_pos + Substring.length(l);
      {
        ...t,
        current,
        rel_pos: 0,
        left: [l, ...t.left],
        right: [r, ...t.right],
        abs_pos,
      };
    };
  };

let advance_bytes = (t, n) => {
  let rec loop = (t, remaining) =>
    if (remaining == 0) {
      t;
    } else if (is_end(t)) {
      t;
    } else {
      let available = Substring.length(t.current) - t.rel_pos;
      if (remaining < available) {
        {
          ...t,
          rel_pos: t.rel_pos + remaining,
        };
      } else {
        let t = {
          ...t,
          rel_pos: Substring.length(t.current),
        };
        switch (t.right) {
        | [] => t
        | [current, ...right] =>
          loop(
            {
              abs_pos: t.abs_pos + Substring.length(t.current),
              left: [t.current, ...t.left],
              current,
              line: t.line,
              right,
              rel_pos: 0,
            },
            remaining - available,
          )
        };
      };
    };
  loop(t, n);
};

let peek_byte = (t, offset) => {
  let rec loop = (current, rel_pos, right, remaining) => {
    let available = Substring.length(current) - rel_pos;
    if (remaining < available) {
      Some(Substring.get(current, rel_pos + remaining));
    } else {
      switch (right) {
      | [] => None
      | [current, ...right] => loop(current, 0, right, remaining - available)
      };
    };
  };
  if (is_end(t)) {
    None;
  } else {
    loop(t.current, t.rel_pos, t.right, offset);
  };
};

let advance_char = t =>
  if (is_end(t)) {
    t;
  } else {
    let line =
      switch (Substring.get(t.current, t.rel_pos)) {
      | '\n' => t.line + 1
      | _ => t.line
      };
    let rel_pos = t.rel_pos + 1;
    if (rel_pos < Substring.length(t.current)) {
      {
        ...t,
        rel_pos,
        line,
      };
    } else {
      switch (t.right) {
      | [] => {
          ...t,
          rel_pos,
          line,
        }
      | [current, ...right] => {
          abs_pos: t.abs_pos + Substring.length(t.current),
          left: [t.current, ...t.left],
          current,
          line,
          right,
          rel_pos: 0,
        }
      };
    };
  };

let rec find_next_nl = t =>
  if (is_end(t)) {
    t;
  } else {
    switch (Substring.index_from(t.current, ~pos=t.rel_pos, '\n')) {
    | Some(rel_pos) => {
        ...t,
        rel_pos,
      }
    | None =>
      switch (t.right) {
      | [] => {
          ...t,
          rel_pos: Substring.length(t.current),
        }
      | [current, ...right] =>
        let abs_pos = t.abs_pos + Substring.length(t.current);
        find_next_nl({
          ...t,
          current,
          left: [t.current, ...t.left],
          right,
          rel_pos: 0,
          abs_pos,
        });
      }
    };
  };

let rec goto_line_forward = (t, n) =>
  if (n == 0) {
    t;
  } else if (is_end(t)) {
    t;
  } else {
    let t = find_next_nl(t);
    let t = advance_char(t);
    goto_line_forward(t, n - 1);
  };

let rec prev_newline = t =>
  if (is_begin(t)) {
    t;
  } else {
    switch (Substring.rindex_from(t.current, ~pos=t.rel_pos - 1, '\n')) {
    | Some(rel_pos) => {
        ...t,
        rel_pos,
        line: t.line - 1,
      }
    | None =>
      switch (t.left) {
      | [] => {
          ...t,
          rel_pos: 0,
        }
      | [current, ...left] =>
        prev_newline({
          ...t,
          current,
          left,
          rel_pos: Substring.length(current),
          abs_pos: t.abs_pos - Substring.length(current),
          right: [t.current, ...t.right],
        })
      }
    };
  };

let beginning_of_line = t => {
  let line = t.line;
  let t = prev_newline(t);
  if (is_begin(t) && t.line == line) {
    t;
  } else {
    advance_char(t);
  };
};

let rec goto_line_backward = (t, n) =>
  switch (n) {
  | 0 => beginning_of_line(t)
  | n => goto_line_backward(prev_newline(t), n - 1)
  };

let goto_line = (t, n) =>
  if (t.line == n) {
    beginning_of_line(t);
  } else if (t.line > n) {
    goto_line_backward(t, t.line - n);
  } else {
    goto_line_forward(t, n - t.line);
  };

let advance_codepoints = (t, ~count) => {
  let rec loop = (t, remaining) =>
    if (remaining <= 0 || is_end(t)) {
      t;
    } else {
      switch (peek_byte(t, 0)) {
      | Some('\n') => t
      | None => t
      | Some(c) =>
        let nbytes = String_utils.Utf8.utf_length_of_char(c);
        loop(advance_bytes(t, nbytes), remaining - 1);
      };
    };
  loop(t, count);
};

let goto_position = (t, position: Protocol.position) => {
  let t = goto_line(t, position.line);
  advance_codepoints(t, ~count=position.character);
};

let drop_until = (from, until) =>
  if (is_end(from)) {
    from;
  } else {
    let right =
      cons(Substring.drop(until.current, until.rel_pos), until.right);
    let left = cons(Substring.take(from.current, from.rel_pos), from.left);
    let prefix_length = from.abs_pos + from.rel_pos;
    switch (right) {
    | [current, ...right] => {
        ...from,
        right,
        left,
        abs_pos: prefix_length,
        current,
        rel_pos: 0,
      }
    | [] =>
      switch (left) {
      | [] => empty
      | [current, ...left] =>
        let rel_pos = Substring.length(current);
        let abs_pos = prefix_length - rel_pos;
        {
          ...from,
          right,
          left,
          current,
          rel_pos,
          abs_pos,
        };
      }
    };
  };

let apply_change = (t, range: Protocol.range, ~replacement) => {
  let t = goto_position(t, range.range_start);
  let t' = {
    let delta_line = range.range_end.line - range.range_start.line;
    let delta_character =
      if (delta_line == 0) {
        range.range_end.character - range.range_start.character;
      } else {
        range.range_end.character;
      };
    let t =
      if (delta_line == 0) {
        t;
      } else {
        goto_line(t, range.range_end.line);
      };
    advance_codepoints(t, ~count=delta_character);
  };
  insert(drop_until(t, t'), replacement);
};
