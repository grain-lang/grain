let explode = string => {
  let get_char = String.get(string);
  List.init(String.length(string), get_char);
};

let starts_with = (~offset=0, string, prefix) => {
  let prefixLength = String.length(prefix);
  let stringLength = String.length(string) - offset;
  if (stringLength < prefixLength) {
    false;
  } else {
    String.sub(string, offset, prefixLength) == prefix;
  };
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

/**
Slices a string given optional zero-based [~first] and [~last] indexes. The character
at the [~last] index will not be included in the result.

If either index is a negative number, it will be treated as a reverse index from
the end of the string. e.g. [slice(~first=1, ~last=-1, "abc") === "b"].
*/
let slice = (~first=?, ~last=?, string) => {
  let stringLength = String.length(string);

  let wrapNegativeIndex = idx => idx >= 0 ? idx : stringLength + idx;

  let first = Option.fold(~none=0, ~some=wrapNegativeIndex, first);
  let last = Option.fold(~none=stringLength, ~some=wrapNegativeIndex, last);
  // Ensure we aren't working with a `last` value that is too big
  let last = last > stringLength ? stringLength : last;

  let newLength = last - first;
  if (newLength < 0) {
    "";
  } else if (newLength > stringLength) {
    string;
  } else {
    String.sub(string, first, newLength);
  };
};

type trim =
  | KeepIndent
  | FullTrim;

type line = {
  start: int,
  stop: int,
};

let is_blank = char => char == ' ' || char == '\t';

let is_whitespace = char =>
  is_blank(char) || char == '\n' || char == '\r' || char == '\012';

let rec skip_forward = (is_skipped, text, index, stop) =>
  if (index < stop && is_skipped(text.[index])) {
    skip_forward(is_skipped, text, index + 1, stop);
  } else {
    index;
  };

let rec skip_backward = (is_skipped, text, start, index) =>
  if (index > start && is_skipped(text.[index - 1])) {
    skip_backward(is_skipped, text, start, index - 1);
  } else {
    index;
  };

let comment_lines = text => {
  let length = String.length(text);
  let rec collect = (line_start, lines) => {
    let (line_end, has_line_break) =
      switch (String.index_from_opt(text, line_start, '\n')) {
      | Some(newline) => (newline, true)
      | None => (length, false)
      };
    let asterisk = skip_forward(is_blank, text, line_start, line_end);
    let start =
      if (asterisk < line_end && text.[asterisk] == '*') {
        asterisk + 1;
      } else {
        line_start;
      };
    let stop =
      if (has_line_break && line_end > start && text.[line_end - 1] == '\r') {
        line_end - 1;
      } else {
        line_end;
      };
    let line = {
      start,
      stop,
    };
    switch (has_line_break, lines) {
    | (true, []) when line_start == 0 && start == stop =>
      collect(line_end + 1, [])
    | (true, _) => collect(line_end + 1, [line, ...lines])
    | (false, _) when start == stop => List.rev(lines)
    | (false, _) => List.rev([line, ...lines])
    };
  };
  collect(0, []);
};

let common_indentation = (text, lines) => {
  let indentation =
    List.fold_left(
      (indentation, {start, stop}) => {
        let content_start = skip_forward(is_blank, text, start, stop);
        switch (indentation) {
        | _ when content_start == stop => indentation
        | None => Some(content_start - start)
        | Some(indentation) => Some(min(indentation, content_start - start))
        };
      },
      None,
      lines,
    );
  Option.value(~default=0, indentation);
};

let trim_comment_lines = (~style=FullTrim, text) => {
  let lines = comment_lines(text);
  let trim =
    switch (style) {
    | KeepIndent =>
      let indentation = common_indentation(text, lines);
      (
        ({start, stop}) => {
          let start = min(stop, start + indentation);
          {
            start,
            stop: skip_backward(is_blank, text, start, stop),
          };
        }
      );
    | FullTrim => (
        ({start, stop}) => {
          let start = skip_forward(is_whitespace, text, start, stop);
          {
            start,
            stop: skip_backward(is_whitespace, text, start, stop),
          };
        }
      )
    };
  let buffer = Buffer.create(String.length(text));
  List.iteri(
    (index, line) => {
      if (index > 0) {
        Buffer.add_char(buffer, '\n');
      };
      let {start, stop} = trim(line);
      Buffer.add_substring(buffer, text, start, stop - start);
    },
    lines,
  );
  Buffer.contents(buffer);
};

let utf_length_of_char = c => {
  switch (Char.code(c)) {
  | c when c land 0x80 == 0x00 => 1
  | c when c land 0xF0 == 0xF0 => 4
  | c when c land 0xE0 == 0xE0 => 3
  | c => 2
  };
};

let utf_length_at_offset = (str, offset) => utf_length_of_char(str.[offset]);

let is_ascii = str => {
  let len = String.length(str);
  let rec loop = i =>
    if (i >= len) {
      true;
    } else if (Char.code(str.[i]) >= 128) {
      false;
    } else {
      loop(i + 1);
    };
  loop(0);
};

// units maps a UTF-8 byte length to the number of units that character
// occupies in the encoding being converted. UTF-8 uses the byte length
// itself while UTF-16 uses 2 units for characters that need 4 bytes
// and 1 otherwise.
let of_codepoint_offset = (~units, str, col) => {
  let col = col < 0 ? 0 : col;
  let len = String.length(str);
  if (is_ascii(str)) {
    col > len ? len : col;
  } else {
    let chars = ref(0);
    let offset = ref(0);
    let unit_count = ref(0);
    while (chars^ < col && offset^ < len) {
      let nbytes = utf_length_at_offset(str, offset^);
      offset := offset^ + nbytes;
      unit_count := unit_count^ + units(nbytes);
      incr(chars);
    };
    unit_count^;
  };
};

let to_codepoint_offset = (~units, str, col) => {
  let col = col < 0 ? 0 : col;
  let len = String.length(str);
  if (is_ascii(str)) {
    col > len ? len : col;
  } else {
    let chars = ref(0);
    let offset = ref(0);
    let unit_count = ref(0);
    let break = ref(false);
    while (! break^ && offset^ < len && unit_count^ < col) {
      let nbytes = utf_length_at_offset(str, offset^);
      let next_units = unit_count^ + units(nbytes);
      // A column that lands in the middle of a character maps to the
      // code point that contains it.
      if (next_units > col) {
        break := true;
      } else {
        offset := offset^ + nbytes;
        unit_count := next_units;
        incr(chars);
      };
    };
    chars^;
  };
};

module Utf8 = {
  let utf_length_of_char = utf_length_of_char;

  let utf_length_at_offset = utf_length_at_offset;

  let sub = (str, start_chars, count_chars) => {
    // compute byte offsets
    let chars_encountered = ref(0);
    let offset = ref(0);
    let start_bytes = ref(0);
    let count_bytes = ref(0);
    while (chars_encountered^ < start_chars + count_chars) {
      offset := offset^ + utf_length_at_offset(str, offset^);
      incr(chars_encountered);
      if (start_chars == chars_encountered^) {
        start_bytes := offset^;
      };
      if (start_chars + count_chars == chars_encountered^) {
        count_bytes := offset^ - start_bytes^;
      };
    };
    String.sub(str, start_bytes^, count_bytes^);
  };

  let string_after = (str, start_chars) => {
    // compute byte offset
    let chars_encountered = ref(0);
    let offset = ref(0);
    let start_bytes = ref(0);
    while (chars_encountered^ < start_chars) {
      offset := offset^ + utf_length_at_offset(str, offset^);
      incr(chars_encountered);
      if (start_chars == chars_encountered^) {
        start_bytes := offset^;
      };
    };
    String.sub(str, start_bytes^, String.length(str) - start_bytes^);
  };

  let is_ascii = is_ascii;

  let of_codepoint_offset = (str, col) =>
    of_codepoint_offset(~units=n => n, str, col);

  let to_codepoint_offset = (str, col) =>
    to_codepoint_offset(~units=n => n, str, col);
};

module Utf16 = {
  let is_ascii = is_ascii;

  let of_codepoint_offset = (str, col) =>
    of_codepoint_offset(~units=n => n == 4 ? 2 : 1, str, col);

  let to_codepoint_offset = (str, col) =>
    to_codepoint_offset(~units=n => n == 4 ? 2 : 1, str, col);
};
