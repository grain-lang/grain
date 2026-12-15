---
title: Console
---

Utilities for working with Console input and output.

The Console module provides functions for reading input from the console and printing output to the
console. It also includes a Styled submodule for printing stylized text using ANSI escape codes.

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
from "@std/console" include Console
```

```grain
Console.output("Hello, world!")
```

```grain
Console.readLine(prompt=Some("Enter your name: "))
```

```grain
Console.readBoolean(prompt=Some("Enter a y/n: "))
```

## Values

Functions and constants included in the Console module.

### Console.**output**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
output: (str: String, ?suffix: String) => Void
```

Prints the given string to the console.

Parameters:

| param     | type     | description                                                          |
| --------- | -------- | -------------------------------------------------------------------- |
| `str`     | `String` | The string to print                                                  |
| `?suffix` | `String` | An optional suffix to print after the string. Defaults to a newline. |

### Console.**readLine**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
readLine: (?prompt: Option<String>) => Result<String, Exception>
```

Reads a line of input from the console.

Parameters:

| param     | type             | description                                          |
| --------- | ---------------- | ---------------------------------------------------- |
| `?prompt` | `Option<String>` | An optional prompt to display when reading the line. |

Returns:

| type                        | description                                                                              |
| --------------------------- | ---------------------------------------------------------------------------------------- |
| `Result<String, Exception>` | `Ok(input)` if the line was read successfully, or `Err(wasiError)` if an error occurred. |

### Console.**readNumber**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
readNumber: (?prompt: Option<String>) => Result<Number, Exception>
```

Reads a number from the console.

Numbers must be in a format accepted by `Number.parse`.

Parameters:

| param     | type             | description                                            |
| --------- | ---------------- | ------------------------------------------------------ |
| `?prompt` | `Option<String>` | An optional prompt to display when reading the number. |

Returns:

| type                        | description                                                                             |
| --------------------------- | --------------------------------------------------------------------------------------- |
| `Result<Number, Exception>` | `Ok(number)` if the number was read successfully, or `Err(error)` if an error occurred. |

### Console.**readInteger**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
readInteger:
  (?prompt: Option<String>, ?radix: Number) => Result<Number, Exception>
```

Reads an integer from the console.

Integer numbers must be in a format accepted by `Number.parseInt`.

Parameters:

| param     | type             | description                                                       |
| --------- | ---------------- | ----------------------------------------------------------------- |
| `?prompt` | `Option<String>` | An optional prompt to display when reading the integer.           |
| `?radix`  | `Number`         | The radix (base) to use when parsing the integer. Defaults to 10. |

Returns:

| type                        | description                                                                               |
| --------------------------- | ----------------------------------------------------------------------------------------- |
| `Result<Number, Exception>` | `Ok(integer)` if the integer was read successfully, or `Err(error)` if an error occurred. |

### Console.**readBoolean**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
readBoolean: (?prompt: Option<String>) => Result<Bool, Exception>
```

Reads a boolean from the console.

Boolean values map according to the following rules (non case sensitive):
- true: true
- y: true
- t: true
- 1: true
- false: false
- n: false
- f: false
- 0: false

Parameters:

| param     | type             | description                                             |
| --------- | ---------------- | ------------------------------------------------------- |
| `?prompt` | `Option<String>` | An optional prompt to display when reading the boolean. |

Returns:

| type                      | description                                                                               |
| ------------------------- | ----------------------------------------------------------------------------------------- |
| `Result<Bool, Exception>` | `Ok(boolean)` if the boolean was read successfully, or `Err(error)` if an error occurred. |

### Console.**readList**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
readList: (?prompt: Option<String>) => Result<List<String>, Exception>
```

Reads a list from the console.

Similar to `readLine`, but splits the input line into a list of strings using a comma as the separator.

Parameters:

| param     | type             | description                                          |
| --------- | ---------------- | ---------------------------------------------------- |
| `?prompt` | `Option<String>` | An optional prompt to display when reading the list. |

Returns:

| type                              | description                                                                         |
| --------------------------------- | ----------------------------------------------------------------------------------- |
| `Result<List<String>, Exception>` | `Ok(list)` if the list was read successfully, or `Err(error)` if an error occurred. |

## Console.Styled

Styled output module for printing stylized text in the console using ANSI escape codes.

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
use Console.{ module Styled }
use Styled.{ (++), type Color, type StyledDocument, text, fg }
let document = text("[")
  ++ fg(Red, text("Error"))
  ++ text("]: An error occurred.")
Styled.output(document)
```

### Types

Type declarations included in the Console.Styled module.

#### Console.Styled.**Color**

```grain
enum Color {
  Default,
  Black,
  Red,
  Green,
  Yellow,
  Blue,
  Magenta,
  Cyan,
  White,
  LightBlack,
  LightRed,
  LightGreen,
  LightYellow,
  LightBlue,
  LightMagenta,
  LightCyan,
  LightWhite,
  Indexed(Uint8),
  RGB(Uint8, Uint8, Uint8),
}
```

A console foreground or background color.

Variants:

```grain
Default
```

The terminal's default color.

```grain
Indexed(Uint8)
```

An indexed 256-color palette entry.

```grain
RGB(Uint8, Uint8, Uint8)
```

An RGB color.

#### Console.Styled.**StyledDocument**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
type StyledDocument
```

A document representing styled text for console output.

#### Console.Styled.**Config**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
record Config {
  colors: Bool,
  advanced: Bool,
}
```

The configuration for the styled output.

### Values

Functions and constants included in the Console.Styled module.

#### Console.Styled.**defaultConfig**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
defaultConfig: Config
```

The default configuration for the styled output.

#### Console.Styled.**text**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
text: (str: String) => StyledDocument
```

Creates a `StyledDocument` containing the given string.

Parameters:

| param | type     | description                                    |
| ----- | -------- | ---------------------------------------------- |
| `str` | `String` | The string to include in the `StyledDocument`. |

Returns:

| type             | description                                     |
| ---------------- | ----------------------------------------------- |
| `StyledDocument` | A `StyledDocument` containing the given string. |

#### Console.Styled.**(++)**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
(++): (left: StyledDocument, right: StyledDocument) => StyledDocument
```

Concatenates two `StyledDocument`s.

Parameters:

| param   | type             | description                  |
| ------- | ---------------- | ---------------------------- |
| `left`  | `StyledDocument` | The first `StyledDocument`.  |
| `right` | `StyledDocument` | The second `StyledDocument`. |

Returns:

| type             | description              |
| ---------------- | ------------------------ |
| `StyledDocument` | The concatenated result. |

#### Console.Styled.**fg**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
fg: (color: Color, child: StyledDocument) => StyledDocument
```

Sets the foreground color of a `StyledDocument`.

Parameters:

| param   | type             | description                                 |
| ------- | ---------------- | ------------------------------------------- |
| `color` | `Color`          | The color to set.                           |
| `child` | `StyledDocument` | The `StyledDocument` to apply the color to. |

Returns:

| type             | description                                             |
| ---------------- | ------------------------------------------------------- |
| `StyledDocument` | A `StyledDocument` with the specified foreground color. |

#### Console.Styled.**bg**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
bg: (color: Color, child: StyledDocument) => StyledDocument
```

Sets the background color of a `StyledDocument`.

Parameters:

| param   | type             | description                                 |
| ------- | ---------------- | ------------------------------------------- |
| `color` | `Color`          | The color to set.                           |
| `child` | `StyledDocument` | The `StyledDocument` to apply the color to. |

Returns:

| type             | description                                             |
| ---------------- | ------------------------------------------------------- |
| `StyledDocument` | A `StyledDocument` with the specified background color. |

#### Console.Styled.**bold**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
bold: (child: StyledDocument) => StyledDocument
```

Applies bold styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                    |
| ------- | ---------------- | ---------------------------------------------- |
| `child` | `StyledDocument` | The `StyledDocument` to apply bold styling to. |

Returns:

| type             | description                           |
| ---------------- | ------------------------------------- |
| `StyledDocument` | A `StyledDocument` with bold styling. |

#### Console.Styled.**faint**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
faint: (child: StyledDocument) => StyledDocument
```

Applies faint styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                     |
| ------- | ---------------- | ----------------------------------------------- |
| `child` | `StyledDocument` | The `StyledDocument` to apply faint styling to. |

Returns:

| type             | description                            |
| ---------------- | -------------------------------------- |
| `StyledDocument` | A `StyledDocument` with faint styling. |

#### Console.Styled.**italic**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
italic: (child: StyledDocument) => StyledDocument
```

Applies italic styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                      |
| ------- | ---------------- | ------------------------------------------------ |
| `child` | `StyledDocument` | The `StyledDocument` to apply italic styling to. |

Returns:

| type             | description                             |
| ---------------- | --------------------------------------- |
| `StyledDocument` | A `StyledDocument` with italic styling. |

#### Console.Styled.**underline**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
underline: (child: StyledDocument) => StyledDocument
```

Applies underline styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                         |
| ------- | ---------------- | --------------------------------------------------- |
| `child` | `StyledDocument` | The `StyledDocument` to apply underline styling to. |

Returns:

| type             | description                                |
| ---------------- | ------------------------------------------ |
| `StyledDocument` | A `StyledDocument` with underline styling. |

#### Console.Styled.**blink**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
blink: (child: StyledDocument) => StyledDocument
```

Applies blink styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                     |
| ------- | ---------------- | ----------------------------------------------- |
| `child` | `StyledDocument` | The `StyledDocument` to apply blink styling to. |

Returns:

| type             | description                            |
| ---------------- | -------------------------------------- |
| `StyledDocument` | A `StyledDocument` with blink styling. |

#### Console.Styled.**invert**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
invert: (child: StyledDocument) => StyledDocument
```

Applies invert styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                      |
| ------- | ---------------- | ------------------------------------------------ |
| `child` | `StyledDocument` | The `StyledDocument` to apply invert styling to. |

Returns:

| type             | description                             |
| ---------------- | --------------------------------------- |
| `StyledDocument` | A `StyledDocument` with invert styling. |

#### Console.Styled.**crossedOut**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
crossedOut: (child: StyledDocument) => StyledDocument
```

Applies crossed-out styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                           |
| ------- | ---------------- | ----------------------------------------------------- |
| `child` | `StyledDocument` | The `StyledDocument` to apply crossed-out styling to. |

Returns:

| type             | description                                  |
| ---------------- | -------------------------------------------- |
| `StyledDocument` | A `StyledDocument` with crossed-out styling. |

#### Console.Styled.**framed**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
framed: (child: StyledDocument) => StyledDocument
```

Applies framed styling to a `StyledDocument`.

Parameters:

| param   | type             | description                                      |
| ------- | ---------------- | ------------------------------------------------ |
| `child` | `StyledDocument` | The `StyledDocument` to apply framed styling to. |

Returns:

| type             | description                             |
| ---------------- | --------------------------------------- |
| `StyledDocument` | A `StyledDocument` with framed styling. |

#### Console.Styled.**output**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
output: (document: StyledDocument, ?suffix: String, ?config: Config) => Void
```

Outputs a `StyledDocument` using the selected terminal feature configuration.

Parameters:

| param      | type             | description                                                             |
| ---------- | ---------------- | ----------------------------------------------------------------------- |
| `document` | `StyledDocument` | The `StyledDocument` to output.                                         |
| `?suffix`  | `String`         | An optional suffix to print after the document. Defaults to a newline.  |
| `?config`  | `Config`         | The terminal feature configuration. Defaults to `Styled.defaultConfig`. |

