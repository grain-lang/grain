---
title: Console
---

Utilities for working with Console input and output.

The Console module provides functions for reading input from the console and printing output to the
console.

<details disabled>
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
No other changes yet.
</details>

```grain
from "@std/console" include Console
```

```grain
Console.output("Hello, world!")
```

```grain
Console.readLine(prompt="Enter your name: ")
```

```grain
Console.readBoolean(prompt="Enter a y/n: ")
```

## Values

Functions and constants included in the Console module.

### Console.**output**

<details disabled>
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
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
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
No other changes yet.
</details>

```grain
readLine: (?prompt: String) => Result<Option<String>, Exception>
```

Reads a line of input from the console.

Parameters:

| param     | type     | description                                          |
| --------- | -------- | ---------------------------------------------------- |
| `?prompt` | `String` | An optional prompt to display when reading the line. |

Returns:

| type                                | description                                                                                                                |
| ----------------------------------- | -------------------------------------------------------------------------------------------------------------------------- |
| `Result<Option<String>, Exception>` | `Ok(Some(line))` if a line was read, `Ok(None)` if the end of input was reached, or `Err(wasiError)` if an error occurred. |

### Console.**readNumber**

<details disabled>
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
No other changes yet.
</details>

```grain
readNumber: (?prompt: String) => Result<Number, Exception>
```

Reads a number from the console.

Numbers must be in a format accepted by `Number.parse`.

Parameters:

| param     | type     | description                                            |
| --------- | -------- | ------------------------------------------------------ |
| `?prompt` | `String` | An optional prompt to display when reading the number. |

Returns:

| type                        | description                                                                             |
| --------------------------- | --------------------------------------------------------------------------------------- |
| `Result<Number, Exception>` | `Ok(number)` if the number was read successfully, or `Err(error)` if an error occurred. |

### Console.**readInteger**

<details disabled>
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
No other changes yet.
</details>

```grain
readInteger: (?prompt: String, ?radix: Number) => Result<Number, Exception>
```

Reads an integer from the console.

Integer numbers must be in a format accepted by `Number.parseInt`.

Parameters:

| param     | type     | description                                                       |
| --------- | -------- | ----------------------------------------------------------------- |
| `?prompt` | `String` | An optional prompt to display when reading the integer.           |
| `?radix`  | `Number` | The radix (base) to use when parsing the integer. Defaults to 10. |

Returns:

| type                        | description                                                                               |
| --------------------------- | ----------------------------------------------------------------------------------------- |
| `Result<Number, Exception>` | `Ok(integer)` if the integer was read successfully, or `Err(error)` if an error occurred. |

### Console.**readBoolean**

<details disabled>
<summary tabindex="-1">Added in <code>0.8.0</code></summary>
No other changes yet.
</details>

```grain
readBoolean: (?prompt: String) => Result<Bool, Exception>
```

Reads a boolean from the console.

Boolean values map according to the following rules (non case sensitive):
- true: true
- yes: true
- y: true
- t: true
- 1: true
- false: false
- no: false
- n: false
- f: false
- 0: false

Parameters:

| param     | type     | description                                             |
| --------- | -------- | ------------------------------------------------------- |
| `?prompt` | `String` | An optional prompt to display when reading the boolean. |

Returns:

| type                      | description                                                                               |
| ------------------------- | ----------------------------------------------------------------------------------------- |
| `Result<Bool, Exception>` | `Ok(boolean)` if the boolean was read successfully, or `Err(error)` if an error occurred. |

