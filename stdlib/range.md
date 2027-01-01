---
title: Range
---

Utilities for working with ranges.

A range represents an interval—a set of values with a beginning and an end.

All functions in this module treat ranges as exclusive, but inclusive versions
of all APIs are available in the `Inclusive` submodule.

<details>
<summary>Added in <code>0.3.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.6.0</code></td><td>Treats all ranges as exclusive</td></tr>
</tbody>
</table>
</details>

```grain
from "@std/range" include Range
```

```grain
{ rangeStart: 0, rangeEnd: 10 }
```

```grain
{ rangeStart: 10, rangeEnd: 0 }
```

```grain
{ rangeStart: 'a', rangeEnd: 'z' }
```

```grain
Range.inRange(1, { rangeStart: 0, rangeEnd: 10 }) == true
```

```grain
Range.inRange('c', { rangeStart: 'a', rangeEnd: 'z' }) == true
```

```grain
Range.inRange(10, { rangeStart: 0, rangeEnd: 10 }) == false
```

```grain
Range.Inclusive.inRange(10, { rangeStart: 0, rangeEnd: 10 }) == true
```

## Values

Functions and constants included in the Range module.

### Range.**inRange**

<details>
<summary>Added in <code>0.3.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.6.0</code></td><td>Treats all ranges as exclusive</td></tr>
<tr><td><code>next</code></td><td>Add support for non-numeric ranges via a comparator function</td></tr>
</tbody>
</table>
</details>

```grain
inRange:
  (?compare: ((value1: a, value2: a) => Number), value: a, range: Range<a>) =>
   Bool
```

Checks if the given value is within the range.

Parameters:

| param      | type                               | description                                |
| ---------- | ---------------------------------- | ------------------------------------------ |
| `?compare` | `(value1: a, value2: a) => Number` | The comparator function used for ordering. |
| `value`    | `a`                                | The value being checked                    |
| `range`    | `Range<a>`                         | The range to check within                  |

Returns:

| type   | description                                                      |
| ------ | ---------------------------------------------------------------- |
| `Bool` | `true` if the value is within the given range, otherwise `false` |

Examples:

```grain
Range.inRange(1, { rangeStart: 0, rangeEnd: 2 }) == true
```

```grain
Range.inRange(10, { rangeStart: 0, rangeEnd: 2 }) == false
```

```grain
Range.inRange('b', { rangeStart: 'a', rangeEnd: 'c' }) == true
```

```grain
Range.inRange(compare=(a, b) => b - a, 5, { rangeStart: 5, rangeEnd: 1 }) == true
```

```grain
let compare = ((a1, b1), (a2, b2)) => {
  let c = a1 - a2
  if (c != 0) c else b1 - b2
}
Range.inRange(compare=compare, (1, 2), { rangeStart: (1, 0), rangeEnd: (1, 5) }) == true
```

### Range.**intersection**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
intersection:
  (?compare: ((value1: a, value2: a) => Number), range1: Range<a>,
   range2: Range<a>) => Option<Range<a>>
```

Computes the intersection of the two ranges.

Parameters:

| param      | type                               | description                               |
| ---------- | ---------------------------------- | ----------------------------------------- |
| `?compare` | `(value1: a, value2: a) => Number` | The comparator function used for ordering |
| `range1`   | `Range<a>`                         | The first range                           |
| `range2`   | `Range<a>`                         | The second range                          |

Returns:

| type               | description                                                                        |
| ------------------ | ---------------------------------------------------------------------------------- |
| `Option<Range<a>>` | `Some(range)` containing the intersecting range if one exists, or `None` otherwise |

Examples:

```grain
Range.intersection({ rangeStart: 0, rangeEnd: 3 }, { rangeStart: 2, rangeEnd: 5 }) == Some({ rangeStart: 2, rangeEnd: 3 })
```

```grain
Range.intersection({ rangeStart: 0, rangeEnd: 2 }, { rangeStart: 2, rangeEnd: 4 }) == None
```

```grain
Range.intersection({ rangeStart: 'a', rangeEnd: 'd' }, { rangeStart: 'c', rangeEnd: 'f' }) == Some({ rangeStart: 'c', rangeEnd: 'd' })
```

### Range.**forEach**

<details>
<summary>Added in <code>0.3.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.6.0</code></td><td>Treats all ranges as exclusive</td></tr>
</tbody>
</table>
</details>

```grain
forEach: (fn: (Number => Void), range: Range<Number>) => Void
```

Calls the given function with each number in the range.

For increasing ranges, the value is increased by `1` in each iteration,
and for decreasing ranges, the value is decreased by `1`. The value is
always changed by `1`, even if non-integer values were provided in the range.

Parameters:

| param   | type             | description                                             |
| ------- | ---------------- | ------------------------------------------------------- |
| `fn`    | `Number => Void` | The function to be executed on each number in the range |
| `range` | `Range<Number>`  | The range to iterate                                    |

Examples:

```grain
Range.forEach(val => print(val), { rangeStart: 0, rangeEnd: 2 })
```

### Range.**map**

<details>
<summary>Added in <code>0.3.2</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.6.0</code></td><td>Treats all ranges as exclusive</td></tr>
</tbody>
</table>
</details>

```grain
map: (fn: (Number => a), range: Range<Number>) => List<a>
```

Produces a list by calling the given function on each number included in the range.

For increasing ranges, the value is increased by `1` in each iteration,
and for decreasing ranges, the value is decreased by `1`. The value is
always changed by `1`, even if non-integer values were provided in the range.

Parameters:

| param   | type            | description                                                                                |
| ------- | --------------- | ------------------------------------------------------------------------------------------ |
| `fn`    | `Number => a`   | The function called on each number in the range that returns the value for the output list |
| `range` | `Range<Number>` | The range to iterate                                                                       |

Returns:

| type      | description                                         |
| --------- | --------------------------------------------------- |
| `List<a>` | A list containing all values returned from the `fn` |

Examples:

```grain
Range.map(val => val * 2, { rangeStart: 0, rangeEnd: 3 }) == [0, 2, 4]
```

## Range.Inclusive

Utilities for working with inclusive ranges.

An inclusive range represents an interval—a set of values with a beginning and an end.

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
from "@std/range" include Range
use Range.{ module Inclusive }
Inclusive.inRange(1, { rangeStart: 0, rangeEnd: 1 }) == true
```

### Values

Functions and constants included in the Range.Inclusive module.

#### Range.Inclusive.**inRange**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.3.0</code></td><td>Root APIs originally handled Inclusive & Exclusive variants</td></tr>
<tr><td><code>next</code></td><td>Add support for non-numeric ranges via a comparator function</td></tr>
</tbody>
</table>
</details>

```grain
inRange:
  (?compare: ((value1: a, value2: a) => Number), value: a, range: Range<a>) =>
   Bool
```

Checks if the given value is within the range.

Parameters:

| param      | type                               | description                                |
| ---------- | ---------------------------------- | ------------------------------------------ |
| `?compare` | `(value1: a, value2: a) => Number` | The comparator function used for ordering. |
| `value`    | `a`                                | The value being checked                    |
| `range`    | `Range<a>`                         | The range to check within                  |

Returns:

| type   | description                                                                  |
| ------ | ---------------------------------------------------------------------------- |
| `Bool` | `true` if the value is within the given range (inclusive), otherwise `false` |

Examples:

```grain
Range.Inclusive.inRange(1, { rangeStart: 0, rangeEnd: 1 }) == true
```

```grain
Range.Inclusive.inRange(10, { rangeStart: 0, rangeEnd: 2 }) == false
```

```grain
Range.Inclusive.inRange('c', { rangeStart: 'a', rangeEnd: 'c' }) == true
```

```grain
Range.Inclusive.inRange(compare=(a, b) => b - a, 5, { rangeStart: 5, rangeEnd: 1 }) == true
```

```grain
let compare = ((a1, b1), (a2, b2)) => {
  let c = a1 - a2
  if (c != 0) c else b1 - b2
}
Range.Inclusive.inRange(compare=compare, (1, 2), { rangeStart: (1, 0), rangeEnd: (1, 5) }) == true
```

#### Range.Inclusive.**intersection**

<details disabled>
<summary tabindex="-1">Added in <code>next</code></summary>
No other changes yet.
</details>

```grain
intersection:
  (?compare: ((value1: a, value2: a) => Number), range1: Range<a>,
   range2: Range<a>) => Option<Range<a>>
```

Computes the intersection of the two ranges.

Parameters:

| param      | type                               | description                               |
| ---------- | ---------------------------------- | ----------------------------------------- |
| `?compare` | `(value1: a, value2: a) => Number` | The comparator function used for ordering |
| `range1`   | `Range<a>`                         | The first range                           |
| `range2`   | `Range<a>`                         | The second range                          |

Returns:

| type               | description                                                                        |
| ------------------ | ---------------------------------------------------------------------------------- |
| `Option<Range<a>>` | `Some(range)` containing the intersecting range if one exists, or `None` otherwise |

Examples:

```grain
Range.Inclusive.intersection({ rangeStart: 0, rangeEnd: 2 }, { rangeStart: 2, rangeEnd: 4 }) == Some({ rangeStart: 2, rangeEnd: 2 })
```

```grain
Range.Inclusive.intersection({ rangeStart: 0, rangeEnd: 1 }, { rangeStart: 2, rangeEnd: 3 }) == None
```

```grain
Range.Inclusive.intersection({ rangeStart: 'a', rangeEnd: 'c' }, { rangeStart: 'c', rangeEnd: 'e' }) == Some({ rangeStart: 'c', rangeEnd: 'c' })
```

#### Range.Inclusive.**forEach**

<details>
<summary>Added in <code>0.3.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.3.0</code></td><td>Root APIs originally handled Inclusive & Exclusive variants</td></tr>
</tbody>
</table>
</details>

```grain
forEach: (fn: (Number => Void), range: Range<Number>) => Void
```

Calls the given function with each number in the range.

For increasing ranges, the value is increased by `1` in each iteration,
and for decreasing ranges, the value is decreased by `1`. The value is
always changed by `1`, even if non-integer values were provided in the range.

Parameters:

| param   | type             | description                                             |
| ------- | ---------------- | ------------------------------------------------------- |
| `fn`    | `Number => Void` | The function to be executed on each number in the range |
| `range` | `Range<Number>`  | The range to iterate                                    |

Examples:

```grain
Range.Inclusive.forEach(val => print(val), { rangeStart: 0, rangeEnd: 2 })
```

#### Range.Inclusive.**map**

<details>
<summary>Added in <code>0.3.2</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.3.0</code></td><td>Root APIs originally handled Inclusive & Exclusive variants</td></tr>
</tbody>
</table>
</details>

```grain
map: (fn: (Number => a), range: Range<Number>) => List<a>
```

Produces a list by calling the given function on each number included in the range.

For increasing ranges, the value is increased by `1` in each iteration,
and for decreasing ranges, the value is decreased by `1`. The value is
always changed by `1`, even if non-integer values were provided in the range.

Parameters:

| param   | type            | description                                                                                |
| ------- | --------------- | ------------------------------------------------------------------------------------------ |
| `fn`    | `Number => a`   | The function called on each number in the range that returns the value for the output list |
| `range` | `Range<Number>` | The range to iterate                                                                       |

Returns:

| type      | description                                         |
| --------- | --------------------------------------------------- |
| `List<a>` | A list containing all values returned from the `fn` |

Examples:

```grain
Range.Inclusive.map(val => val * 2, { rangeStart: 0, rangeEnd: 2 }) == [0, 2, 4]
```

