---
title: Uint64
---

Utilities for working with the Uint64 type.

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
from "@std/uint64" include Uint64
```

```grain
1uL
```

```grain
10uL
```

```grain
18446744073709551615uL
```

## Values

Functions and constants included in the Uint64 module.

### Uint64.**fromNumber**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
fromNumber: (number: Number) => Uint64
```

Converts a Number to a Uint64.

Parameters:

| param    | type     | description          |
| -------- | -------- | -------------------- |
| `number` | `Number` | The value to convert |

Returns:

| type     | description                        |
| -------- | ---------------------------------- |
| `Uint64` | The Number represented as a Uint64 |

Throws:

`Exception.NumberNotIntlike`

* When the number is not an integer

`Exception.Overflow`

* When the number is outside the range of a Uint64

Examples:

```grain
Uint64.fromNumber(1) == 1uL
```

### Uint64.**toNumber**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
toNumber: (value: Uint64) => Number
```

Converts a Uint64 to a Number.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint64` | The value to convert |

Returns:

| type     | description                        |
| -------- | ---------------------------------- |
| `Number` | The Uint64 represented as a Number |

Examples:

```grain
Uint64.toNumber(1uL) == 1
```

### Uint64.**fromInt64**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
fromInt64: (number: Int64) => Uint64
```

Converts an Int64 to a Uint64.

Parameters:

| param    | type    | description          |
| -------- | ------- | -------------------- |
| `number` | `Int64` | The value to convert |

Returns:

| type     | description                       |
| -------- | --------------------------------- |
| `Uint64` | The Int64 represented as a Uint64 |

Examples:

```grain
Uint64.fromInt64(1L) == 1uL
```

### Uint64.**reinterpretFloat64**

<details disabled>
<summary tabindex="-1">Added in <code>0.7.0</code></summary>
No other changes yet.
</details>

```grain
reinterpretFloat64: (value: Float64) => Uint64
```

Interprets a Float64 as a Uint64.

Parameters:

| param   | type      | description          |
| ------- | --------- | -------------------- |
| `value` | `Float64` | The value to convert |

Returns:

| type     | description                         |
| -------- | ----------------------------------- |
| `Uint64` | The Float64 interpreted as a Uint64 |

Examples:

```grain
assert Uint64.reinterpretFloat64(1.0d) == 4607182418800017408uL
```

```grain
assert Uint64.reinterpretFloat64(-1.0d) == 13830554455654793216uL
```

### Uint64.**incr**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
incr: (value: Uint64) => Uint64
```

Increments the value by one.

Parameters:

| param   | type     | description            |
| ------- | -------- | ---------------------- |
| `value` | `Uint64` | The value to increment |

Returns:

| type     | description           |
| -------- | --------------------- |
| `Uint64` | The incremented value |

Examples:

```grain
Uint64.incr(1uL) == 2uL
```

```grain
Uint64.incr(18446744073709551615uL) == 0uL
```

### Uint64.**decr**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
decr: (value: Uint64) => Uint64
```

Decrements the value by one.

Parameters:

| param   | type     | description            |
| ------- | -------- | ---------------------- |
| `value` | `Uint64` | The value to decrement |

Returns:

| type     | description           |
| -------- | --------------------- |
| `Uint64` | The decremented value |

Examples:

```grain
Uint64.decr(2uL) == 1uL
```

```grain
Uint64.decr(0uL) == 18446744073709551615uL
```

### Uint64.**(+)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(+): (x: Uint64, y: Uint64) => Uint64
```

Computes the sum of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                 |
| -------- | --------------------------- |
| `Uint64` | The sum of the two operands |

Examples:

```grain
use Uint64.{ (+) }
assert 1uL + 1uL == 2uL
```

### Uint64.**(-)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(-): (x: Uint64, y: Uint64) => Uint64
```

Computes the difference of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                        |
| -------- | ---------------------------------- |
| `Uint64` | The difference of the two operands |

Examples:

```grain
use Uint64.{ (-) }
assert 2uL - 1uL == 1uL
```

### Uint64.**(*)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(*): (x: Uint64, y: Uint64) => Uint64
```

Computes the product of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                     |
| -------- | ------------------------------- |
| `Uint64` | The product of the two operands |

Examples:

```grain
use Uint64.{ (*) }
assert 2uL * 2uL == 4uL
```

### Uint64.**(/)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(/): (x: Uint64, y: Uint64) => Uint64
```

Computes the quotient of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                  |
| -------- | ---------------------------- |
| `Uint64` | The quotient of its operands |

Examples:

```grain
use Uint64.{ (/) }
assert 8uL / 2uL == 4uL
```

### Uint64.**rem**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
rem: (x: Uint64, y: Uint64) => Uint64
```

Computes the remainder of the division of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                   |
| -------- | ----------------------------- |
| `Uint64` | The remainder of its operands |

Examples:

```grain
Uint64.rem(8uL, 3uL) == 2uL
```

### Uint64.**rotl**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
rotl: (value: Uint64, amount: Uint64) => Uint64
```

Rotates the bits of the value left by the given number of bits.

Parameters:

| param    | type     | description                     |
| -------- | -------- | ------------------------------- |
| `value`  | `Uint64` | The value to rotate             |
| `amount` | `Uint64` | The number of bits to rotate by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint64` | The rotated value |

Examples:

```grain
Uint64.rotl(1uL, 1uL) == 2uL
```

```grain
Uint64.rotl(1uL, 2uL) == 4uL
```

### Uint64.**rotr**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
rotr: (value: Uint64, amount: Uint64) => Uint64
```

Rotates the bits of the value right by the given number of bits.

Parameters:

| param    | type     | description                     |
| -------- | -------- | ------------------------------- |
| `value`  | `Uint64` | The value to rotate             |
| `amount` | `Uint64` | The number of bits to rotate by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint64` | The rotated value |

Examples:

```grain
Uint64.rotr(2uL, 1uL) == 1uL
```

```grain
Uint64.rotr(4uL, 2uL) == 1uL
```

### Uint64.**(<<)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(<<): (value: Uint64, amount: Uint64) => Uint64
```

Shifts the bits of the value left by the given number of bits.

Parameters:

| param    | type     | description                    |
| -------- | -------- | ------------------------------ |
| `value`  | `Uint64` | The value to shift             |
| `amount` | `Uint64` | The number of bits to shift by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint64` | The shifted value |

Examples:

```grain
use Uint64.{ (<<) }
assert (5uL << 1uL) == 10uL
```

### Uint64.**(>>>)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(>>>): (value: Uint64, amount: Uint64) => Uint64
```

Shifts the bits of the value right by the given number of bits.

Parameters:

| param    | type     | description            |
| -------- | -------- | ---------------------- |
| `value`  | `Uint64` | The value to shift     |
| `amount` | `Uint64` | The amount to shift by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint64` | The shifted value |

Examples:

```grain
use Uint64.{ (>>>) }
assert (5uL >>> 1uL) == 2uL
```

### Uint64.**(==)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(==): (x: Uint64, y: Uint64) => Bool
```

Checks if the first value is equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint64` | The first value  |
| `y`   | `Uint64` | The second value |

Returns:

| type   | description                                                                 |
| ------ | --------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is equal to the second value or `false` otherwise |

Examples:

```grain
use Uint64.{ (==) }
assert 1uL == 1uL
```

### Uint64.**(!=)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(!=): (x: Uint64, y: Uint64) => Bool
```

Checks if the first value is not equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint64` | The first value  |
| `y`   | `Uint64` | The second value |

Returns:

| type   | description                                                                     |
| ------ | ------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is not equal to the second value or `false` otherwise |

Examples:

```grain
use Uint64.{ (!=) }
assert 1uL != 2uL
```

### Uint64.**eqz**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
eqz: (value: Uint64) => Bool
```

Checks if the given value is equal to zero.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint64` | The value to inspect |

Returns:

| type   | description                                                     |
| ------ | --------------------------------------------------------------- |
| `Bool` | `true` if the first value is equal to zero or `false` otherwise |

Examples:

```grain
Uint64.eqz(0uL) == true
```

```grain
Uint64.eqz(1uL) == false
```

### Uint64.**(<)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(<): (x: Uint64, y: Uint64) => Bool
```

Checks if the first value is less than the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint64` | The first value  |
| `y`   | `Uint64` | The second value |

Returns:

| type   | description                                                                  |
| ------ | ---------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is less than the second value or `false` otherwise |

Examples:

```grain
use Uint64.{ (<) }
assert 1uL < 2uL
```

### Uint64.**(>)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(>): (x: Uint64, y: Uint64) => Bool
```

Checks if the first value is greater than the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint64` | The first value  |
| `y`   | `Uint64` | The second value |

Returns:

| type   | description                                                                     |
| ------ | ------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is greater than the second value or `false` otherwise |

Examples:

```grain
use Uint64.{ (>) }
assert 2uL > 1uL
```

### Uint64.**(<=)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(<=): (x: Uint64, y: Uint64) => Bool
```

Checks if the first value is less than or equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint64` | The first value  |
| `y`   | `Uint64` | The second value |

Returns:

| type   | description                                                                              |
| ------ | ---------------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is less than or equal to the second value or `false` otherwise |

Examples:

```grain
use Uint64.{ (<=) }
assert 1uL <= 2uL
```

```grain
use Uint64.{ (<=) }
assert 1uL <= 1uL
```

### Uint64.**(>=)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(>=): (x: Uint64, y: Uint64) => Bool
```

Checks if the first value is greater than or equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint64` | The first value  |
| `y`   | `Uint64` | The second value |

Returns:

| type   | description                                                                                 |
| ------ | ------------------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is greater than or equal to the second value or `false` otherwise |

Examples:

```grain
use Uint64.{ (>=) }
assert 2uL >= 1uL
```

```grain
use Uint64.{ (>=) }
assert 1uL >= 1uL
```

### Uint64.**lnot**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
lnot: (value: Uint64) => Uint64
```

Computes the bitwise NOT of the given value.

Parameters:

| param   | type     | description     |
| ------- | -------- | --------------- |
| `value` | `Uint64` | The given value |

Returns:

| type     | description                                     |
| -------- | ----------------------------------------------- |
| `Uint64` | Containing the inverted bits of the given value |

Examples:

```grain
Uint64.lnot(5uL) == 18446744073709551610uL
```

### Uint64.**(&)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(&): (x: Uint64, y: Uint64) => Uint64
```

Computes the bitwise AND (`&`) on the given operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                                                                                     |
| -------- | ----------------------------------------------------------------------------------------------- |
| `Uint64` | Containing a `1` in each bit position for which the corresponding bits of both operands are `1` |

Examples:

```grain
use Uint64.{ (&) }
assert (3uL & 4uL) == 0uL
```

### Uint64.**(|)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(|): (x: Uint64, y: Uint64) => Uint64
```

Computes the bitwise OR (`|`) on the given operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                                                                                               |
| -------- | --------------------------------------------------------------------------------------------------------- |
| `Uint64` | Containing a `1` in each bit position for which the corresponding bits of either or both operands are `1` |

Examples:

```grain
use Uint64.{ (|) }
assert (3uL | 4uL) == 7uL
```

### Uint64.**(^)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(^): (x: Uint64, y: Uint64) => Uint64
```

Computes the bitwise XOR (`^`) on the given operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint64` | The first operand  |
| `y`   | `Uint64` | The second operand |

Returns:

| type     | description                                                                                                    |
| -------- | -------------------------------------------------------------------------------------------------------------- |
| `Uint64` | Containing a `1` in each bit position for which the corresponding bits of either but not both operands are `1` |

Examples:

```grain
use Uint64.{ (^) }
assert (3uL ^ 5uL) == 6uL
```

### Uint64.**clz**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
clz: (value: Uint64) => Uint64
```

Counts the number of leading zero bits in the value.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint64` | The value to inspect |

Returns:

| type     | description                 |
| -------- | --------------------------- |
| `Uint64` | The amount of leading zeros |

Examples:

```grain
Uint64.clz(1uL) == 63uL
```

```grain
Uint64.clz(4uL) == 61uL
```

### Uint64.**ctz**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
ctz: (value: Uint64) => Uint64
```

Counts the number of trailing zero bits in the value.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint64` | The value to inspect |

Returns:

| type     | description                  |
| -------- | ---------------------------- |
| `Uint64` | The amount of trailing zeros |

Examples:

```grain
Uint64.ctz(1uL) == 0uL
```

```grain
Uint64.ctz(4uL) == 2uL
```

### Uint64.**popcnt**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
popcnt: (value: Uint64) => Uint64
```

Counts the number of bits set to `1` in the value, also known as a population count.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint64` | The value to inspect |

Returns:

| type     | description                         |
| -------- | ----------------------------------- |
| `Uint64` | The amount of 1-bits in its operand |

Examples:

```grain
Uint64.popcnt(1uL) == 1uL
```

```grain
Uint64.popcnt(3uL) == 2uL
```

