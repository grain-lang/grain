---
title: Uint32
---

Utilities for working with the Uint32 type.

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
from "@std/uint32" include Uint32
```

```grain
1ul
```

```grain
10ul
```

```grain
4294967295ul
```

## Values

Functions and constants included in the Uint32 module.

### Uint32.**fromNumber**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
fromNumber: (number: Number) => Uint32
```

Converts a Number to a Uint32.

Parameters:

| param    | type     | description          |
| -------- | -------- | -------------------- |
| `number` | `Number` | The value to convert |

Returns:

| type     | description                        |
| -------- | ---------------------------------- |
| `Uint32` | The Number represented as a Uint32 |

Throws:

`Exception.NumberNotIntlike`

* When the number is not an integer

`Exception.Overflow`

* When the number is outside the range of a Uint32

Examples:

```grain
Uint32.fromNumber(1) == 1ul
```

### Uint32.**toNumber**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
toNumber: (value: Uint32) => Number
```

Converts a Uint32 to a Number.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint32` | The value to convert |

Returns:

| type     | description                        |
| -------- | ---------------------------------- |
| `Number` | The Uint32 represented as a Number |

Examples:

```grain
Uint32.toNumber(1ul) == 1
```

### Uint32.**fromInt32**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
fromInt32: (number: Int32) => Uint32
```

Converts an Int32 to a Uint32.

Parameters:

| param    | type    | description          |
| -------- | ------- | -------------------- |
| `number` | `Int32` | The value to convert |

Returns:

| type     | description                       |
| -------- | --------------------------------- |
| `Uint32` | The Int32 represented as a Uint32 |

Examples:

```grain
Uint32.fromInt32(1l) == 1ul
```

### Uint32.**reinterpretFloat32**

<details disabled>
<summary tabindex="-1">Added in <code>0.7.0</code></summary>
No other changes yet.
</details>

```grain
reinterpretFloat32: (value: Float32) => Uint32
```

Interprets a Float32 as a Uint32.

Parameters:

| param   | type      | description          |
| ------- | --------- | -------------------- |
| `value` | `Float32` | The value to convert |

Returns:

| type     | description                         |
| -------- | ----------------------------------- |
| `Uint32` | The Float32 interpreted as a Uint32 |

Examples:

```grain
assert Uint32.reinterpretFloat32(1.0f) == 1065353216ul
```

```grain
assert Uint32.reinterpretFloat32(-1.0f) == 3212836864ul
```

### Uint32.**incr**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
incr: (value: Uint32) => Uint32
```

Increments the value by one.

Parameters:

| param   | type     | description            |
| ------- | -------- | ---------------------- |
| `value` | `Uint32` | The value to increment |

Returns:

| type     | description           |
| -------- | --------------------- |
| `Uint32` | The incremented value |

Examples:

```grain
Uint32.incr(1ul) == 2ul
```

```grain
Uint32.incr(4294967295ul) == 0ul
```

### Uint32.**decr**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
decr: (value: Uint32) => Uint32
```

Decrements the value by one.

Parameters:

| param   | type     | description            |
| ------- | -------- | ---------------------- |
| `value` | `Uint32` | The value to decrement |

Returns:

| type     | description           |
| -------- | --------------------- |
| `Uint32` | The decremented value |

Examples:

```grain
Uint32.decr(2ul) == 1ul
```

```grain
Uint32.decr(0ul) == 4294967295ul
```

### Uint32.**(+)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(+): (x: Uint32, y: Uint32) => Uint32
```

Computes the sum of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                 |
| -------- | --------------------------- |
| `Uint32` | The sum of the two operands |

Examples:

```grain
use Uint32.{ (+) }
assert 1ul + 1ul == 2ul
```

### Uint32.**(-)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(-): (x: Uint32, y: Uint32) => Uint32
```

Computes the difference of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                        |
| -------- | ---------------------------------- |
| `Uint32` | The difference of the two operands |

Examples:

```grain
use Uint32.{ (-) }
assert 2ul - 1ul == 1ul
```

### Uint32.**(*)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(*): (x: Uint32, y: Uint32) => Uint32
```

Computes the product of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                     |
| -------- | ------------------------------- |
| `Uint32` | The product of the two operands |

Examples:

```grain
use Uint32.{ (*) }
assert 2ul * 2ul == 4ul
```

### Uint32.**(/)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(/): (x: Uint32, y: Uint32) => Uint32
```

Computes the quotient of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                  |
| -------- | ---------------------------- |
| `Uint32` | The quotient of its operands |

Examples:

```grain
use Uint32.{ (/) }
assert 8ul / 2ul == 4ul
```

### Uint32.**rem**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
rem: (x: Uint32, y: Uint32) => Uint32
```

Computes the remainder of the division of its operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                   |
| -------- | ----------------------------- |
| `Uint32` | The remainder of its operands |

Examples:

```grain
Uint32.rem(8ul, 3ul) == 2ul
```

### Uint32.**rotl**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
rotl: (value: Uint32, amount: Uint32) => Uint32
```

Rotates the bits of the value left by the given number of bits.

Parameters:

| param    | type     | description                     |
| -------- | -------- | ------------------------------- |
| `value`  | `Uint32` | The value to rotate             |
| `amount` | `Uint32` | The number of bits to rotate by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint32` | The rotated value |

Examples:

```grain
Uint32.rotl(1ul, 1ul) == 2ul
```

```grain
Uint32.rotl(1ul, 2ul) == 4ul
```

### Uint32.**rotr**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
rotr: (value: Uint32, amount: Uint32) => Uint32
```

Rotates the bits of the value right by the given number of bits.

Parameters:

| param    | type     | description                     |
| -------- | -------- | ------------------------------- |
| `value`  | `Uint32` | The value to rotate             |
| `amount` | `Uint32` | The number of bits to rotate by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint32` | The rotated value |

Examples:

```grain
Uint32.rotr(2ul, 1ul) == 1ul
```

```grain
Uint32.rotr(4ul, 2ul) == 1ul
```

### Uint32.**(<<)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(<<): (value: Uint32, amount: Uint32) => Uint32
```

Shifts the bits of the value left by the given number of bits.

Parameters:

| param    | type     | description                    |
| -------- | -------- | ------------------------------ |
| `value`  | `Uint32` | The value to shift             |
| `amount` | `Uint32` | The number of bits to shift by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint32` | The shifted value |

Examples:

```grain
use Uint32.{ (<<) }
assert (5ul << 1ul) == 10ul
```

### Uint32.**(>>>)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(>>>): (value: Uint32, amount: Uint32) => Uint32
```

Shifts the bits of the value right by the given number of bits.

Parameters:

| param    | type     | description            |
| -------- | -------- | ---------------------- |
| `value`  | `Uint32` | The value to shift     |
| `amount` | `Uint32` | The amount to shift by |

Returns:

| type     | description       |
| -------- | ----------------- |
| `Uint32` | The shifted value |

Examples:

```grain
use Uint32.{ (>>>) }
assert (5ul >>> 1ul) == 2ul
```

### Uint32.**(==)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(==): (x: Uint32, y: Uint32) => Bool
```

Checks if the first value is equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint32` | The first value  |
| `y`   | `Uint32` | The second value |

Returns:

| type   | description                                                                 |
| ------ | --------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is equal to the second value or `false` otherwise |

Examples:

```grain
use Uint32.{ (==) }
assert 1ul == 1ul
```

### Uint32.**(!=)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(!=): (x: Uint32, y: Uint32) => Bool
```

Checks if the first value is not equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint32` | The first value  |
| `y`   | `Uint32` | The second value |

Returns:

| type   | description                                                                     |
| ------ | ------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is not equal to the second value or `false` otherwise |

Examples:

```grain
use Uint32.{ (!=) }
assert 1ul != 2ul
```

### Uint32.**eqz**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
eqz: (value: Uint32) => Bool
```

Checks if the given value is equal to zero.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint32` | The value to inspect |

Returns:

| type   | description                                                     |
| ------ | --------------------------------------------------------------- |
| `Bool` | `true` if the first value is equal to zero or `false` otherwise |

Examples:

```grain
Uint32.eqz(0ul) == true
```

```grain
Uint32.eqz(1ul) == false
```

### Uint32.**(<)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(<): (x: Uint32, y: Uint32) => Bool
```

Checks if the first value is less than the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint32` | The first value  |
| `y`   | `Uint32` | The second value |

Returns:

| type   | description                                                                  |
| ------ | ---------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is less than the second value or `false` otherwise |

Examples:

```grain
use Uint32.{ (<) }
assert 1ul < 2ul
```

### Uint32.**(>)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(>): (x: Uint32, y: Uint32) => Bool
```

Checks if the first value is greater than the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint32` | The first value  |
| `y`   | `Uint32` | The second value |

Returns:

| type   | description                                                                     |
| ------ | ------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is greater than the second value or `false` otherwise |

Examples:

```grain
use Uint32.{ (>) }
assert 2ul > 1ul
```

### Uint32.**(<=)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(<=): (x: Uint32, y: Uint32) => Bool
```

Checks if the first value is less than or equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint32` | The first value  |
| `y`   | `Uint32` | The second value |

Returns:

| type   | description                                                                              |
| ------ | ---------------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is less than or equal to the second value or `false` otherwise |

Examples:

```grain
use Uint32.{ (<=) }
assert 1ul <= 2ul
```

```grain
use Uint32.{ (<=) }
assert 1ul <= 1ul
```

### Uint32.**(>=)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(>=): (x: Uint32, y: Uint32) => Bool
```

Checks if the first value is greater than or equal to the second value.

Parameters:

| param | type     | description      |
| ----- | -------- | ---------------- |
| `x`   | `Uint32` | The first value  |
| `y`   | `Uint32` | The second value |

Returns:

| type   | description                                                                                 |
| ------ | ------------------------------------------------------------------------------------------- |
| `Bool` | `true` if the first value is greater than or equal to the second value or `false` otherwise |

Examples:

```grain
use Uint32.{ (>=) }
assert 2ul >= 1ul
```

```grain
use Uint32.{ (>=) }
assert 1ul >= 1ul
```

### Uint32.**lnot**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
lnot: (value: Uint32) => Uint32
```

Computes the bitwise NOT of the given value.

Parameters:

| param   | type     | description     |
| ------- | -------- | --------------- |
| `value` | `Uint32` | The given value |

Returns:

| type     | description                                     |
| -------- | ----------------------------------------------- |
| `Uint32` | Containing the inverted bits of the given value |

Examples:

```grain
Uint32.lnot(5ul) == 4294967290ul
```

### Uint32.**(&)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(&): (x: Uint32, y: Uint32) => Uint32
```

Computes the bitwise AND (`&`) on the given operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                                                                                     |
| -------- | ----------------------------------------------------------------------------------------------- |
| `Uint32` | Containing a `1` in each bit position for which the corresponding bits of both operands are `1` |

Examples:

```grain
use Uint32.{ (&) }
assert (3ul & 4ul) == 0ul
```

### Uint32.**(|)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(|): (x: Uint32, y: Uint32) => Uint32
```

Computes the bitwise OR (`|`) on the given operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                                                                                               |
| -------- | --------------------------------------------------------------------------------------------------------- |
| `Uint32` | Containing a `1` in each bit position for which the corresponding bits of either or both operands are `1` |

Examples:

```grain
use Uint32.{ (|) }
assert (3ul | 4ul) == 7ul
```

### Uint32.**(^)**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
(^): (x: Uint32, y: Uint32) => Uint32
```

Computes the bitwise XOR (`^`) on the given operands.

Parameters:

| param | type     | description        |
| ----- | -------- | ------------------ |
| `x`   | `Uint32` | The first operand  |
| `y`   | `Uint32` | The second operand |

Returns:

| type     | description                                                                                                    |
| -------- | -------------------------------------------------------------------------------------------------------------- |
| `Uint32` | Containing a `1` in each bit position for which the corresponding bits of either but not both operands are `1` |

Examples:

```grain
use Uint32.{ (^) }
assert (3ul ^ 5ul) == 6ul
```

### Uint32.**clz**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
clz: (value: Uint32) => Uint32
```

Counts the number of leading zero bits in the value.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint32` | The value to inspect |

Returns:

| type     | description                 |
| -------- | --------------------------- |
| `Uint32` | The amount of leading zeros |

Examples:

```grain
Uint32.clz(1ul) == 31ul
```

```grain
Uint32.clz(4ul) == 29ul
```

### Uint32.**ctz**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
ctz: (value: Uint32) => Uint32
```

Counts the number of trailing zero bits in the value.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint32` | The value to inspect |

Returns:

| type     | description                  |
| -------- | ---------------------------- |
| `Uint32` | The amount of trailing zeros |

Examples:

```grain
Uint32.ctz(1ul) == 0ul
```

```grain
Uint32.ctz(4ul) == 2ul
```

### Uint32.**popcnt**

<details disabled>
<summary tabindex="-1">Added in <code>0.6.0</code></summary>
No other changes yet.
</details>

```grain
popcnt: (value: Uint32) => Uint32
```

Counts the number of bits set to `1` in the value, also known as a population count.

Parameters:

| param   | type     | description          |
| ------- | -------- | -------------------- |
| `value` | `Uint32` | The value to inspect |

Returns:

| type     | description                         |
| -------- | ----------------------------------- |
| `Uint32` | The amount of 1-bits in its operand |

Examples:

```grain
Uint32.popcnt(1ul) == 1ul
```

```grain
Uint32.popcnt(3ul) == 2ul
```

