---
title: Test
---

## Types

Type declarations included in the Test module.

### Test.**TopLevelAlias**

```grain
type TopLevelAlias = Number
```

A documented top-level alias type.

### Test.**TopLevelEntry**

```grain
record TopLevelEntry {
  value: Number,
}
```

A documented top-level record type.

Fields:

| name    | type     | description                              |
| ------- | -------- | ---------------------------------------- |
| `value` | `Number` | The value stored in the top-level entry. |

### Test.**TopLevelChoice**

```grain
enum TopLevelChoice {
  First,
  Second,
}
```

A documented top-level enum type.

## Values

Functions and constants included in the Test module.

### Test.**topLevelAnswer**

```grain
topLevelAnswer: Number
```

A documented top-level value.

## Test.Documented

Documentation for the provided module.

```grain
Test.Documented.answer
```

```grain
<module>.answer
```

### Types

Type declarations included in the Test.Documented module.

#### Test.Documented.**Alias**

```grain
type Alias = Number
```

A documented alias type.

#### Test.Documented.**Entry**

```grain
record Entry {
  value: Number,
}
```

A documented record type.

Fields:

| name    | type     | description                    |
| ------- | -------- | ------------------------------ |
| `value` | `Number` | The value stored in the entry. |

#### Test.Documented.**Choice**

```grain
enum Choice {
  First,
  Second,
}
```

A documented enum type.

### Values

Functions and constants included in the Test.Documented module.

#### Test.Documented.**answer**

```grain
answer: Number
```

A documented value.

### Test.Documented.Nested

A documented nested module.

```grain
Test.Documented.Nested.Nested.answer
```

```grain
<module>.Nested.answer
```

#### Values

Functions and constants included in the Test.Documented.Nested module.

##### Test.Documented.Nested.**answer**

```grain
answer: Number
```

A value documented through the nested module.

