---
title: ReProvides
---

## ReProvides.Test

### Types

Type declarations included in the ReProvides.Test module.

#### ReProvides.Test.**TopLevelAlias**

```grain
type TopLevelAlias = Number
```

A documented top-level alias type.

#### ReProvides.Test.**TopLevelEntry**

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

#### ReProvides.Test.**TopLevelChoice**

```grain
enum TopLevelChoice {
  First,
  Second,
}
```

A documented top-level enum type.

### Values

Functions and constants included in the ReProvides.Test module.

#### ReProvides.Test.**topLevelAnswer**

```grain
topLevelAnswer: Number
```

A documented top-level value.

### ReProvides.Test.Documented

Documentation for the provided module.

```grain
ReProvides.Test.Documented.answer
```

```grain
<module>.answer
```

#### Types

Type declarations included in the ReProvides.Test.Documented module.

##### ReProvides.Test.Documented.**Alias**

```grain
type Alias = Number
```

A documented alias type.

##### ReProvides.Test.Documented.**Entry**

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

##### ReProvides.Test.Documented.**Choice**

```grain
enum Choice {
  First,
  Second,
}
```

A documented enum type.

#### Values

Functions and constants included in the ReProvides.Test.Documented module.

##### ReProvides.Test.Documented.**answer**

```grain
answer: Number
```

A documented value.

#### ReProvides.Test.Documented.Nested

A documented nested module.

```grain
ReProvides.Test.Documented.Nested.Nested.answer
```

```grain
<module>.Nested.answer
```

##### Values

Functions and constants included in the ReProvides.Test.Documented.Nested module.

###### ReProvides.Test.Documented.Nested.**answer**

```grain
answer: Number
```

A value documented through the nested module.

