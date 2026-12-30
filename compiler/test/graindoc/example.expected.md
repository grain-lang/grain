---
title: ExampleDoc
---

## Values

Functions and constants included in the ExampleDoc module.

### ExampleDoc.**singleLineExample**

```grain
singleLineExample: (index: a, array: b) => Number
```

SingleLineExample

Examples:

```grain
singleLineExample(1, [1, 2, 3])
```

```grain
ExampleDoc.singleLineExample(1, [1, 2, 3])
```

```grain
<module>.singleLineExample(1, [1, 2, 3]) // escaped module placeholder
```

### ExampleDoc.**multiLineExample**

```grain
multiLineExample: (index: a, array: b) => Number
```

MultiLineExample

Examples:

```grain
let x = multiLineExample(1, [1, 2, 3])
print(x) // 1
```

### ExampleDoc.**multipleSingleLineExamples**

```grain
multipleSingleLineExamples: (index: a, array: b) => Number
```

SingleLineExample

Examples:

```grain
singleLineExample(1, [1, 2, 3]) == 1
```

```grain
assert singleLineExample(1, [1, 2, 3]) == 1
```

```grain
print(singleLineExample(1, [1, 2, 3]))
```

### ExampleDoc.**multipleMultiLineExample**

```grain
multipleMultiLineExample: (index: a, array: b) => Number
```

MultiLineExample

Examples:

```grain
let x = multiLineExample(1, [1, 2, 3])
print(x) // 1
```

```grain
let x = multiLineExample(1, [1, 2, 3])
assert x == 1
```

```grain
let x = multiLineExample(1, [1, 2, 3])
x == 1
```

### ExampleDoc.**mixedLineExample**

```grain
mixedLineExample: (index: a, array: b) => Number
```

MultiLineExample

Examples:

```grain
let x = multiLineExample(1, [1, 2, 3])
print(x) // 1
```

```grain
let x = multiLineExample(1, [1, 2, 3])
assert x == 1
```

```grain
let x = multiLineExample(1, [1, 2, 3])
x == 1
```

```grain
singleLineExample(1, [1, 2, 3]) == 1
```

```grain
assert singleLineExample(1, [1, 2, 3]) == 1
```

```grain
print(singleLineExample(1, [1, 2, 3]))
```

## ExampleDoc.SubmoduleTesting

Submodule Testing, in description <module> placeholder (doesn't apply).

```grain
ExampleDoc.SubmoduleTesting.test
```

```grain
<module>.test // escaped module placeholder
```

### Types

Type declarations included in the ExampleDoc.SubmoduleTesting module.

#### ExampleDoc.SubmoduleTesting.**Test**

```grain
record Test {
  test: Int32,
}
```

In description <module> placeholder (doesn't apply).

Examples:

```grain
ExampleDoc.SubmoduleTesting.Test
```

```grain
<module>.Test // escaped module placeholder
```

### Values

Functions and constants included in the ExampleDoc.SubmoduleTesting module.

#### ExampleDoc.SubmoduleTesting.**test**

```grain
test: Number
```

In description <module> placeholder (doesn't apply).

Examples:

```grain
ExampleDoc.SubmoduleTesting.test
```

```grain
<module>.test // escaped module placeholder
```

