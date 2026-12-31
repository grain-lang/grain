---
title: Map
---

A Map holds key-value pairs. Any value may be used as a key or value. Operations on a Map mutate the internal state, so it never needs to be re-assigned.

An immutable map implementation is available in the `Immutable` submodule.

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
from "@std/map" include Map
```

```grain
let map = Map.make()
Map.set('a', 1, map)
Map.set('b', 2, map)
assert Map.get('a', map) == Some(1)
assert Map.get('b', map) == Some(2)
assert Map.get('c', map) == None
```

## Types

Type declarations included in the Map module.

### Map.**Map**

```grain
type Map<k, v>
```

### Map.**InternalMapStats**

```grain
record InternalMapStats {
  currentSize: Number,
  bucketCount: Number,
}
```

Represents the internal state of a map.

## Values

Functions and constants included in the Map module.

### Map.**make**

<details>
<summary>Added in <code>0.2.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.6.0</code></td><td>Merged with `makeSized`; modified signature to accept size</td></tr>
</tbody>
</table>
</details>

```grain
make: (?size: Number) => Map<a, b>
```

Creates a new empty map with an initial storage of the given size. As
values are added or removed, the internal storage may grow or shrink.
Generally, you won't need to care about the storage size of your map and
can use the default size.

Parameters:

| param   | type     | description                         |
| ------- | -------- | ----------------------------------- |
| `?size` | `Number` | The initial storage size of the map |

Returns:

| type        | description                                      |
| ----------- | ------------------------------------------------ |
| `Map<a, b>` | An empty map with the given initial storage size |

Throws:

`Failure(String)`

* If WASI random_get fails

Examples:

```grain
let map = Map.make()
```

```grain
let map = Map.make(size=32)
```

### Map.**set**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
set: (key: a, value: b, map: Map<a, b>) => Void
```

Adds a new key-value pair to the map. If the key already exists in the map, the value is replaced.

Parameters:

| param   | type        | description               |
| ------- | ----------- | ------------------------- |
| `key`   | `a`         | The unique key in the map |
| `value` | `b`         | The value to store        |
| `map`   | `Map<a, b>` | The map to modify         |

Examples:

```grain
Map.set("foo", "bar", map)
```

```grain
Map.set("2", 2, map)
```

```grain
Map.set(2, "two", map)
```

### Map.**get**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
get: (key: a, map: Map<a, b>) => Option<b>
```

Retrieves the value for the given key.

Parameters:

| param | type        | description       |
| ----- | ----------- | ----------------- |
| `key` | `a`         | The key to access |
| `map` | `Map<a, b>` | The map to access |

Returns:

| type        | description                                                    |
| ----------- | -------------------------------------------------------------- |
| `Option<b>` | `Some(value)` if the key exists in the map or `None` otherwise |

Examples:

```grain
let map = Map.make()
Map.set("foo", "bar", map)
assert Map.get("foo", map) == Some("bar")
assert Map.get("bar", map) == None
```

### Map.**contains**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
contains: (key: a, map: Map<a, b>) => Bool
```

Determines if the map contains the given key. In such a case, it will always contain a value for the given key.

Parameters:

| param | type        | description           |
| ----- | ----------- | --------------------- |
| `key` | `a`         | The key to search for |
| `map` | `Map<a, b>` | The map to search     |

Returns:

| type   | description                                                   |
| ------ | ------------------------------------------------------------- |
| `Bool` | `true` if the map contains the given key or `false` otherwise |

Examples:

```grain
let map = Map.make()
Map.set("foo", "bar", map)
assert Map.contains("foo", map) == true
assert Map.contains("bar", map) == false
```

### Map.**remove**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
remove: (key: a, map: Map<a, b>) => Void
```

Removes the given key from the map, which also removes the value. If the key doesn't exist, nothing happens.

Parameters:

| param | type        | description       |
| ----- | ----------- | ----------------- |
| `key` | `a`         | The key to remove |
| `map` | `Map<a, b>` | The map to update |

Examples:

```grain
let map = Map.make()
Map.set("foo", "bar", map)
assert Map.contains("foo", map) == true
Map.remove("foo", map)
assert Map.contains("foo", map) == false
```

### Map.**update**

<details disabled>
<summary tabindex="-1">Added in <code>0.3.0</code></summary>
No other changes yet.
</details>

```grain
update: (key: a, fn: (Option<b> => Option<b>), map: Map<a, b>) => Void
```

Updates a value in the map by calling an updater function that receives the previously stored value as an `Option` and returns the new value to be stored as an `Option`. If the key didn't exist previously, it will be set to the value returned from the updater function. If `None` is returned from the updater function, the key-value pair is removed.

Parameters:

| param | type                     | description               |
| ----- | ------------------------ | ------------------------- |
| `key` | `a`                      | The unique key in the map |
| `fn`  | `Option<b> => Option<b>` | The updater function      |
| `map` | `Map<a, b>`              | The map to modify         |

Examples:

```grain
let map = Map.make()
Map.set("foo", "bar", map)
Map.update("foo", _prev => Some("baz"), map)
assert Map.get("foo", map) == Some("baz")
Map.update("foo", _prev => None, map)
assert Map.get("foo", map) == None
Map.update("bar", _prev => Some("baz"), map)
assert Map.get("bar", map) == Some("baz")
```

### Map.**size**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
size: (map: Map<a, b>) => Number
```

Provides the count of key-value pairs stored within the map.

Parameters:

| param | type        | description        |
| ----- | ----------- | ------------------ |
| `map` | `Map<a, b>` | The map to inspect |

Returns:

| type     | description                             |
| -------- | --------------------------------------- |
| `Number` | The count of key-value pairs in the map |

Examples:

```grain
let map = Map.make()
Map.set("foo", "bar", map)
assert Map.size(map) == 1
Map.set("bar", "baz", map)
assert Map.size(map) == 2
```

### Map.**isEmpty**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
isEmpty: (map: Map<a, b>) => Bool
```

Determines if the map contains no key-value pairs.

Parameters:

| param | type        | description        |
| ----- | ----------- | ------------------ |
| `map` | `Map<a, b>` | The map to inspect |

Returns:

| type   | description                                           |
| ------ | ----------------------------------------------------- |
| `Bool` | `true` if the given map is empty or `false` otherwise |

Examples:

```grain
let map = Map.make()
assert Map.isEmpty(map) == true
Map.set("foo", "bar", map)
assert Map.isEmpty(map) == false
```

### Map.**clear**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
clear: (map: Map<a, b>) => Void
```

Resets the map by removing all key-value pairs.

Parameters:

| param | type        | description      |
| ----- | ----------- | ---------------- |
| `map` | `Map<a, b>` | The map to reset |

Examples:

```grain
let map = Map.make()
Map.set("foo", "bar", map)
assert Map.isEmpty(map) == false
Map.clear(map)
assert Map.isEmpty(map) == true
```

### Map.**forEach**

<details>
<summary>Added in <code>0.2.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.0</code></td><td>Ensured the iterator function return type is always `Void`</td></tr>
</tbody>
</table>
</details>

```grain
forEach: (fn: ((a, b) => Void), map: Map<a, b>) => Void
```

Iterates the map, calling an iterator function with each key and value.

Parameters:

| param | type             | description                                           |
| ----- | ---------------- | ----------------------------------------------------- |
| `fn`  | `(a, b) => Void` | The iterator function to call with each key and value |
| `map` | `Map<a, b>`      | The map to iterate                                    |

Examples:

```grain
let map = Map.make()
Map.set("foo", 1, map)
Map.set("bar", 2, map)
Map.set("baz", 3, map)
Map.forEach(
  (key, value) => {
    print(key ++ ": " ++ toString(value))
  },
  map
) // prints "foo: 1", "bar: 2", "baz: 3"
```

### Map.**reduce**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
reduce: (fn: ((a, b, c) => a), init: a, map: Map<b, c>) => a
```

Combines all key-value pairs of a map using a reducer function.

Parameters:

| param  | type             | description                                                                                                     |
| ------ | ---------------- | --------------------------------------------------------------------------------------------------------------- |
| `fn`   | `(a, b, c) => a` | The reducer function to call on each key and value, where the value returned will be the next accumulator value |
| `init` | `a`              | The initial value to use for the accumulator on the first iteration                                             |
| `map`  | `Map<b, c>`      | The map to iterate                                                                                              |

Returns:

| type | description                              |
| ---- | ---------------------------------------- |
| `a`  | The final accumulator returned from `fn` |

Examples:

```grain
from "@std/string" include String
let map = Map.fromList([("foo", "1"), ("bar", "2")])
let result = Map.reduce((acc, key, value) => acc ++ key ++ value, "", map)
assert String.contains("foo1", result)
assert String.contains("bar2", result)
assert result == "foo1bar2"
```

### Map.**keys**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
keys: (map: Map<a, b>) => List<a>
```

Enumerates all keys in the given map.

Parameters:

| param | type        | description          |
| ----- | ----------- | -------------------- |
| `map` | `Map<a, b>` | The map to enumerate |

Returns:

| type      | description                                   |
| --------- | --------------------------------------------- |
| `List<a>` | A list containing all keys from the given map |

Examples:

```grain
from "@std/list" include List
let map = Map.fromList([("foo", 1), ("bar", 2)])
assert List.length(Map.keys(map)) == 2
assert List.contains("foo", Map.keys(map))
assert List.contains("bar", Map.keys(map))
```

### Map.**values**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
values: (map: Map<a, b>) => List<b>
```

Enumerates all values in the given map.

Parameters:

| param | type        | description          |
| ----- | ----------- | -------------------- |
| `map` | `Map<a, b>` | The map to enumerate |

Returns:

| type      | description                                     |
| --------- | ----------------------------------------------- |
| `List<b>` | A list containing all values from the given map |

Examples:

```grain
from "@std/list" include List
let map = Map.fromList([("foo", 1), ("bar", 2)])
assert List.length(Map.values(map)) == 2
assert List.contains(1, Map.values(map))
assert List.contains(2, Map.values(map))
```

### Map.**toList**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
toList: (map: Map<a, b>) => List<(a, b)>
```

Enumerates all key-value pairs in the given map.

Parameters:

| param | type        | description          |
| ----- | ----------- | -------------------- |
| `map` | `Map<a, b>` | The map to enumerate |

Returns:

| type           | description                                              |
| -------------- | -------------------------------------------------------- |
| `List<(a, b)>` | A list containing all key-value pairs from the given map |

Examples:

```grain
from "@std/list" include List
let map = Map.fromList([("foo", 1), ("bar", 2)])
assert List.length(Map.toList(map)) == 2
assert List.contains(("foo", 1), Map.toList(map))
assert List.contains(("bar", 2), Map.toList(map))
```

### Map.**fromList**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
fromList: (list: List<(a, b)>) => Map<a, b>
```

Creates a map from a list.

Parameters:

| param  | type           | description         |
| ------ | -------------- | ------------------- |
| `list` | `List<(a, b)>` | The list to convert |

Returns:

| type        | description                                        |
| ----------- | -------------------------------------------------- |
| `Map<a, b>` | A map containing all key-value pairs from the list |

Examples:

```grain
let map = Map.fromList([("foo", 1), ("bar", 2)])
assert Map.get("foo", map) == Some(1)
assert Map.get("bar", map) == Some(2)
```

### Map.**toArray**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
toArray: (map: Map<a, b>) => Array<(a, b)>
```

Converts a map into an array of its key-value pairs.

Parameters:

| param | type        | description        |
| ----- | ----------- | ------------------ |
| `map` | `Map<a, b>` | The map to convert |

Returns:

| type            | description                                                |
| --------------- | ---------------------------------------------------------- |
| `Array<(a, b)>` | An array containing all key-value pairs from the given map |

Examples:

```grain
from "@std/array" include Array
let map = Map.fromList([("foo", 1), ("bar", 2)])
assert Array.length(Map.toArray(map)) == 2
```

### Map.**fromArray**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
fromArray: (array: Array<(a, b)>) => Map<a, b>
```

Creates a map from an array.

Parameters:

| param   | type            | description          |
| ------- | --------------- | -------------------- |
| `array` | `Array<(a, b)>` | The array to convert |

Returns:

| type        | description                                         |
| ----------- | --------------------------------------------------- |
| `Map<a, b>` | A map containing all key-value pairs from the array |

Examples:

```grain
let map = Map.fromArray([> ("foo", 1), ("bar", 2)])
assert Map.get("foo", map) == Some(1)
assert Map.get("bar", map) == Some(2)
```

### Map.**filter**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
filter: (fn: ((a, b) => Bool), map: Map<a, b>) => Void
```

Removes key-value pairs from a map where a predicate function returns `false`.

Parameters:

| param | type             | description                                                                                                                                             |
| ----- | ---------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `fn`  | `(a, b) => Bool` | The predicate function to indicate which key-value pairs to remove from the map, where returning `false` indicates the key-value pair should be removed |
| `map` | `Map<a, b>`      | The map to iterate                                                                                                                                      |

Examples:

```grain
let map = Map.fromList([("a", 1), ("b", 2), ("c", 3)])
Map.filter((_key, value) => value > 1, map)
assert Map.contains("a", map) == false
assert Map.size(map) == 2
```

### Map.**reject**

<details disabled>
<summary tabindex="-1">Added in <code>0.2.0</code></summary>
No other changes yet.
</details>

```grain
reject: (fn: ((a, b) => Bool), map: Map<a, b>) => Void
```

Removes key-value pairs from a map where a predicate function returns `true`.

Parameters:

| param | type             | description                                                                                                                                            |
| ----- | ---------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `fn`  | `(a, b) => Bool` | The predicate function to indicate which key-value pairs to remove from the map, where returning `true` indicates the key-value pair should be removed |
| `map` | `Map<a, b>`      | The map to iterate                                                                                                                                     |

Examples:

```grain
let map = Map.fromList([("a", 1), ("b", 2), ("c", 3)])
Map.reject((_key, value) => value > 1, map)
assert Map.contains("a", map) == true
assert Map.size(map) == 1
```

### Map.**getInternalStats**

<details>
<summary>Added in <code>0.2.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.6.0</code></td><td>Return `InternalMapStats` record instead of a tuple</td></tr>
</tbody>
</table>
</details>

```grain
getInternalStats: (map: Map<a, b>) => InternalMapStats
```

Provides data representing the internal state state of the map.

Parameters:

| param | type        | description        |
| ----- | ----------- | ------------------ |
| `map` | `Map<a, b>` | The map to inspect |

Returns:

| type               | description                   |
| ------------------ | ----------------------------- |
| `InternalMapStats` | The internal state of the map |

## Map.Immutable

An immutable map implementation.

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
let map = Map.Immutable.set("baz", 3, map)
assert Map.Immutable.get("baz", map) == Some(3)
```

### Types

Type declarations included in the Map.Immutable module.

#### Map.Immutable.**Map**

```grain
type Map<k, v>
```

### Values

Functions and constants included in the Map.Immutable module.

#### Map.Immutable.**empty**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
empty: Map<a, b>
```

An empty map

Examples:

```grain
assert Map.Immutable.isEmpty(Map.Immutable.empty) == true
```

#### Map.Immutable.**size**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
size: (map: Map<a, b>) => Number
```

Provides the count of key-value pairs stored within the map.

Parameters:

| param | type        | description        |
| ----- | ----------- | ------------------ |
| `map` | `Map<a, b>` | The map to inspect |

Returns:

| type     | description                             |
| -------- | --------------------------------------- |
| `Number` | The count of key-value pairs in the map |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
assert Map.Immutable.size(map) == 2
```

#### Map.Immutable.**isEmpty**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
isEmpty: (map: Map<a, b>) => Bool
```

Determines if the map contains no key-value pairs.

Parameters:

| param | type        | description        |
| ----- | ----------- | ------------------ |
| `map` | `Map<a, b>` | The map to inspect |

Returns:

| type   | description                                           |
| ------ | ----------------------------------------------------- |
| `Bool` | `true` if the given map is empty or `false` otherwise |

Examples:

```grain
assert Map.Immutable.isEmpty(Map.Immutable.empty) == true
let map = Map.Immutable.set("foo", 1, Map.Immutable.empty)
assert Map.Immutable.isEmpty(map) == false
```

#### Map.Immutable.**set**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
set: (key: a, value: b, map: Map<a, b>) => Map<a, b>
```

Produces a new map containing a new key-value pair. If the key already exists in the map, the value is replaced.

Parameters:

| param   | type        | description               |
| ------- | ----------- | ------------------------- |
| `key`   | `a`         | The unique key in the map |
| `value` | `b`         | The value to store        |
| `map`   | `Map<a, b>` | The base map              |

Returns:

| type        | description                                 |
| ----------- | ------------------------------------------- |
| `Map<a, b>` | A new map containing the new key-value pair |

Examples:

```grain
let map = Map.Immutable.set("foo", "bar", Map.Immutable.empty)
assert Map.Immutable.get("foo", map) == Some("bar")
```

#### Map.Immutable.**get**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
get: (key: a, map: Map<a, b>) => Option<b>
```

Retrieves the value for the given key.

Parameters:

| param | type        | description       |
| ----- | ----------- | ----------------- |
| `key` | `a`         | The key to access |
| `map` | `Map<a, b>` | The map to access |

Returns:

| type        | description                                                    |
| ----------- | -------------------------------------------------------------- |
| `Option<b>` | `Some(value)` if the key exists in the map or `None` otherwise |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", "bar")])
assert Map.Immutable.get("foo", map) == Some("bar")
assert Map.Immutable.get("bar", map) == None
```

#### Map.Immutable.**contains**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
contains: (key: a, map: Map<a, b>) => Bool
```

Determines if the map contains the given key. In such a case, it will always contain a value for the given key.

Parameters:

| param | type        | description           |
| ----- | ----------- | --------------------- |
| `key` | `a`         | The key to search for |
| `map` | `Map<a, b>` | The map to search     |

Returns:

| type   | description                                                   |
| ------ | ------------------------------------------------------------- |
| `Bool` | `true` if the map contains the given key or `false` otherwise |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", "bar")])
assert Map.Immutable.contains("foo", map) == true
assert Map.Immutable.contains("bar", map) == false
```

#### Map.Immutable.**remove**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
remove: (key: a, map: Map<a, b>) => Map<a, b>
```

Produces a new map without the key-value pair corresponding to the given
key. If the key doesn't exist in the map, the map will be returned unmodified.

Parameters:

| param | type        | description             |
| ----- | ----------- | ----------------------- |
| `key` | `a`         | The key to exclude      |
| `map` | `Map<a, b>` | The map to exclude from |

Returns:

| type        | description                     |
| ----------- | ------------------------------- |
| `Map<a, b>` | A new map without the given key |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", "bar")])
let next = Map.Immutable.remove("foo", map)
assert Map.Immutable.contains("foo", map) == true
assert Map.Immutable.contains("foo", next) == false
```

#### Map.Immutable.**update**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
update: (key: a, fn: (Option<b> => Option<b>), map: Map<a, b>) => Map<a, b>
```

Produces a new map by calling an updater function that receives the
previously stored value as an `Option` and returns the new value to be
stored as an `Option`. If the key didn't exist previously, the value
will be `None`. If `None` is returned from the updater function, the
key-value pair is excluded.

Parameters:

| param | type                     | description               |
| ----- | ------------------------ | ------------------------- |
| `key` | `a`                      | The unique key in the map |
| `fn`  | `Option<b> => Option<b>` | The updater function      |
| `map` | `Map<a, b>`              | The base map              |

Returns:

| type        | description                                                                           |
| ----------- | ------------------------------------------------------------------------------------- |
| `Map<a, b>` | A new map with the value at the given key modified according to the function's output |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", "bar")])
let updated = Map.Immutable.update("foo", _prev => Some("baz"), map)
assert Map.Immutable.get("foo", updated) == Some("baz")
let removed = Map.Immutable.update("foo", _prev => None, map)
assert Map.Immutable.get("foo", removed) == None
```

#### Map.Immutable.**forEach**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
forEach: (fn: ((a, b) => Void), map: Map<a, b>) => Void
```

Iterates the map, calling an iterator function with each key and value.

Parameters:

| param | type             | description                                           |
| ----- | ---------------- | ----------------------------------------------------- |
| `fn`  | `(a, b) => Void` | The iterator function to call with each key and value |
| `map` | `Map<a, b>`      | The map to iterate                                    |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
Map.Immutable.forEach(
  (key, value) => {
    print(key ++ ": " ++ toString(value))
  },
  map
) // prints "foo: 1", "bar: 2"
```

#### Map.Immutable.**reduce**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
reduce: (fn: ((a, b, c) => a), init: a, map: Map<b, c>) => a
```

Combines all key-value pairs of a map using a reducer function.

Parameters:

| param  | type             | description                                                                                                     |
| ------ | ---------------- | --------------------------------------------------------------------------------------------------------------- |
| `fn`   | `(a, b, c) => a` | The reducer function to call on each key and value, where the value returned will be the next accumulator value |
| `init` | `a`              | The initial value to use for the accumulator on the first iteration                                             |
| `map`  | `Map<b, c>`      | The map to iterate                                                                                              |

Returns:

| type | description                              |
| ---- | ---------------------------------------- |
| `a`  | The final accumulator returned from `fn` |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", "1"), ("bar", "2")])
let result = Map.Immutable.reduce((acc, key, value) => acc ++ key ++ value, "", map)
assert String.contains("foo1", result)
assert String.contains("bar2", result)
assert result == "foo1bar2"
```

#### Map.Immutable.**keys**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
keys: (map: Map<a, b>) => List<a>
```

Enumerates all keys in the given map.

Parameters:

| param | type        | description          |
| ----- | ----------- | -------------------- |
| `map` | `Map<a, b>` | The map to enumerate |

Returns:

| type      | description                                   |
| --------- | --------------------------------------------- |
| `List<a>` | A list containing all keys from the given map |

Examples:

```grain
from "@std/list" include List
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
assert List.length(Map.Immutable.keys(map)) == 2
assert List.contains("foo", Map.Immutable.keys(map))
```

#### Map.Immutable.**values**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
values: (map: Map<a, b>) => List<b>
```

Enumerates all values in the given map.

Parameters:

| param | type        | description          |
| ----- | ----------- | -------------------- |
| `map` | `Map<a, b>` | The map to enumerate |

Returns:

| type      | description                                     |
| --------- | ----------------------------------------------- |
| `List<b>` | A list containing all values from the given map |

Examples:

```grain
from "@std/list" include List
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
assert List.length(Map.Immutable.values(map)) == 2
assert List.contains(1, Map.Immutable.values(map))
```

#### Map.Immutable.**filter**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
filter: (fn: ((a, b) => Bool), map: Map<a, b>) => Map<a, b>
```

Produces a new map excluding the key-value pairs where a predicate function returns `false`.

Parameters:

| param | type             | description                                                                                                                                               |
| ----- | ---------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `fn`  | `(a, b) => Bool` | The predicate function to indicate which key-value pairs to exclude from the map, where returning `false` indicates the key-value pair should be excluded |
| `map` | `Map<a, b>`      | The map to iterate                                                                                                                                        |

Returns:

| type        | description                                                          |
| ----------- | -------------------------------------------------------------------- |
| `Map<a, b>` | A new map excluding the key-value pairs not fulfilling the predicate |

Examples:

```grain
let map = Map.Immutable.fromList([("a", 1), ("b", 2), ("c", 3)])
let filtered = Map.Immutable.filter((_key, value) => value > 1, map)
assert Map.Immutable.contains("a", filtered) == false
assert Map.Immutable.size(filtered) == 2
```

#### Map.Immutable.**reject**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
reject: (fn: ((a, b) => Bool), map: Map<a, b>) => Map<a, b>
```

Produces a new map excluding the key-value pairs where a predicate function returns `true`.

Parameters:

| param | type             | description                                                                                                                                              |
| ----- | ---------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `fn`  | `(a, b) => Bool` | The predicate function to indicate which key-value pairs to exclude from the map, where returning `true` indicates the key-value pair should be excluded |
| `map` | `Map<a, b>`      | The map to iterate                                                                                                                                       |

Returns:

| type        | description                                                      |
| ----------- | ---------------------------------------------------------------- |
| `Map<a, b>` | A new map excluding the key-value pairs fulfilling the predicate |

Examples:

```grain
let map = Map.Immutable.fromList([("a", 1), ("b", 2), ("c", 3)])
let rejected = Map.Immutable.reject((_key, value) => value > 1, map)
assert Map.Immutable.contains("a", rejected) == true
assert Map.Immutable.size(rejected) == 1
```

#### Map.Immutable.**fromList**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
fromList: (list: List<(a, b)>) => Map<a, b>
```

Creates a map from a list.

Parameters:

| param  | type           | description         |
| ------ | -------------- | ------------------- |
| `list` | `List<(a, b)>` | The list to convert |

Returns:

| type        | description                                        |
| ----------- | -------------------------------------------------- |
| `Map<a, b>` | A map containing all key-value pairs from the list |

Examples:

```grain
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
assert Map.Immutable.get("foo", map) == Some(1)
```

#### Map.Immutable.**toList**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
toList: (map: Map<a, b>) => List<(a, b)>
```

Enumerates all key-value pairs in the given map.

Parameters:

| param | type        | description          |
| ----- | ----------- | -------------------- |
| `map` | `Map<a, b>` | The map to enumerate |

Returns:

| type           | description                                              |
| -------------- | -------------------------------------------------------- |
| `List<(a, b)>` | A list containing all key-value pairs from the given map |

Examples:

```grain
from "@std/list" include List
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
assert List.length(Map.Immutable.toList(map)) == 2
assert List.contains(("foo", 1), Map.Immutable.toList(map))
```

#### Map.Immutable.**fromArray**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
fromArray: (array: Array<(a, b)>) => Map<a, b>
```

Creates a map from an array.

Parameters:

| param   | type            | description          |
| ------- | --------------- | -------------------- |
| `array` | `Array<(a, b)>` | The array to convert |

Returns:

| type        | description                                         |
| ----------- | --------------------------------------------------- |
| `Map<a, b>` | A map containing all key-value pairs from the array |

Examples:

```grain
let map = Map.Immutable.fromArray([> ("foo", 1), ("bar", 2)])
assert Map.Immutable.get("bar", map) == Some(2)
```

#### Map.Immutable.**toArray**

<details>
<summary>Added in <code>0.6.0</code></summary>
<table>
<thead>
<tr><th>version</th><th>changes</th></tr>
</thead>
<tbody>
<tr><td><code>0.5.4</code></td><td>Originally in `"immutablemap"` module</td></tr>
</tbody>
</table>
</details>

```grain
toArray: (map: Map<a, b>) => Array<(a, b)>
```

Converts a map into an array of its key-value pairs.

Parameters:

| param | type        | description        |
| ----- | ----------- | ------------------ |
| `map` | `Map<a, b>` | The map to convert |

Returns:

| type            | description                                                |
| --------------- | ---------------------------------------------------------- |
| `Array<(a, b)>` | An array containing all key-value pairs from the given map |

Examples:

```grain
from "@std/array" include Array
let map = Map.Immutable.fromList([("foo", 1), ("bar", 2)])
assert Array.length(Map.Immutable.toArray(map)) == 2
```

