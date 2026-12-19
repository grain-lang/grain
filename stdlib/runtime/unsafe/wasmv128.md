---
title: WasmV128
---

Utilities for working with WebAssembly SIMD vectors in Grain.

This module provides unsafe functions and should be used with extreme caution;
incorrect usage will lead to runtime errors or undefined behavior.

```grain
from "@runtime/unsafe/wasmv128" include WasmV128
```

```grain
use WasmV128.{ module I32x4 }
let vector = I32x4.const(1n, 2n, 3n, 4n)
let sum = I32x4.add(vector, I32x4.splat(10n))
let lastLane = I32x4.extractLane(sum, 3n) // 14n
```

## Values

Functions and constants included in the WasmV128 module.

### WasmV128.**load**

```grain
load: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**store**

```grain
store: (ptr: WasmI32, value: WasmV128, offset: WasmI32) => Void
```

### WasmV128.**load8Splat**

```grain
load8Splat: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load16Splat**

```grain
load16Splat: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load32Splat**

```grain
load32Splat: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load64Splat**

```grain
load64Splat: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load8x8S**

```grain
load8x8S: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load8x8U**

```grain
load8x8U: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load16x4S**

```grain
load16x4S: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load16x4U**

```grain
load16x4U: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load32x2S**

```grain
load32x2S: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load32x2U**

```grain
load32x2U: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load32Zero**

```grain
load32Zero: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load64Zero**

```grain
load64Zero: (ptr: WasmI32, offset: WasmI32) => WasmV128
```

### WasmV128.**load8Lane**

```grain
load8Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => WasmV128
```

### WasmV128.**load16Lane**

```grain
load16Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => WasmV128
```

### WasmV128.**load32Lane**

```grain
load32Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => WasmV128
```

### WasmV128.**load64Lane**

```grain
load64Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => WasmV128
```

### WasmV128.**store8Lane**

```grain
store8Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => Void
```

### WasmV128.**store16Lane**

```grain
store16Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => Void
```

### WasmV128.**store32Lane**

```grain
store32Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => Void
```

### WasmV128.**store64Lane**

```grain
store64Lane:
  (ptr: WasmI32, offset: WasmI32, lane: WasmI32, vec: WasmV128) => Void
```

### WasmV128.**not**

```grain
not: (vec: WasmV128) => WasmV128
```

### WasmV128.**anyTrue**

```grain
anyTrue: (vec: WasmV128) => Bool
```

### WasmV128.**(&)**

```grain
(&): (left: WasmV128, right: WasmV128) => WasmV128
```

### WasmV128.**(|)**

```grain
(|): (left: WasmV128, right: WasmV128) => WasmV128
```

### WasmV128.**(^)**

```grain
(^): (left: WasmV128, right: WasmV128) => WasmV128
```

### WasmV128.**andNot**

```grain
andNot: (left: WasmV128, right: WasmV128) => WasmV128
```

### WasmV128.**bitselect**

```grain
bitselect: (left: WasmV128, right: WasmV128, mask: WasmV128) => WasmV128
```

### WasmV128.**(==)**

```grain
(==): (x: WasmV128, y: WasmV128) => Bool
```

Checks if two vectors have the same bits.

## WasmV128.I8x16

### Values

Functions and constants included in the WasmV128.I8x16 module.

#### WasmV128.I8x16.**const**

```grain
const:
  (lane0: WasmI32, lane1: WasmI32, lane2: WasmI32, lane3: WasmI32,
   lane4: WasmI32, lane5: WasmI32, lane6: WasmI32, lane7: WasmI32,
   lane8: WasmI32, lane9: WasmI32, lane10: WasmI32, lane11: WasmI32,
   lane12: WasmI32, lane13: WasmI32, lane14: WasmI32, lane15: WasmI32) =>
   WasmV128
```

#### WasmV128.I8x16.**shuffle**

```grain
shuffle:
  (vec1: WasmV128, vec2: WasmV128, laneIndex0: WasmI32, laneIndex1: WasmI32,
   laneIndex2: WasmI32, laneIndex3: WasmI32, laneIndex4: WasmI32,
   laneIndex5: WasmI32, laneIndex6: WasmI32, laneIndex7: WasmI32,
   laneIndex8: WasmI32, laneIndex9: WasmI32, laneIndex10: WasmI32,
   laneIndex11: WasmI32, laneIndex12: WasmI32, laneIndex13: WasmI32,
   laneIndex14: WasmI32, laneIndex15: WasmI32) => WasmV128
```

#### WasmV128.I8x16.**swizzle**

```grain
swizzle: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**splat**

```grain
splat: (vec: WasmI32) => WasmV128
```

#### WasmV128.I8x16.**extractLaneS**

```grain
extractLaneS: (vec: WasmV128, lane: WasmI32) => WasmI32
```

#### WasmV128.I8x16.**extractLaneU**

```grain
extractLaneU: (vec: WasmV128, lane: WasmI32) => WasmI32
```

#### WasmV128.I8x16.**replaceLane**

```grain
replaceLane: (vec: WasmV128, lane: WasmI32, value: WasmI32) => WasmV128
```

#### WasmV128.I8x16.**eq**

```grain
eq: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**ne**

```grain
ne: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**ltS**

```grain
ltS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**ltU**

```grain
ltU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**gtS**

```grain
gtS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**gtU**

```grain
gtU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**leS**

```grain
leS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**leU**

```grain
leU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**geS**

```grain
geS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**geU**

```grain
geU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**abs**

```grain
abs: (vec: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**neg**

```grain
neg: (vec: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**allTrue**

```grain
allTrue: (vec: WasmV128) => Bool
```

#### WasmV128.I8x16.**bitmask**

```grain
bitmask: (vec: WasmV128) => WasmI32
```

#### WasmV128.I8x16.**popcnt**

```grain
popcnt: (vec: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**shl**

```grain
shl: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I8x16.**shrS**

```grain
shrS: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I8x16.**shrU**

```grain
shrU: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I8x16.**add**

```grain
add: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**addSatS**

```grain
addSatS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**addSatU**

```grain
addSatU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**sub**

```grain
sub: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**subSatS**

```grain
subSatS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**subSatU**

```grain
subSatU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**minS**

```grain
minS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**minU**

```grain
minU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**maxS**

```grain
maxS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**maxU**

```grain
maxU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**avgrU**

```grain
avgrU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**narrowI16x8S**

```grain
narrowI16x8S: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I8x16.**narrowI16x8U**

```grain
narrowI16x8U: (left: WasmV128, right: WasmV128) => WasmV128
```

## WasmV128.I16x8

### Values

Functions and constants included in the WasmV128.I16x8 module.

#### WasmV128.I16x8.**const**

```grain
const:
  (lane0: WasmI32, lane1: WasmI32, lane2: WasmI32, lane3: WasmI32,
   lane4: WasmI32, lane5: WasmI32, lane6: WasmI32, lane7: WasmI32) =>
   WasmV128
```

#### WasmV128.I16x8.**splat**

```grain
splat: (vec: WasmI32) => WasmV128
```

#### WasmV128.I16x8.**extractLaneS**

```grain
extractLaneS: (vec: WasmV128, lane: WasmI32) => WasmI32
```

#### WasmV128.I16x8.**extractLaneU**

```grain
extractLaneU: (vec: WasmV128, lane: WasmI32) => WasmI32
```

#### WasmV128.I16x8.**replaceLane**

```grain
replaceLane: (vec: WasmV128, lane: WasmI32, value: WasmI32) => WasmV128
```

#### WasmV128.I16x8.**eq**

```grain
eq: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**ne**

```grain
ne: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**ltS**

```grain
ltS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**ltU**

```grain
ltU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**gtS**

```grain
gtS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**gtU**

```grain
gtU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**leS**

```grain
leS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**leU**

```grain
leU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**geS**

```grain
geS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**geU**

```grain
geU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**abs**

```grain
abs: (vec: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**neg**

```grain
neg: (vec: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**allTrue**

```grain
allTrue: (vec: WasmV128) => Bool
```

#### WasmV128.I16x8.**bitmask**

```grain
bitmask: (vec: WasmV128) => WasmI32
```

#### WasmV128.I16x8.**shl**

```grain
shl: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I16x8.**shrS**

```grain
shrS: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I16x8.**shrU**

```grain
shrU: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I16x8.**add**

```grain
add: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**addSatS**

```grain
addSatS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**addSatU**

```grain
addSatU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**sub**

```grain
sub: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**subSatS**

```grain
subSatS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**subSatU**

```grain
subSatU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**mul**

```grain
mul: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**minS**

```grain
minS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**minU**

```grain
minU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**maxS**

```grain
maxS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**maxU**

```grain
maxU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**avgrU**

```grain
avgrU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**q15MulrSatS**

```grain
q15MulrSatS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extMulLowS**

```grain
extMulLowS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extMulHighS**

```grain
extMulHighS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extMulLowU**

```grain
extMulLowU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extMulHighU**

```grain
extMulHighU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extAddPairwiseI8x16S**

```grain
extAddPairwiseI8x16S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extAddPairwiseI8x16U**

```grain
extAddPairwiseI8x16U: (vec: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**narrowI32x4S**

```grain
narrowI32x4S: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**narrowI32x4U**

```grain
narrowI32x4U: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extendLowI8x16S**

```grain
extendLowI8x16S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extendHighI8x16S**

```grain
extendHighI8x16S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extendLowI8x16U**

```grain
extendLowI8x16U: (vec: WasmV128) => WasmV128
```

#### WasmV128.I16x8.**extendHighI8x16U**

```grain
extendHighI8x16U: (vec: WasmV128) => WasmV128
```

## WasmV128.I32x4

### Values

Functions and constants included in the WasmV128.I32x4 module.

#### WasmV128.I32x4.**const**

```grain
const:
  (lane0: WasmI32, lane1: WasmI32, lane2: WasmI32, lane3: WasmI32) =>
   WasmV128
```

#### WasmV128.I32x4.**splat**

```grain
splat: (vec: WasmI32) => WasmV128
```

#### WasmV128.I32x4.**extractLane**

```grain
extractLane: (vec: WasmV128, lane: WasmI32) => WasmI32
```

#### WasmV128.I32x4.**replaceLane**

```grain
replaceLane: (vec: WasmV128, lane: WasmI32, value: WasmI32) => WasmV128
```

#### WasmV128.I32x4.**eq**

```grain
eq: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**ne**

```grain
ne: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**ltS**

```grain
ltS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**ltU**

```grain
ltU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**gtS**

```grain
gtS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**gtU**

```grain
gtU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**leS**

```grain
leS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**leU**

```grain
leU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**geS**

```grain
geS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**geU**

```grain
geU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**abs**

```grain
abs: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**neg**

```grain
neg: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**allTrue**

```grain
allTrue: (vec: WasmV128) => Bool
```

#### WasmV128.I32x4.**bitmask**

```grain
bitmask: (vec: WasmV128) => WasmI32
```

#### WasmV128.I32x4.**shl**

```grain
shl: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I32x4.**shrS**

```grain
shrS: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I32x4.**shrU**

```grain
shrU: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I32x4.**add**

```grain
add: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**sub**

```grain
sub: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**mul**

```grain
mul: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**minS**

```grain
minS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**minU**

```grain
minU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**maxS**

```grain
maxS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**maxU**

```grain
maxU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**dotI16x8S**

```grain
dotI16x8S: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extMulLowS**

```grain
extMulLowS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extMulHighS**

```grain
extMulHighS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extMulLowU**

```grain
extMulLowU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extMulHighU**

```grain
extMulHighU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extAddPairwiseI16x8S**

```grain
extAddPairwiseI16x8S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extAddPairwiseI16x8U**

```grain
extAddPairwiseI16x8U: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**truncSatF32x4S**

```grain
truncSatF32x4S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**truncSatF32x4U**

```grain
truncSatF32x4U: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extendLowI16x8S**

```grain
extendLowI16x8S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extendHighI16x8S**

```grain
extendHighI16x8S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extendLowI16x8U**

```grain
extendLowI16x8U: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**extendHighI16x8U**

```grain
extendHighI16x8U: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**truncSatF64x2SZero**

```grain
truncSatF64x2SZero: (vec: WasmV128) => WasmV128
```

#### WasmV128.I32x4.**truncSatF64x2UZero**

```grain
truncSatF64x2UZero: (vec: WasmV128) => WasmV128
```

## WasmV128.I64x2

### Values

Functions and constants included in the WasmV128.I64x2 module.

#### WasmV128.I64x2.**const**

```grain
const: (lane0: WasmI64, lane1: WasmI64) => WasmV128
```

#### WasmV128.I64x2.**splat**

```grain
splat: (vec: WasmI64) => WasmV128
```

#### WasmV128.I64x2.**extractLane**

```grain
extractLane: (vec: WasmV128, lane: WasmI32) => WasmI64
```

#### WasmV128.I64x2.**replaceLane**

```grain
replaceLane: (vec: WasmV128, lane: WasmI32, value: WasmI64) => WasmV128
```

#### WasmV128.I64x2.**eq**

```grain
eq: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**ne**

```grain
ne: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**ltS**

```grain
ltS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**gtS**

```grain
gtS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**leS**

```grain
leS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**geS**

```grain
geS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**abs**

```grain
abs: (vec: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**neg**

```grain
neg: (vec: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**allTrue**

```grain
allTrue: (vec: WasmV128) => Bool
```

#### WasmV128.I64x2.**bitmask**

```grain
bitmask: (vec: WasmV128) => WasmI32
```

#### WasmV128.I64x2.**shl**

```grain
shl: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I64x2.**shrS**

```grain
shrS: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I64x2.**shrU**

```grain
shrU: (vec: WasmV128, shift: WasmI32) => WasmV128
```

#### WasmV128.I64x2.**add**

```grain
add: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**sub**

```grain
sub: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**mul**

```grain
mul: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extMulLowS**

```grain
extMulLowS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extMulHighS**

```grain
extMulHighS: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extMulLowU**

```grain
extMulLowU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extMulHighU**

```grain
extMulHighU: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extendLowI32x4S**

```grain
extendLowI32x4S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extendHighI32x4S**

```grain
extendHighI32x4S: (vec: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extendLowI32x4U**

```grain
extendLowI32x4U: (vec: WasmV128) => WasmV128
```

#### WasmV128.I64x2.**extendHighI32x4U**

```grain
extendHighI32x4U: (vec: WasmV128) => WasmV128
```

## WasmV128.F32x4

### Values

Functions and constants included in the WasmV128.F32x4 module.

#### WasmV128.F32x4.**const**

```grain
const:
  (lane0: WasmF32, lane1: WasmF32, lane2: WasmF32, lane3: WasmF32) =>
   WasmV128
```

#### WasmV128.F32x4.**splat**

```grain
splat: (vec: WasmF32) => WasmV128
```

#### WasmV128.F32x4.**extractLane**

```grain
extractLane: (vec: WasmV128, lane: WasmI32) => WasmF32
```

#### WasmV128.F32x4.**replaceLane**

```grain
replaceLane: (vec: WasmV128, lane: WasmI32, value: WasmF32) => WasmV128
```

#### WasmV128.F32x4.**eq**

```grain
eq: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**ne**

```grain
ne: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**lt**

```grain
lt: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**gt**

```grain
gt: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**le**

```grain
le: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**ge**

```grain
ge: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**abs**

```grain
abs: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**neg**

```grain
neg: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**sqrt**

```grain
sqrt: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**add**

```grain
add: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**sub**

```grain
sub: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**mul**

```grain
mul: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**div**

```grain
div: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**min**

```grain
min: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**max**

```grain
max: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**pMin**

```grain
pMin: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**pMax**

```grain
pMax: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**ceil**

```grain
ceil: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**floor**

```grain
floor: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**trunc**

```grain
trunc: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**nearest**

```grain
nearest: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**convertI32x4S**

```grain
convertI32x4S: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**convertI32x4U**

```grain
convertI32x4U: (vec: WasmV128) => WasmV128
```

#### WasmV128.F32x4.**demoteF64x2Zero**

```grain
demoteF64x2Zero: (vec: WasmV128) => WasmV128
```

## WasmV128.F64x2

### Values

Functions and constants included in the WasmV128.F64x2 module.

#### WasmV128.F64x2.**const**

```grain
const: (lane0: WasmF64, lane1: WasmF64) => WasmV128
```

#### WasmV128.F64x2.**splat**

```grain
splat: (vec: WasmF64) => WasmV128
```

#### WasmV128.F64x2.**extractLane**

```grain
extractLane: (vec: WasmV128, lane: WasmI32) => WasmF64
```

#### WasmV128.F64x2.**replaceLane**

```grain
replaceLane: (vec: WasmV128, lane: WasmI32, value: WasmF64) => WasmV128
```

#### WasmV128.F64x2.**eq**

```grain
eq: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**ne**

```grain
ne: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**lt**

```grain
lt: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**gt**

```grain
gt: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**le**

```grain
le: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**ge**

```grain
ge: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**abs**

```grain
abs: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**neg**

```grain
neg: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**sqrt**

```grain
sqrt: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**add**

```grain
add: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**sub**

```grain
sub: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**mul**

```grain
mul: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**div**

```grain
div: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**min**

```grain
min: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**max**

```grain
max: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**pMin**

```grain
pMin: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**pMax**

```grain
pMax: (left: WasmV128, right: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**ceil**

```grain
ceil: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**floor**

```grain
floor: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**trunc**

```grain
trunc: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**nearest**

```grain
nearest: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**convertLowI32x4S**

```grain
convertLowI32x4S: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**convertLowI32x4U**

```grain
convertLowI32x4U: (vec: WasmV128) => WasmV128
```

#### WasmV128.F64x2.**promoteLowF32x4**

```grain
promoteLowF32x4: (vec: WasmV128) => WasmV128
```

