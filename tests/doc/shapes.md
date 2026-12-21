# shapes

shapes: a small module for testing `milang doc`.

Example:
```milang
s = import "shapes.mi"
s.area (s.Circle 1.0)
```

## `Shape`

```milang
Shape = {Circle r; Rect w h}
```

A shape

## `area`

```milang
area s
area :: Shape : Num
```

The area of a shape

## `scale`

```milang
scale k s
```

Scale a shape

**Parameters**

- `k`: factor
- `s`: the shape

**Returns:** a shape of the same kind

## `describe`

```milang
describe io s
describe :~ [console]
```

