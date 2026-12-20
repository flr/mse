# S4 class `FLiem`

The `FLiem` class stores the information relative to the implementation
error model of the MSE.

## Usage

``` r
# S4 method for class 'FLiem'
initialize(.Object, ...)

# S4 method for class 'FLiem'
iter(obj, i)

# S4 method for class 'NULL'
iter(obj, i)
```

## Arguments

- .Object, obj:

  An FLiem object.

- ...:

  Further arguments passed to the initialize method.

- i:

  Iteration number or name, passed to
  [`FLCore::iter()`](https://flrproject.org/FLCore/reference/iter.html).

## Slots

- `method`:

  The method to berun, class `function`.

- `args`:

  Arguments to be used when `method` is called, class list.

## Constructor

A construction method exists for this class that can take named
arguments for any of its slots. All slots are then created to match the
requirements of the class validity. If an unnamed `FLQuant` object is
provided, this is used for sizing, but not for populating any slot.
