# Shortcut observation error model

Returns the perfect stock from the operating model over the years up to
the data year, with the deviances applied to the last `frq` years. No
survey indices are generated.

## Usage

``` r
shortcut.oem(stk, deviances, observations, args, tracking, ...)
```

## Arguments

- stk:

  An FLStock object, the operating model stock.

- deviances:

  A list with the stock deviances, `stk`, to apply.

- observations:

  A list with the current observations, updated with the new stock.

- args:

  A list with `y0` (first year), `dy` (data year) and `frq`.

- tracking:

  Tracking information, returned unchanged.

- ...:

  Unused.

## Value

A list with `stk`, the observed stock, `idx`, an empty FLIndices,
`observations`, and `tracking`.
