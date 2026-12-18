# Split a target across seasons

Distributes the target value of each control row evenly, or by `ratio`,
across the seasons of the year.

## Usage

``` r
seasonal.is(stk, ctrl, args, ratio = rep(1/args$ns, args$ns), tracking, ...)
```

## Arguments

- stk:

  An FLStock object.

- ctrl:

  An FLasher `fwdControl` object with the targets.

- args:

  A list with `ns`, the number of seasons.

- ratio:

  Proportion of the target assigned to each season. Defaults to equal
  proportions.

- tracking:

  Tracking information, returned unchanged.

- ...:

  Unused.

## Value

A list with `ctrl`, a `fwdControl` object with one row per season, and
`tracking`.
