# Maximum effort limit

Limits the fishing effort in each implementation year to a maximum,
relative to the effort in the previous year.

## Usage

``` r
effortlimit.fb(ctrl, max = 1, tracking, args)
```

## Arguments

- ctrl:

  An FLasher `fwdControl` object with the effort targets.

- max:

  Maximum effort relative to the previous year. Defaults to 1.

- tracking:

  Tracking information, returned unchanged.

- args:

  A list with `it`, the number of iterations.

## Value

A list with `ctrl`, the updated control, and `tracking`.
