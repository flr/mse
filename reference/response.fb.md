# Minimum effort response to the TAC

Sets a minimum effort, relative to the effort in the previous year, for
the management year when the TAC falls below the catch of the data year.

## Usage

``` r
response.fb(ctrl, min = 0.9, args, tracking)
```

## Arguments

- ctrl:

  An FLasher `fwdControl` object with the TAC targets.

- min:

  Minimum effort relative to the previous year. Applied only where the
  TAC is below past catch. Defaults to 0.90.

- args:

  A list with `ay` (assessment year), `dy` (data year) and
  `management_lag`.

- tracking:

  Tracking information, updated with the minimum applied.

## Value

A list with `ctrl`, the merged control, and `tracking`.
