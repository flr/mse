# Marine protected area technical measure

Computes a new fishing selectivity pattern from a predicted selectivity
objective, rescaled to match the mean fishing mortality of the reference
period.

## Usage

``` r
mpa.tm(stk, args, sel.objective, tracking)
```

## Arguments

- stk:

  An FLStock object.

- args:

  A list with `sqy`, the years of the reference period.

- sel.objective:

  A model object, such as a fitted `loess`, used with
  [`predict()`](https://rdrr.io/r/stats/predict.html) to obtain the
  selectivity by age and year.

- tracking:

  Tracking information, returned unchanged.

## Value

A list with `flq`, the new selectivity-at-age as an FLQuant, and
`tracking`.
