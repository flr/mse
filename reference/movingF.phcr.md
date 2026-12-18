# Moving F parametric harvest control rule

Sets the harvest control rule parameter as the fishing mortality at a
reference point (e.g. F0.1), recomputed every `interval` years from the
stock. A stock-recruitment model is fitted if `model` is given.

## Usage

``` r
movingF.phcr(
  stk,
  frp = "f0.1",
  model = "missing",
  interval,
  args,
  hcrpars,
  tracking
)
```

## Arguments

- stk:

  An FLStock object.

- frp:

  Name of the reference point used as target, e.g. `"f0.1"`.

- model:

  Stock-recruitment model used to compute the reference point. If
  missing, the reference point is computed without a stock-recruitment
  fit.

- interval:

  Number of years between updates of the parameter.

- args:

  A list with `ay` (assessment year) and `iy` (initial year).

- hcrpars:

  Harvest control rule parameters, returned if no update is made.

- tracking:

  Tracking information, returned unchanged.

## Value

A list with `hcrpars`, the updated parameter, and `tracking`.
