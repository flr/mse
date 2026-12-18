# Set a target from a stock metric and a reference F

Scales the target value of the control by a stock metric in the data
year and by a target F, to set the target for the management year.

## Usage

``` r
sp.is(
  stk,
  ctrl,
  Ftarget = refpts(stk)$Ftarget,
  metric = "stock",
  output = "catch",
  args,
  tracking
)
```

## Arguments

- stk:

  An FLStock object.

- ctrl:

  An FLasher `fwdControl` object with the targets.

- Ftarget:

  Target F, defaults to `refpts(stk)$Ftarget`.

- metric:

  Name of a function applied to `stk` to obtain the stock metric in the
  data year. Defaults to `"stock"`.

- output:

  Quantity to control in the output `fwdControl`, e.g. `"catch"` or
  `"f"`. Defaults to `"catch"`.

- args:

  A list with `dy`, the data year.

- tracking:

  Tracking information, returned unchanged.

## Value

A list with `ctrl`, the updated control, and `tracking`.
