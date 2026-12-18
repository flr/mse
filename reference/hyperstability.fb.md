# Hyperstability relationship between fishing effort and F

Rescales the F targets of a fishing control so that they follow a power
relationship with fishing effort, allowing hyperstable or hyperdepleted
fleets to be simulated.

## Usage

``` r
hyperstability.fb(
  ctrl,
  beta = 1,
  maxF = 2,
  alpha = maxF^(1 - beta),
  tracking,
  args
)
```

## Arguments

- ctrl:

  An FLasher `fwdControl` object with the F targets.

- beta:

  Exponent of the relationship. A value of 1 gives a linear relationship
  between F and effort.

- maxF:

  Maximum F, where the power curve meets the linear relationship.

- alpha:

  Scaling constant. Defaults to `maxF^(1 - beta)`.

- tracking:

  Tracking information, returned unchanged.

- args:

  Additional arguments, unused.

## Value

A list with `ctrl`, the updated control, and `tracking`.
