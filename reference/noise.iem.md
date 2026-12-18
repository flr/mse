# Add noise to the implementation of control targets

Applies noise to the target values of a control object, to simulate
errors in the implementation of management decisions.

## Usage

``` r
noise.iem(ctrl, noise, multiplicative = TRUE, fishery = NULL, args, tracking)
```

## Arguments

- ctrl:

  An FLasher `fwdControl` object with the targets.

- noise:

  Noise values, either numeric or an FLQuant with dimensions `year` and
  `iter`. If missing, no noise is added.

- multiplicative:

  Logical. If `TRUE` (default) the noise multiplies the target values,
  otherwise it is added to them.

- fishery:

  Unused.

- args:

  Additional arguments, unused.

- tracking:

  Tracking information, returned unchanged.

## Value

A list with `ctrl`, the updated control, and `tracking`.
