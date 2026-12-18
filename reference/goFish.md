# Run the management cycle of an operating model

Runs the simulation loop of an operating model between the initial and
final years of a [`mp()`](https://flrproject.org/mse/reference/mp.md)
run. At each management step it applies the observation, estimation,
harvest control rule and implementation modules, and projects the
operating model forward.

## Usage

``` r
goFish(om, ...)

# S4 method for class 'FLom'
goFish(om, fb, projection, oem, iem, tracking, ctrl, args, verbose, p, .DEBUG)

# S4 method for class 'FLombf'
goFish(om, fb, projection, oem, iem, tracking, ctrl, args, verbose, p, .DEBUG)
```

## Arguments

- om:

  An FLom or FLombf object, or other operating model.

- ...:

  Further arguments passed to the method.

- fb:

  A feedback control (fb) object, or `NULL`.

- projection:

  Projection module of the operating model.

- oem:

  An FLoem object for the Observation Error Model.

- iem:

  An FLiem object for the Implementation Error Model.

- tracking:

  Tracking information, as an FLQuant.

- ctrl:

  An mpCtrl object defining the MP modules.

- args:

  A list of MSE run arguments.

- verbose:

  Logical. Should output be verbose?

- p:

  Progress handler or `NULL`.

- .DEBUG:

  Logical. Enables debugging output for development.

## Value

A list with `om`, the projected operating model, `tracking`, `oem` and
`args`.
