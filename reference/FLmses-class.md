# A class for the results of multiple MSE runs

Holds a list of FLmse objects, one per run, together with the
performance metrics of each run.

Constructor for FLmses objects, from FLmse objects or a list of them,
with an optional table of performance metrics.

## Usage

``` r
FLmses(object, performance, ...)

# S4 method for class 'missing,missing'
FLmses(object, performance, ...)

# S4 method for class 'FLmse,ANY'
FLmses(object, performance, ...)

# S4 method for class 'FLo,ANY'
FLmses(object, performance, ...)

# S4 method for class 'list,data.frame'
FLmses(object, performance)

# S4 method for class 'list,missing'
FLmses(
  object,
  statistics = "missing",
  years = "missing",
  metrics = "missing",
  ...
)

# S4 method for class 'FLmses'
c(x, ...)

# S4 method for class 'FLmses,FLmse'
x$name <- value

# S4 method for class 'FLmses,ANY,missing,ANY'
x[i, drop = FALSE]

# S4 method for class 'FLmses'
tracking(object, ...)
```

## Arguments

- object, x:

  An FLmses object. For the constructor, an FLmse or FLo object, or a
  list of them.

- performance:

  A data.frame with the performance metrics of each run.

- ...:

  Further FLmse objects, when `object` is missing.

- statistics:

  Statistics to compute, as passed to
  [`performance()`](https://flrproject.org/mse/reference/performance.md).

- years:

  Years to compute over, as passed to
  [`performance()`](https://flrproject.org/mse/reference/performance.md).

- metrics:

  Metrics to compute, as passed to
  [`performance()`](https://flrproject.org/mse/reference/performance.md).

- name:

  Name of the run.

- value:

  An FLmse object to assign.

- i:

  Index of the run to extract, numeric or name.

- drop:

  Logical, passed to `[`. Defaults to `FALSE`.

## Value

An FLmses object.

## Slots

- `performance`:

  Performance metrics of each run, `data.table`.
