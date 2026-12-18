# Set values in the tracking table of an MSE run

Assigns the values of a metric in the tracking table, `data.table`, of
an MSE run, for the given years and biological stock. The method depends
on the class of `value`.

## Usage

``` r
track(object, ...) <- value

# S4 method for class 'data.table,numeric'
track(object, step, year = dimnames(value)$year, biol = 1, ...) <- value

# S4 method for class 'data.table,FLQuant'
track(object, step, year = dimnames(value)$year, biol = 1, ...) <- value

# S4 method for class 'data.table,fwdControl'
track(object, step, year = unique(value$year), biol = 1, ...) <- value

# S4 method for class 'data.table,FLQuants'
track(object, step, year = dimnames(value)$year, ...) <- value
```

## Arguments

- object:

  The tracking table, a `data.table`.

- ...:

  Unused.

- value:

  The values to assign, a numeric vector, `FLQuant`, `FLQuants` or
  `fwdControl` object.

- step:

  Name of the metric to set, character.

- year:

  Years to set, numeric or character.

- biol:

  Biological stock index. Defaults to 1.

## Value

The updated tracking table, a `data.table`.
