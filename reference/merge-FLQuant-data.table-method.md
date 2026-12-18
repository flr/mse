# Merge an FLQuant with a data.table

Converts an FLQuant into a data.frame, including its cohort and date
columns, and merges it with a data.table.

## Usage

``` r
# S4 method for class 'FLQuant,data.table'
merge(x, y, by = "iter", ...)
```

## Arguments

- x:

  An FLQuant object.

- y:

  A data.table to merge with.

- by:

  Name of the column(s) to merge on. Defaults to `"iter"`.

- ...:

  Further arguments, currently unused.

## Value

A data.frame with the result of the merge.
