# Generate all combinations of a set of values

Builds all combinations of the values supplied, as returned by
[`expand.grid()`](https://rdrr.io/r/base/expand.grid.html), and returns
them as a named list.

## Usage

``` r
combinations(...)
```

## Arguments

- ...:

  Named vectors or lists of values to combine.

## Value

A named list with one element per input, holding the values of that
input for every combination.

## Examples

``` r
combinations(age=1:2, sex=c("F", "M"))
#> $age
#> [1] 1 2 1 2
#> 
#> $sex
#> [1] F F M M
#> Levels: F M
#> 
```
