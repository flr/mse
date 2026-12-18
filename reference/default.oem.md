# Default observation error model

Builds the default `FLoem` object for an operating model. Observations
match the operating model stock, and the deviances are set to one, so
that no error is added.

## Usage

``` r
default.oem(om)
```

## Arguments

- om:

  An FLom or FLombf object.

## Value

An FLoem object using `perfect.oem` as method.
