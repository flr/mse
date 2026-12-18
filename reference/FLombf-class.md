# A class for an operating model (OM) with biological and fishery components

An operating model with one or more biological stocks (`biols`) and
fisheries (`fisheries`), each linked through the FCB array.

Joins two `FLombf` objects along the year axis: the first object is
windowed to `after`, and the second from `after + 1` to its last year.
The two windowed pieces are then combined using `FLCore::append` on the
underlying `FLBiols` and `FLFisheries` slots.

## Usage

``` r
FLombf(...)

FLombf(...)

biol(object, ...)

# S4 method for class 'FLombf'
biol(object, stock = "missing")

biol(object, ...) <- value

# S4 method for class 'FLombf,FLBiol'
biol(object, stock = "missing") <- value

biols(object, ...)

# S4 method for class 'FLombf'
biols(object, stock = "missing")

biols(object) <- value

# S4 method for class 'FLombf,list'
biols(object) <- value

fisheries(object, ...)

# S4 method for class 'FLombf'
fisheries(object)

fisheries(object) <- value

# S4 method for class 'FLombf,list'
fisheries(object) <- value

# S4 method for class 'FLombf'
refpts(object, biol = "missing")

# S4 method for class 'FLombf,FLPars'
refpts(object) <- value

# S4 method for class 'FLombf,FLPar'
refpts(object, biol = "missing") <- value

# S4 method for class 'FLombf'
FCB(object)

# S4 method for class 'FLombf,ANY'
FCB(object) <- value

# S4 method for class 'FLombf'
n(object, biol = NULL)

# S4 method for class 'FLombf'
m(object, biol = "missing")

# S4 method for class 'FLombf'
wt(object, biol = "missing")

# S4 method for class 'FLombf'
mat(object, biol = "missing")

# S4 method for class 'FLombf'
fec(object, biol = "missing")

# S4 method for class 'FLombf'
catch(object, by = "catch")

# S4 method for class 'FLombf'
landings(object, by = "catch")

# S4 method for class 'FLombf'
discards(object, by = "catch")

# S4 method for class 'FLombf'
ssb(object, biol = NULL)

# S4 method for class 'FLombf'
tsb(object, biol = NULL)

# S4 method for class 'FLombf,ANY'
vb(x, sel, ...)

# S4 method for class 'FLombf'
rec(object, biol = NULL)

# S4 method for class 'FLombf,missing'
harvest(object, biol = seq(biols(object)))

# S4 method for class 'FLombf'
dims(obj)

# S4 method for class 'FLombf'
dimnames(x)

# S4 method for class 'FLombf,missing,fwdControl'
fwd(object, control, deviances = "missing", window = FALSE, ...)

# S4 method for class 'FLombf,ANY,ANY,ANY'
x[i, j, k, l, m, n, ..., drop = FALSE]

# S4 method for class 'FLombf,NULL'
metrics(object, metrics, named = TRUE)

# S4 method for class 'FLombf,missing'
metrics(object, named = TRUE, ...)

# S4 method for class 'FLombf,list'
metrics(object, metrics, names = NULL)

# S4 method for class 'FLombf'
stock(object, full = TRUE, byfishery = FALSE)

# S4 method for class 'FLombf'
iter(obj, i)

# S4 method for class 'FLombf,FLombf'
append(x, values, after = dims(values)$minyear)

# S4 method for class 'FLombf'
deviances(object, biol = names(biols(object)))

# S4 method for class 'FLombf,FLQuant'
deviances(object, biol = names(biols(object))) <- value

# S4 method for class 'FLombf,FLQuants'
deviances(object, biol = names(biols(object))) <- value
```

## Arguments

- ...:

  Further arguments passed to the constructor.

- object, obj, x:

  An FLombf object. For `append`, `x` is used up to year `after`.

- stock:

  An FLombf object.

- value:

  Object to assign in the slot.

- biol:

  Name or index of the biological stock.

- by:

  Output by `"catch"` or `"fishery"`.

- sel:

  Selectivity or selection values.

- control:

  A fwdControl object with the targets and constraints.

- deviances:

  Deviances to apply in the projection.

- window:

  Logical. Should the object be trimmed to the years of the projection?

- i, j, k, l, m, n:

  Indices of the dimensions to subset.

- drop:

  Logical, passed to `[`.

- metrics:

  Metrics to compute, as passed to `metrics()`.

- named:

  Logical. Should the output be named by biological stock?

- names:

  Names of the output elements.

- full:

  Logical. Should the full stock be returned?

- byfishery:

  Logical. Should the output be split by fishery?

- values:

  An `FLombf` object, used from year `after + 1`.

- after:

  Integer year. The last year taken from `x`. Defaults to the last year
  of `x`.

## Value

A new `FLombf` object spanning the years of `x` up to `after` joined
with the years of `values` from `after + 1`.

## Slots

- `biols`:

  The biological stocks, `FLBiols`.

- `fisheries`:

  The fisheries exploiting the stocks, `FLFisheries`.

- `refpts`:

  The reference points of each stock, `FLPars`.

- `FCB`:

  Array linking fisheries, catch and biological stocks.

## Examples

``` r
data(plesim)
# Split an FLombf at year 2020 and re-join
om1 <- window(om, end=2020)
om2 <- window(om, start=2021)
om3 <- append(om1, om2, after=2020)
```
