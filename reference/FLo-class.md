# A virtual parent class for operating models (OM)

Parent class of the operating model classes `FLom` and `FLombf`, holding
the name, fleet behaviour and projection modules shared by both.

## Usage

``` r
# S4 method for class 'FLo'
name(object)

# S4 method for class 'FLo,character'
name(object) <- value

# S4 method for class 'FLo'
refpts(object)

# S4 method for class 'FLo,FLPar'
refpts(object) <- value

fleetBehaviour(object, ...)

# S4 method for class 'FLo'
fleetBehaviour(object)

fleetBehaviour(object) <- value

# S4 method for class 'FLo,mseCtrl'
fleetBehaviour(object) <- value

projection(object, ...)

# S4 method for class 'FLo'
projection(object)

projection(object) <- value

# S4 method for class 'FLo,mseCtrl'
projection(object) <- value
```

## Arguments

- object:

  An operating model (FLo) object.

- value:

  Object to assign in slot

- ...:

  Further arguments, currently unused.

## Slots

- `name`:

  The name of the operating model, `character`.

- `fleetBehaviour`:

  Dynamics of the fishing fleet used in projections, `mseCtrl`.

- `projection`:

  Projection module of the operating model, `mseCtrl`.
