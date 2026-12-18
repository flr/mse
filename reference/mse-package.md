# Tools for Running Management Strategy Evaluations using FLR

The mse package provides functions and methods to build, run and analyse
Management Strategy Evaluation (MSE) simulations, using the FLR classes
and the FLasher and FLBRP packages.

## Classes

The package defines the following S4 classes:

- `FLo`: Parent class of operating models.

- `FLom`: Single-stock operating model, extends `FLo`.

- `FLombf`: Multi-fleet, biomass-based operating model, extends `FLo`.

- `FLoem`: Observation error model.

- `FLiem`: Implementation error model.

- `mseCtrl`: Control object specifying how a module is run.

- `mpCtrl`: List of `mseCtrl` objects defining a management procedure.

- `FLmse`: Container for the results of a single MSE run.

- `FLmses`: Container for a set of `FLmse` objects.

## See also

Useful links:

- Report bugs at <https://github.com/flr/mse/issues>

## Author

**Maintainer**: Iago Mosqueira <iago.mosqueira@wur.nl>

Authors:

- Iago Mosqueira <iago.mosqueira@wur.nl>

- Ernesto Jardim <ernesto.jardim@ipma.pt>
