# mse-package.R - Package documentation
# mse/R/mse-package.R

# Copyright European Union, 2026
#
# Distributed under the terms of the EUPL-1.2

#' @title Tools for Running Management Strategy Evaluations using FLR
#'
#' @description The \pkg{mse} package provides functions and methods to build,
#' run and analyse Management Strategy Evaluation (MSE) simulations, using the
#' FLR classes and the \pkg{FLasher} and \pkg{FLBRP} packages.
#'
#' @section Classes:
#' The package defines the following S4 classes:
#'
#' - `FLo`: Parent class of operating models.
#' - `FLom`: Single-stock operating model, extends `FLo`.
#' - `FLombf`: Multi-fleet, biomass-based operating model, extends `FLo`.
#' - `FLoem`: Observation error model.
#' - `FLiem`: Implementation error model.
#' - `mseCtrl`: Control object specifying how a module is run.
#' - `mpCtrl`: List of `mseCtrl` objects defining a management procedure.
#' - `FLmse`: Container for the results of a single MSE run.
#' - `FLmses`: Container for a set of `FLmse` objects.
#'
#' @name mse-package
#' @aliases mse-package mse
#' @keywords internal
"_PACKAGE"
