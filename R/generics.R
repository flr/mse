# generics.R - Method generics defined in the package
# mse/R/generics.R

# Copyright Iago MOSQUEIRA (WMR), 2021
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

globalVariables(c(".", "ay", "iy", "mys", "bufflow", "buffup", "data_lag",
  "dy", "frq", "fy", "lim", "management_lag", "min", "sloperatio", "..iter",
  "..year", "x", "y", "i", "j", "J", "k", "metric", "nsqy", "object", "qname", 
  "trigger", "y0", "enptarget"))

# debug, undebug {{{

#' Debugging mse modules
#'
#' Set and unset the debugging flag of a function inside the *method* slot of
#' a mseCtrl object.
#'
#' Modules in the mse control object contain the function to be called in the
#' *method* slot. To debug and check the behaviour of an individual function,
#' the *debug* method will start a browser session next time it is called.
#' Debugging functions requires the parallel flag to be set to FALSE, or that
#' no parallel backend is loaded.
#'
#' @param fun Module or control object to debug.
#' @param text Name of module in mpCtrl.
#' @param condition Unused.
#' @param signature Name of module in mpCtrl.
#'
#' @return Both functions invisibly return NULL
#'
#' @name debug-mse
#' @rdname debug-mse
#' @aliases debug-mse debug
#' @author Iago Mosqueira (WMR)
#' @seealso [`debug`]
#' @keywords methods

setGeneric("debug", useAsDefault = base::debug)
setGeneric("undebug", useAsDefault = base::undebug)

# }}}

#' Run the management cycle of an operating model
#'
#' Runs the simulation loop of an operating model between the initial and
#' final years of a `mp()` run. At each management step it applies the
#' observation, estimation, harvest control rule and implementation modules,
#' and projects the operating model forward.
#'
#' @param om An FLom or FLombf object, or other operating model.
#' @param ... Further arguments passed to the method.
#' @param fb A feedback control (fb) object, or `NULL`.
#' @param projection Projection module of the operating model.
#' @param oem An FLoem object for the Observation Error Model.
#' @param iem An FLiem object for the Implementation Error Model.
#' @param tracking Tracking information, as an FLQuant.
#' @param ctrl An mpCtrl object defining the MP modules.
#' @param args A list of MSE run arguments.
#' @param verbose Logical. Should output be verbose?
#' @param p Progress handler or `NULL`.
#' @param .DEBUG Logical. Enables debugging output for development.
#'
#' @return A list with `om`, the projected operating model, `tracking`, `oem`
#'   and `args`.
#' @name goFish
#' @rdname goFish
#' @aliases goFish
#' @keywords methods
setGeneric("goFish", function(om, ...) standardGeneric("goFish"))

#' Set values in the tracking table of an MSE run
#'
#' Assigns the values of a metric in the tracking table, `data.table`, of an
#' MSE run, for the given years and biological stock. The method depends on
#' the class of `value`.
#'
#' @name track-set
#' @rdname track-set
#' @aliases track<-
#' @param object The tracking table, a `data.table`.
#' @param step Name of the metric to set, character.
#' @param year Years to set, numeric or character.
#' @param biol Biological stock index. Defaults to 1.
#' @param ... Unused.
#' @param value The values to assign, a numeric vector, `FLQuant`, `FLQuants`
#'   or `fwdControl` object.
#'
#' @return The updated tracking table, a `data.table`.
#' @keywords methods
setGeneric("track<-", function(object, ..., value)
  standardGeneric("track<-"))

setGeneric("performance", function(x, ...) standardGeneric("performance"))

#' @rdname performance
#' @aliases performance<-
#' @param value Object to assign, an FLmse or FLmses performance table, `data.frame`.
setGeneric("performance<-", function(x, ..., value)
  standardGeneric("performance<-"))

