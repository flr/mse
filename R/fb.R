# fb.R - DESC
# mse/R/fb.R

# Copyright European Union, 2018
# Author: Ernesto Jardim (EC JRC) <ernesto.jardim@ec.europa.eu>
#         Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# hyperstability.fb {{{

#' Hyperstability relationship between fishing effort and F
#'
#' Rescales the F targets of a fishing control so that they follow a power
#' relationship with fishing effort, allowing hyperstable or hyperdepleted
#' fleets to be simulated.
#'
#' @param ctrl An FLasher `fwdControl` object with the F targets.
#' @param beta Exponent of the relationship. A value of 1 gives a linear
#'   relationship between F and effort.
#' @param maxF Maximum F, where the power curve meets the linear relationship.
#' @param alpha Scaling constant. Defaults to `maxF^(1 - beta)`.
#' @param tracking Tracking information, returned unchanged.
#' @param args Additional arguments, unused.
#'
#' @return A list with `ctrl`, the updated control, and `tracking`.
hyperstability.fb <- function(ctrl, beta=1, maxF=2, alpha=maxF^(1-beta), tracking, args) {

	# Only operates on F targets - so nothing happens to TAC
	# This function creates a control file to be later used in the fwd()
	# function where two optional relations are established between
	# fishing effort and fishing mortality
	
  # Beta is in this MSE either 1 for a 1:1 linear relationship between
	# F and effort, if beta = 0.7, the relation is not linear and it can
	# mimick a hyperstability scenario.
	# alpha = maxF^(1-beta) # linear meets curve at maxF
	
  ctrl$value[ctrl$quant == 'f'] <- alpha *
    ctrl$value[ctrl$quant == 'f']^beta
	
  list(ctrl=ctrl, tracking=tracking)
	
} # }}}

# response.fb {{{

#' Minimum effort response to the TAC
#'
#' Sets a minimum effort, relative to the effort in the previous year, for the
#' management year when the TAC falls below the catch of the data year.
#'
#' @param ctrl An FLasher `fwdControl` object with the TAC targets.
#' @param min Minimum effort relative to the previous year. Applied only where
#'   the TAC is below past catch. Defaults to 0.90.
#' @param args A list with `ay` (assessment year), `dy` (data year) and
#'   `management_lag`.
#' @param tracking Tracking information, updated with the minimum applied.
#'
#' @return A list with `ctrl`, the merged control, and `tracking`.
response.fb <- function(ctrl, min=0.90, args, tracking) {

  # GET current and previous decision year
  ay <- args$ay
  dy <- args$dy
  py <- ac(ay + args$management_lag)

  # GET past catch
  past <- tracking[[1]]['C.obs', ac(dy)]

  # ID iters where TAC_ay < C_dy
  min <- ifelse(ctrl$value < c(past), min, 0)

  mctrl <- fwdControl(year=py, quant="effort", relYear=ay,
    fishery=1, relFishery=1, min=min)

  # TRACK if min is aplied
  track(tracking, "fb.imp", ac(ay)) <- min

  return(list(ctrl=merge(ctrl, mctrl), tracking=tracking))
}
# }}}

# effortlimit.fb {{{

#' Maximum effort limit
#'
#' Limits the fishing effort in each implementation year to a maximum,
#' relative to the effort in the previous year.
#'
#' @param ctrl An FLasher `fwdControl` object with the effort targets.
#' @param max Maximum effort relative to the previous year. Defaults to 1.
#' @param tracking Tracking information, returned unchanged.
#' @param args A list with `it`, the number of iterations.
#'
#' @return A list with `ctrl`, the updated control, and `tracking`.
effortlimit.fb <- function(ctrl, max=1, tracking, args) {

  ctrl <- merge(ctrl,
    fwdControl(lapply(ctrl$year, function(x) list(year=x, relYear=x - 1,
      quant="effort", max=rep(max, args$it), fishery=1, relFishery=1)))
  )

  return(list(ctrl=ctrl, tracking=tracking))
}
# }}}
