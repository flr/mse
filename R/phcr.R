# phcr.R - DESC
# mse/R/phcr.R

# Copyright European Union, 2018
# Author: Ernesto Jardim (EC JRC) <ernesto.jardim@ec.europa.eu>
#         Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# movingF.phcr {{{
#' Moving F parametric harvest control rule
#'
#' Sets the harvest control rule parameter as the fishing mortality at a
#' reference point (e.g. F0.1), recomputed every `interval` years from the
#' stock. A stock-recruitment model is fitted if `model` is given.
#'
#' @param stk An FLStock object.
#' @param frp Name of the reference point used as target, e.g. `"f0.1"`.
#' @param model Stock-recruitment model used to compute the reference point.
#'   If missing, the reference point is computed without a stock-recruitment fit.
#' @param interval Number of years between updates of the parameter.
#' @param args A list with `ay` (assessment year) and `iy` (initial year).
#' @param hcrpars Harvest control rule parameters, returned if no update is made.
#' @param tracking Tracking information, returned unchanged.
#'
#' @return A list with `hcrpars`, the updated parameter, and `tracking`.
movingF.phcr <- function(stk, frp="f0.1", model="missing", interval, args, hcrpars, tracking) {

  # args
	ay <- args$ay
	iy <- args$iy

  # RUN brp() with or without SR fit
	if(ay == iy | (ay - iy) %% interval == 0){
		if(!missing(model)){
			sr0 <- fmle(as.FLSR(stk, model=model))
			hcrpars <- refpts(brp(FLBRP(stk, sr0)))[tolower(frp),"harvest"]
		} else {
			hcrpars <- refpts(brp(FLBRP(stk)))[tolower(frp),"harvest"]
		}
	}
	list(hcrpars=hcrpars, tracking=tracking)	
} # }}}

# brp.phcr {{{

brp.phcr <- function(stk, model, params, args, tracking) {

  brp <- brp(FLBRP(stk, sr=list(model=model, params=params)))

  rps <- refpts(brp)

  hcrpars <- FLPar(trigger=c(rps["msy", "ssb", ]))

  return(list(hcrpars=hcrpars, tracking=tracking))
}
# }}}
