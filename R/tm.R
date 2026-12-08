# tm,.R - DESC
# mse/R/tm.R

# Copyright European Union, 2018
# Author: Ernesto Jardim (EC JRC) <ernesto.jardim@ec.europa.eu>
#         Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# mpa.tm {{{

#' Marine protected area technical measure
#'
#' Computes a new fishing selectivity pattern from a predicted selectivity
#' objective, rescaled to match the mean fishing mortality of the reference
#' period.
#'
#' @param stk An FLStock object.
#' @param args A list with `sqy`, the years of the reference period.
#' @param sel.objective A model object, such as a fitted `loess`, used with
#'   `predict()` to obtain the selectivity by age and year.
#' @param tracking Tracking information, returned unchanged.
#'
#' @return A list with `flq`, the new selectivity-at-age as an FLQuant, and
#'   `tracking`.
mpa.tm <- function(stk, args, sel.objective, tracking){             
	sqy <- args$sqy
	sold <- snew <- yearMeans(harvest(stk)[,sqy])
	snew[] <- predict(sel.objective, x=as.numeric(dimnames(snew)[[1]]))
	v <- range(stk, "minfbar"):range(stk,"maxfbar")
	snew <- snew * mean(sold[v])/mean(snew[v])
	list(flq=snew, tracking=tracking)
} # }}}
