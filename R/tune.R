# tune.R - Algorithms for tuning MPs
# mse/R/tune.R

# Copyright European Union, 2018
# Author: Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

# tunebisect: BISECTION tuning {{{

#' Tune Management Procedures Using Bisection Method
#'
#' The `tunebisect` function is designed to tune a single parameter of a single
#' modules in a Management Procedure (MP), typically in the Harvest Control Rule (hcr).
#' It uses a bisection algorithm to iteratively adjust the parameter value unitl it
#' achieves specified probability value for a given management objective overn a 
#' selected time frame. For example, it can try to find a value for the `target` 
#' argument of a `hocketstick.hcr` that obtains a 60% mean probability of SSB being above
#' SSB\[MSY\] over the 2032 to 2042 period.
#'
#' Two initial MP runs are carried out employing the argument values provided in `tune`. 
#' They need to return probabilities that are on both sides of the expected one. If not, 
#' the function will return both runs for inspection. The function should then be rerun
#' with an wider range of values, or the time-frame extended.
#'
#' @references{
#' Burden, Richard L.; Faires, J. Douglas (2016), "2.1 The Bisection Algorithm", Numerical Analysis (10th ed.), Cenage Learning, ISBN 978-1-305-25366-7
#' }
#'
#' @param om An object representing the Operating Model, of class \linkS4class{FLom} or \linkS4class{FLombf}.
#' @param oem Observation Error Model, class \linkS4class{FLoem} or missing, the default.
#' @param control A control object containing the settings and parameters for the Management Procedure, class  \linkS4class{mpCtrl}.
#' @param statistic A named list of length 1 defining the statistic used for tuning. The list must include:
#'   \describe{
#'     \item{name}{The name of the statistic.}
#'     \item{formula}{The formula used to compute the statistic.}
#'     \item{desc}{A description of the statistic.}
#'   }
#' @param metrics Optional. A set of metrics used for performance evaluation; defaults to `NULL` to use the default metrics for the class of the `om` object.
#' @param args A list of arguments for running the Management Procedure. Must include  `iy` (initial year).
#' @param tune A named list specifying the parameter of the HCR to tune and its range.  The list must include  the parameter name and the minimum and maximum values as a vector of length 2.
#' @param prob The target probability for tuning; defaults to `0.5`. Must be a value between 0 and 1.
#' @param tol Tolerance for the difference between the computed and target probabilities; defaults to `0.01`.
#' @param maxit Maximum number of iterations, defaults to 12.
#' @param years Years over which the statistic is computed, character.
#' @param parallel Logical. Should the runs be parallelised?
#' @param verbose Logical. Should progress be printed?
#' @param window Logical. Should the output be trimmed to start in year `iy`?
#' @param ... Further arguments passed to `mp()`.
#' @param iem An FLiem object for the Implementation Error Model.
#' @examples
#' # dataset contains both OM (FLom) and OEM (FLoem)
#' data(plesim)
#' # choose sa and hcr
#' control <- mpCtrl(list(
#'   est = mseCtrl(method=perfect.sa),
#'   hcr = mseCtrl(method=hockeystick.hcr, args=list(lim=0,
#'   trigger=14000, target=0.18))))
#' # load statistics
#' data(statistics)
#' tun <- tunebisect(om, oem=oem, control=control, args=list(iy=2021, fy=2035),
#' tune=list(target=c(0.12, 0.32)),
#' metrics=list(SB=ssb), statistic=statistics['PSBMSY'], years=2025:2034)
#' # Plot tuned MP
#' plot(om, tun)

tunebisect <- function(om, oem=NULL, iem=NULL, control,
  statistic, metrics=NULL, args, tune, prob=0.5,
  tol=0.01, maxit=12, years=ac(seq(args$iy + 1, args$fy - 1)),
  parallel=TRUE, verbose=TRUE, window=TRUE, ...) {

  # CALL recursively if multiple prob
  if(length(prob) > 1) {

    res <- (lapply(setNames(prob, nm=paste0("prob_", prob)), function(p) {
      message(paste0("Tuning for prob=", p))
      tunebisect(om=om, oem=oem, control=control, statistic=statistic, 
        metrics=metrics, args=args, tune=tune, prob=p, tol=tol,
        maxit=maxit, years=years, verbose=verbose, ...)
    }))

    # WARN if not tuned
    if(any(!unlist(lapply(res, is, 'FLmses')))) {
      warning("Some tuning(s) did not converge, check individual results.")

      return(res)

    } else {
      return(FLmses(res))
    }
  }

  # ADD args$fy
  if(is.null(args$fy))
    args$fy <- dims(om)$maxyear
  
  # CHECK years
  if(!all(unique(unlist(years)) %in% seq(args$iy, args$fy)))
    stop("Years for statistic computation 'years' outside of 'args' year range (iy:fy).")

  # CHECK that tune names match args(control$hcr)
  if(!all(names(tune) %in% formalArgs(method(control$hcr))))
    stop("Element in tune must be a argument of method(control$hcr).")

  # CHECK length(tune)  == 1
  if(length(tune) > 1)
    stop(paste0("'tunebisect' can only tune for a single HCR argument, got ",
      names(tune), "."))

  # CHECK length(tune[[1]]) == 2
  if(length(tune[[1]]) != 2)
    stop("Range of argument for tuning has more than 2 values, need min and max.")
  # CHECK statistic: single statistic as length 1 list
  if(length(statistic) != 1 | is.null(statistic[[1]])) {
    stop("'statistic' must be a named list of length 1 with formula, 'name', and 'desc'")
  }

  # CHECK 0 < prob < 1
  if(!(prob >=0 & prob <=1))
    stop("prob must be a value between 0 and 1.")

  # --- RUN at min

  cmin <- control
  cmin$hcr@args[names(tune)] <- lapply(tune, '[', 1)

  # PRINT at top
  if(verbose)
    message(paste0("[1] ", names(tune), ": ",
      unlist(cmin$hcr@args[names(tune)])))

  rmin <- mp(om, oem=oem, iem=iem, ctrl=cmin, args=args, 
    scenario=paste0("min"), parallel=parallel, verbose=FALSE, window=window)

  pmin <- performance(rmin, metrics=metrics, statistics=statistic,
    years=list(unlist(years)), ...)[, mean(data, na.rm=TRUE)]

  obmin <- pmin - prob

  # PRINT result
  if(verbose)
    message(paste0("[1] diff: ", format(obmin, digits=2), ", prob: ",
      format(pmin, digits=2)))

  # CHECK cmin result
  if(isTRUE(all.equal(obmin, 0, tolerance=tol))) {
    return(rmin)
  }
  
  # --- RUN at max

  cmax <- control
  cmax$hcr@args[names(tune)] <- lapply(tune, '[', 2)

  # PRINT at top
  if(verbose)
    message(paste0("[2] ", names(tune), ": ",
      unlist(cmax$hcr@args[names(tune)])))

  rmax <- mp(om, oem=oem, iem=iem, ctrl=cmax, args=args,
    scenario=paste0("max"), parallel=parallel, verbose=FALSE, window=window)
  
  pmax <- performance(rmax, metrics=metrics, statistics=statistic,
    years=list(unlist(years)), ...)[, mean(data, na.rm=TRUE)]

  obmax <- pmax - prob

  # PRINT result
  if(verbose)
    message(paste0("[2] diff: ", format(obmax, digits=2), ", prob: ",
      format(pmax, digits=2)))
  
  # CHECK cmax result
  if(isTRUE(all.equal(obmax, 0, tolerance=tol))) {
    return(rmax)
  }

  # CHECK range includes 0
  # TODO: PROPOSE wider range, min * 0.5, max * 1.5, and restart (recursive?).
  if((obmin * obmax) > 0) {
    warning(paste("Range of hcr param(s) cannot achieve requested tuning objective probability: min =", round(obmin, 3), ", max=", round(obmax, 3)))
    return(FLmses(list(min=rmin, max=rmax)))
  }

  # --- LOOP bisecting

  count <- 1
  while(count <= maxit) {

    # RUN at mid
    cmid <- control
    cmid$hcr@args[[names(tune)]] <-
      (cmin$hcr@args[[names(tune)]] + cmax$hcr@args[[names(tune)]]) / 2

    # PRINT at top
    if(verbose)
      message(paste0("[", count + 2, "] ", names(tune), ": ",
        format(unlist(cmid$hcr@args[names(tune)]), digits=3)))

    rmid <- mp(om, oem=oem, iem=iem, ctrl=cmid, args=args,
      scenario=paste0("mid"), parallel=parallel, verbose=FALSE, window=window)

    pmid <- performance(rmid, metrics=metrics, statistics=statistic,
      years=list(unlist(years)), ...)[, mean(data, na.rm=TRUE)]

    obmid <- pmid - prob

    # PRINT result
    if(verbose)
      message(paste0("[", count + 2, "] diff: ", format(obmid, digits=2),
        ", prob: ", format(pmid, digits=2)))
  
    # CHECK and RETURN cmid result
    if(isTRUE(all.equal(obmid, 0, tolerance=tol))) {
      return(rmid)
    }

    # TEST LEFT
    if((obmin * obmid) < 0) {

      # SET max as new mid
      cmax <- cmid
      obmax <- obmid

    } else {
      
      # SET min as new mid
      cmin <- cmid
      obmin <- obmid
    }

    count <- count + 1
  }

  stop("Solution not found within 'maxit', check 'range', 'maxit' or 'tol'.")

} # }}}
