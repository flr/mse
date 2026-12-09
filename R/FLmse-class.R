# FLmse-class.R - DESC
# mse/R/FLmse-class.R

# Copyright European Union, 2018
# Author: Ernesto Jardim (EC JRC) <ernesto.jardim@ec.europa.eu>
#         Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.

globalVariables(c("label"))

# FLmse {{{

#' FLmse class
#' 
#' Representation of a single Management Strategy Evaluation (MSE) projection.
#'
#' @description FLmse stores the operating model, tracking object, control (mpCtrl),
#' and oem as used during an MSE run as well as miscellaneous args. Accessors
#' are provided for om, tracking, control and oem.
#'
#' @section Slots:
#' \describe{
#' \item{om}{The operating model used by the simulation. Of a class inherting from `FLo`.}
#' \item{tracking}{FLQuants. Tracking structure used to record decisions and diagnostics.}
#' \item{control}{mpCtrl. Management procedure control used for the run.}
#' \item{oem}{FLoem. Observation error model configuration.}
#' \item{args}{list. Miscellaneous MSE arguments (iy, fy, ay, dy, data_lag, management_lag, etc.).}
#' }
#'
#' @details Methods provided on FLmse dispatch to slots in the contained OM and OEM
#' (e.g. stock(), catch(), ssb(), fbar(), metrics()). Use iter() to change
#' iteration slices for contained objects.
#'
#' @examples
#' \dontrun{
#' # construct minimal FLmse
#' fm <- methods::new("FLmse")
#' om(fm) <- methods::new("FLom")
#' }


#' @title S4 class \code{FLmse}
#'
#' @description The \code{FLmse} class stores information relative to the MSE's management procedure'.
#'
#' @section Slots:
#' \describe{
#'    \item{om}{\code{FLom} with the operating model.}
#'    \item{tracking}{\code{FLQuant} with record of decisions made during the mp cycle.}
#'    \item{args}{\code{list} with assorted arguments required to run the MSE cycle.}
#'  }
#' @param biol Name or index of the biological stock, character or numeric.
#' @param i Iteration number or name.
#' @param object,obj,name An FLmse object.
#' @param metrics Metrics to compute, as passed to `performance()`.
#' @template Accessors
#' @template Constructors
#' @docType class
#' @name FLmse-class
#' @rdname FLmse-class
#' @aliases FLmse-class
#'

FLmse <- setClass("FLmse",
	slots=c(
    om="FLo",
		tracking="data.table",
    control="mpCtrl",
    oem="FLoem",
    # TODO args vs. mpargs
		args="list"
	),
  prototype=prototype(
    tracking=data.table()
  )
)

#' @rdname FLmse-class
#' @param ... Further arguments passed to the constructor.
#' @aliases FLmse FLmse-methods
setGeneric("FLmse")

setMethod("initialize", "FLmse",
    function(.Object,
             ...,
             om, tracking, control, oem, args) {
      if (!missing(om)) .Object@om <- om 
      if (!missing(tracking)) .Object@tracking <- tracking
      if (!missing(control)) .Object@control <- control
      if (!missing(oem)) .Object@oem <- oem
      if (!missing(args)) .Object@args <- args
      .Object <- callNextMethod(.Object, ...)
      .Object
}) # }}}

# accessor methods {{{

# om

#' @rdname FLmse-class
#' @aliases om om-methods
setGeneric("om", function(object, ...) standardGeneric("om"))

#' @rdname FLmse-class
setMethod("om", "FLmse", function(object) object@om)

#' @rdname FLmse-class
#' @param value the new object
#' @aliases om<- om<--methods
setGeneric("om<-", function(object, value) standardGeneric("om<-"))

#' @rdname FLom-class
setReplaceMethod("om", signature("FLmse", "FLo"), function(object, value){
	object@om <- value
	object
})

# tracking

#' @rdname FLmse-class
#' @aliases tracking tracking-methods
setGeneric("tracking", function(object, ...) standardGeneric("tracking"))

#' @rdname FLmse-class

setMethod("tracking", signature("FLmse"),
  function(object, biol="missing") {
    return(object@tracking)
})

#' @rdname FLmse-class
#' @param value the new object
#' @aliases tracking<- tracking<--methods
setGeneric("tracking<-", function(object, ..., value) standardGeneric("tracking<-"))

#' @rdname FLom-class

setReplaceMethod("tracking", signature("FLmse", "data.table"),
  function(object, value) {
	  object@tracking <- value
  	object
})

# control

#' @rdname FLmse-class
setMethod("control", "FLmse",
  function(object, i=NULL) {
    if(is.null(i))
      return(object@control)
    else
      return(object@control[[i]])
  })


#' @rdname FLom-class
setReplaceMethod("control", signature("FLmse", "mpCtrl"),
  function(object, value) {
	  object@control <- value
	  object
})

setReplaceMethod("control", signature("FLmse", "mseCtrl"),
  function(object, i, value) {
	  object@control[[i]] <- value
	  object
})

# oem

#' @rdname FLmse-class
#' @aliases oem oem-methods
setGeneric("oem", function(object, ...) standardGeneric("oem"))

#' @rdname FLmse-class
setMethod("oem", "FLmse", function(object) object@oem)

#' @rdname FLmse-class
#' @param value the new object
#' @aliases oem<- oem<--methods
setGeneric("oem<-", function(object, value) standardGeneric("oem<-"))

#' @rdname FLom-class
setReplaceMethod("oem", signature("FLmse", "FLoem"), function(object, value){
	object@oem <- value
	object
})

# args

#' @rdname FLmse-class
setMethod("args", "FLmse", function(name) name@args)

#' @rdname FLmse-class
setReplaceMethod("args", signature("FLmse", "list"), function(object, value){
	object@args <- value
	object
})

# }}}

# @om accessors {{{

#' @rdname FLmse-class
setMethod("stock", "FLmse", function(object) stock(om(object)))

#' @rdname FLmse-class
setMethod("biols", "FLmse", function(object) biol(om(object)))

setMethod("sr", "FLmse", function(object) sr(om(object)))

#' @rdname FLmse-class
setMethod("refpts", "FLmse", function(object) refpts(om(object)))

# }}}

# summary {{{
setMethod("summary", signature(object="FLmse"),
  function(object) {

    callNextMethod()

    cat("\n")

    # tracking
    cat("-- tracking\n")
    # TODO tracking <- yearMeans(tracking(object))
 
    # CONVERT dimnames$year to range 
    # ydns <- dimnames(tracking(object))$year
    # dimnames(tracking)$year <- paste(c(ydns[1], ydns[length(ydns)]), collapse="-")

    # cat(show(tracking), "\n")

    # control
    cat("-- control\n")
    control <- object@control

    for(i in names(control)) {
      cat(paste0(i, ":"), "\n")
      cat("\tMethod: ", find_original_name(method(control[[i]])), "\n")
    }

    # oem
    cat("-- oem\n")
    oem <- oem(object)

    # TODO
    show(oem)
    
    # args
    cat("-- args\n")
    args <- args(object)

    cat(
      paste0(names(args), unname(unlist(lapply(args, function(x) {
        if(length(x) == 1) paste(":", x)
        else paste(":", paste(x[1], x[length(x)], sep="-"))
      }))), collapse=", "), "\n")


  }
) # }}}

# metrics {{{

#' @rdname FLmse-class
setMethod("metrics", signature(object="FLmse", metrics="ANY"),
  function(object, metrics) {
    metrics(om(object), metrics)
})

#' @rdname FLmse-class
setMethod("metrics", signature(object="FLmse", metrics="missing"),
  function(object) {
    metrics(om(object))
}) 

# standard metrics

#' @rdname FLmse-class
setMethod("ssb", "FLmse", function(object) ssb(om(object)))

#' @rdname FLmse-class
setMethod("catch", "FLmse", function(object) catch(om(object)))

setMethod("fbar", "FLmse", function(object) fbar(om(object)))

#' @rdname FLmse-class
setMethod("rec", "FLmse", function(object) rec(om(object)))

# }}}

# tracking metrics {{{

setMethod("time", signature(x="FLmse"),
  function(x) {
    return(c(yearSums(iterSums(tracking(x)["time",]))))
  }
)
# }}}

# iter {{{
#' @rdname FLmse-class
setMethod("iter", signature(obj="FLmse"),
  function(obj, i) {

    # OM
    om(obj) <- iter(om(obj), i)
    # OEM
    oem(obj) <- iter(oem(obj), i)
    # tracking
    tra <- slot(obj, "tracking")
    slot(obj, "tracking") <- tra[eval(tra[, i %in% ..iter]),]

    return(obj)
  }
)
# }}}

# dims {{{
#' @rdname FLmse-class
setMethod("dims", signature(obj="FLmse"),
  function(obj) {
    dims(om(obj))
  }
) # }}}

# window {{{
setMethod("window", signature(x="FLmse"),
  function(x, start=dims(x)$minyear, end=dims(x)$maxyear) {

    om(x) <- window(om(x),  start=start, end=end)
    oem(x) <- window(oem(x), start=start, end=end)

    tracking(x) <- tracking(x)[year <= start | year >= end]

    return(x)
  }
) # }}}

# compare {{{
setMethod("compare", signature(result = "FLmse", target = "FLmse"),
  function(result, target) {

  slot(result, "tracking") <- slot(result, "tracking")[!metric %in% c("pid", "time")]
  slot(target, "tracking") <- slot(target, "tracking")[!metric %in% c("pid", "time")]
  
  all.equal(result, target)
})
# }}}
