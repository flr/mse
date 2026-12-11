# FLo-class.R - DESC
# mse/R/FLo-class.R

# Copyright Iago MOSQUEIRA (WMR), 2020
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


# FLo: OM parent class {{{

#' A virtual parent class for operating models (OM)
#'
#' Parent class of the operating model classes `FLom` and `FLombf`, holding
#' the name, fleet behaviour and projection modules shared by both.
#'
#' @name FLo
#' @rdname FLo-class
#' @docType class
#' @aliases FLo-class
#'
#' @slot name The name of the operating model, `character`.
#' @slot fleetBehaviour Dynamics of the fishing fleet used in projections, `mseCtrl`.
#' @slot projection Projection module of the operating model, `mseCtrl`.
#' @param object An operating model (FLo) object.
#' @param ... Further arguments, currently unused.
#' @param value Object to assign in the slot.
#' @keywords classes
setClass("FLo", representation("VIRTUAL",
    name="character",
    fleetBehaviour="mseCtrl",
    projection="mseCtrl"))

# }}}

# accessors methods {{{

#' @rdname FLo-class

setMethod("name", "FLo", function(object) object@name)

#' @rdname FLo-class
#' @param value Object to assign in slot

setReplaceMethod("name", signature("FLo", "character"), function(object, value){
	object@name <- value
	object
})

#' @rdname FLo-class

setMethod("refpts", "FLo", function(object) object@refpts)

#' @rdname FLo-class
#' @param value Object to assign in slot

setReplaceMethod("refpts", signature("FLo", "FLPar"), function(object, value){
	object@refpts <- value
	object
})

#' @rdname FLo-class

setGeneric("fleetBehaviour", function(object, ...) standardGeneric("fleetBehaviour"))

#' @rdname FLo-class

setMethod("fleetBehaviour", "FLo", function(object) object@fleetBehaviour)

#' @rdname FLo-class
#' @param value Object to assign in slot

setGeneric("fleetBehaviour<-", function(object, value) standardGeneric("fleetBehaviour<-"))

#' @rdname FLo-class

setReplaceMethod("fleetBehaviour", signature("FLo", "mseCtrl"), function(object, value){
	object@fleetBehaviour <- value
	object
})

#' @rdname FLo-class

setGeneric("projection", function(object, ...) standardGeneric("projection"))

#' @rdname FLo-class

setMethod("projection", "FLo", function(object) object@projection)

#' @rdname FLo-class
#' @param value Object to assign in slot

setGeneric("projection<-", function(object, value) standardGeneric("projection<-"))

#' @rdname FLo-class

setReplaceMethod("projection", signature("FLo", "mseCtrl"), function(object, value){
	object@projection <- value
	object
})

# }}}

# show {{{
setMethod('show', signature('FLo'),
  function(object) {
    summary(object)
  }
) # }}}

# debug {{{

#' @rdname debug-mse
#' @details For objects of classes *FLom* and *FLombf*, *debug* and *undebug* will set
#' and unset the debugging flag on the function stored in the *projection* slot.

setMethod("debug", signature(fun="FLo"),
  function(fun) {
    debug(method(projection(fun)))
  })

#' @rdname debug-mse

setMethod("undebug", signature(fun="FLo"),
  function(fun) {
    undebug(method(projection(fun)))
  })
# }}}

# fwd.om {{{

#' A method to project the operating model (OM)
#'
#' Lorem ipsum dolor sit amet, consectetur adipiscing elit. Pellentesque eleifend
#' odio ac rutrum luctus. Aenean placerat porttitor commodo. Pellentesque eget porta
#' libero. Pellentesque molestie mi sed orci feugiat, non mollis enim tristique. 
#' Suspendisse eu sapien vitae arcu lobortis ultrices vitae ac velit. Curabitur id 
#'
#' @name fwd.om
#' @rdname fwd.om
#' @aliases fwd.om
#' @param om the OM as an FLo object.
#' @param ctrl the fwdControl object with objectives and constraints
#' @param ... Further arguments passed to `fwd()`.
 
fwd.om <- function(om, ctrl, ...){
	
  args <- list(...)

	args$object <- om
	args$control <- ctrl

  # CALL using tryCatch
  om <- tryCatch(do.call(fwd, args),
    # error, STOP
    error = function(e) {
      stop("fwd() could not be run, check args and ctrl, use debug(om)")
    }
  )

	list(om=om)
}
# }}}

# setdeviances {{{
#' Set the deviances of an operating model or observation model
#'
#' Replaces the deviances of an object, using the `deviances<-` method.
#'
#' @param x An FLom, FLombf or FLoem object.
#' @param deviances The deviances to assign, as accepted by `deviances<-`.
#'
#' @return The modified object `x`.
setdeviances <- function(x, deviances) {

  deviances(x) <- deviances

  return(x)
}
# }}}
