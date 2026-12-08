# mpCtrl.R - DESC
# mse/R/mpCtrl-class.R

# Copyright European Union, 2018-2021
# Author: Ernesto Jardim (EC JRC) <ernesto.jardim@ec.europa.eu>
#         Iago Mosqueira (EC JRC) <iago.mosqueira@ec.europa.eu>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.


# mpCtrl class {{{

#' @title S4 class \code{mpCtrl}
#'
#' @description The \code{mpCtrl} class defines which modules will be run my a
#' call to the `mp` function. It contains a series of objects of class *mseCtrl*
#' only for those modules required by the defined MP.
#'
#' @param .Object,object,obj,x An mpCtrl object.
#' @param i Iteration number or name.
#' @param element Name of the module, e.g. `"est"`.
#' @param name Name of the module, e.g. `"est"`.
#' @param value Object to assign in the module.
#' @slot .Data A list of mseCtrl objects, one for each module: `est`, `phcr`,
#'   `hcr`, `isys` and `tm`.
#' @template Accessors
#' @template Constructors
#' @docType class
#' @name mpCtrl-class
#' @rdname mpCtrl-class
#' @examples
#' mpCtrl(list(
#'   est = mseCtrl(method=perfect.sa),
#'   hcr = mseCtrl(method=hockeystick.hcr, args=list(lim=0,
#'   trigger=41500, target=0.27))))

mpCtrl <- setClass("mpCtrl", contains="list",
  validity=function(object) {
    if(!all(unlist(lapply(object, is, 'mseCtrl'))))
      return("mpCtrl lemenets must all be of class 'mseCtrl'")

    return(TRUE)
  })

#' @rdname mpCtrl-class
#' @param ... Further arguments passed to the constructor.
#' @aliases mpCtrl mpCtrl-methods

setMethod("initialize", "mpCtrl",
    function(.Object, ...) {

    dots <- list(...)

    # ASSIGN args list
    if(length(dots) > 1 | is(dots[[1]], 'mseCtrl')) {
          .Object@.Data <- dots
    # IF list is passed, need to assign elements
    } else {
      .Object@.Data <- dots[[1]]
    }
    .Object
    })

# }}}

# accessors {{{

# - est {{{

#' @rdname mpCtrl-class
#' @aliases est est-methods
setGeneric("est", function(object, ...) standardGeneric("est"))

#' @rdname mpCtrl-class
setMethod("est", "mpCtrl", function(object) object$est)

#' @rdname mpCtrl-class
#' @aliases est<- est<--methods
setGeneric("est<-", function(object, value) standardGeneric("est<-"))

#' @rdname mpCtrl-class
setReplaceMethod("est", signature("mpCtrl", "function"), function(object, value){
	object$est@method <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("est", signature("mpCtrl", "mseCtrl"), function(object, value){
	object$est <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("est", signature("mpCtrl", "list"), function(object, value){
	object$est@args <- value
	object
})
# }}}

# - phcr {{{

#' @rdname mpCtrl-class
#' @aliases phcr phcr-methods
setGeneric("phcr", function(object, ...) standardGeneric("phcr"))

#' @rdname mpCtrl-class
setMethod("phcr", "mpCtrl", function(object) object$phcr)

#' @rdname mpCtrl-class
#' @aliases phcr<- phcr<--methods
setGeneric("phcr<-", function(object, value) standardGeneric("phcr<-"))

#' @rdname mpCtrl-class
setReplaceMethod("phcr", signature("mpCtrl", "function"), function(object, value){
	object$phcr@method <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("phcr", signature("mpCtrl", "mseCtrl"), function(object, value){
	object$phcr <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("phcr", signature("mpCtrl", "list"), function(object, value){
	object$phcr@args <- value
	object
})
# }}}

# - hcr {{{

#' @rdname mpCtrl-class
#' @aliases hcr hcr-methods
setGeneric("hcr", function(object, ...) standardGeneric("hcr"))

#' @rdname mpCtrl-class
setMethod("hcr", "mpCtrl", function(object) object$hcr)

#' @rdname mpCtrl-class
#' @aliases hcr<- hcr<--methods
setGeneric("hcr<-", function(object, value) standardGeneric("hcr<-"))

#' @rdname mpCtrl-class
setReplaceMethod("hcr", signature("mpCtrl", "function"), function(object, value){
	object$hcr@method <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("hcr", signature("mpCtrl", "mseCtrl"), function(object, value){
	object$hcr <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("hcr", signature("mpCtrl", "list"), function(object, value){
	object$hcr@args <- value
	object
})
# }}}

# - isys {{{

#' @rdname mpCtrl-class
#' @aliases isys isys-methods
setGeneric("isys", function(object, ...) standardGeneric("isys"))

#' @rdname mpCtrl-class
setMethod("isys", "mpCtrl", function(object) object$isys)

#' @rdname mpCtrl-class
#' @aliases isys<- isys<--methods
setGeneric("isys<-", function(object, value) standardGeneric("isys<-"))

#' @rdname mpCtrl-class
setReplaceMethod("isys", signature("mpCtrl", "function"), function(object, value){
	object$isys@method <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("isys", signature("mpCtrl", "mseCtrl"), function(object, value){
	object$isys <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("isys", signature("mpCtrl", "list"), function(object, value){
	object$isys@args <- value
	object
})
# }}}

# - tm {{{

#' @rdname mpCtrl-class
#' @aliases tm tm-methods
setGeneric("tm", function(object, ...) standardGeneric("tm"))

#' @rdname mpCtrl-class
setMethod("tm", "mpCtrl", function(object) object$tm)

#' @rdname mpCtrl-class
#' @aliases tm<- tm<--methods
setGeneric("tm<-", function(object, value) standardGeneric("tm<-"))

#' @rdname mpCtrl-class
setReplaceMethod("tm", signature("mpCtrl", "function"), function(object, value){
	object$tm@method <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("tm", signature("mpCtrl", "mseCtrl"), function(object, value){
	object$tm <- value
	object
})

#' @rdname mpCtrl-class
setReplaceMethod("tm", signature("mpCtrl", "list"), function(object, value){
	object$tm@args <- value
	object
})
# }}}

# }}}

# show {{{

#' @rdname mpCtrl-class
#' @examples
#' mpCtrl(list(
#'   est = mseCtrl(method=perfect.sa),
#'   hcr = mseCtrl(method=hockeystick.hcr, args=list(lim=0,
#'   trigger=41500, target=0.27))))

setMethod("show", signature(object = "mpCtrl"),
  function(object) {

    cat("An object of class 'mpCtrl'\n\n")

    Map(function(mod, modname) {
    
      # module name
      cat(paste("Module: ", modname), "\n")
      
      # method
      cat(paste("  method:", find_original_name(method(mod))), "\n")
      
      # args
      cat(paste("  args:"), "\n")
      
      # args
      if(length(args(mod)) > 0) {
        idx <- unlist(lapply(args(mod), is, "FLArray"))

        # numeric
        if(any(!idx)) {
          nargs <- args(mod)[!idx]
          cat(paste0("     ", paste(paste(names(nargs), nargs, sep=" = "),
            collapse=", "), "."), "\n")
        }

        # FLQuant: dim, year range
        if(any(idx)) {
          qargs <- args(mod)[idx]

          Map(function(arg, argname) {
            cat(paste0("    ", argname, " (", class(arg)  ,"): [",
              paste(dim(arg), collapse=" "), "]"), "\n")
          }, arg=qargs, argname=names(qargs))
        }
      }
    }, mod=object, modname=names(object))

 }) # }}}

# iters {{{

#' @rdname mpCtrl-class
setMethod("iters", signature(object = "mpCtrl"), function(object, i){

	ctrl <- lapply(object, function(x) {
		lst0 <- lapply(x@args, function(y){
			if(is(y, "FLQuant")) FLCore::iter(y, i) else y	
		})
		args(x) <- lst0
		x
	})
	mpCtrl(ctrl)
}) # }}}

# iter {{{

#' @rdname mpCtrl-class
setMethod("iter", signature(obj = "mpCtrl"), function(obj, i){
  ctrl <- lapply(obj, iter, i=i)
  return(mpCtrl(ctrl))
}) # }}}

# exists {{{

#' @rdname mseCtrl-class
setGeneric("exists", useAsDefault = base::exists)
#' @rdname mpCtrl-class
setMethod("exists", "mpCtrl", function(x) length(x) != 0)
# }}}

# accessors {{{

#' @rdname mpCtrl-class
#' @aliases method,mpCtrl-method
setMethod("method", signature("mpCtrl"),
  function(object, element) {
    return(object[[element]]@method)
  })

#' @rdname mpCtrl-class
#' @aliases args,mpCtrl-method
setMethod("args", signature("mpCtrl"),
  function(name) {
    return(lapply(name, slot, "args"))
  })

#' @rdname mpCtrl-class
#' @aliases method<-,mpCtrl-method
setReplaceMethod("method", signature(object="mpCtrl", value="function"),
  function(object, element, value) {
    object[[element]]@method <- value
    return(object)
  })

#' @rdname mpCtrl-class
#' @aliases args<-,mpCtrl-method
setReplaceMethod("args", signature(object="mpCtrl", value="ANY"),
  function(object, element, value) {
    object[[element]]@args <- value
    return(object)
  })

# DEBUG base::args does not have ...
#setMethod("args", signature("mpCtrl"),
#  function(name, element) {
#    return(name[[element]]@args)
#  })
# }}}

# debug & undebug  {{{

#' @rdname debug-mse
#' @details Objects of class mpCtrl contain one or more modules (mseCtrl). The module to
#' debug is specified as a character argument matching its name, e.g.
#' *debug(mpCtrl, "est")*.

setMethod("debug", signature(fun="mpCtrl", text="character"),
  function(fun, text) {
    debug(fun[[text]]@method)
  }
)

#' @rdname debug-mse

setMethod("undebug", signature(fun="mpCtrl", signature="character"),
  function(fun, signature) {
    undebug(fun[[signature]]@method)
  }
)

#' @rdname debug-mse
#' @details Calling *undebug* on an mpCtrl without specifying a module will check for
#' the debugging status of each of them, and undebug if TRUE.

setMethod("undebug", signature(fun="mpCtrl", signature="missing"),
  function(fun) {
    for(i in names(fun)) {
      if(isdebugged(fun[[i]]@method))
        undebug(fun[[i]]@method)
    }
  }
)
# }}}

# setcontrol {{{

#' setcontrol
#' Modify on the fly the arguments on any mpCtrl module
#'
#' DEFINITION
#'
#' @param control An mpCtrl object with the MP modules to modify.
#' @param ... Named arguments, one per module, with the arguments to set.
#' @return The modified mpCtrl object.
#' @examples
#' # Example dataset
#' data(plesim)
#' 
#' # Sets up an mpCtrl using hockeystick(fbar~ssb)
#' ctrl <- mpCtrl(est = mseCtrl(method=perfect.sa),
#'   hcr = mseCtrl(method=hockeystick.hcr, args=list(metric="ssb", trigger=14000, 
#'     output="fbar", target=0.18)))
#' 
#' # Runs mp between 2021 and 2035
#' run <- mp(om, control=ctrl, args=list(iy=2021, fy=2035))
#' 
#' # Alters the value for the 'trigger' HCR argument
#' run02 <- mp(om, control=setcontrol(ctrl, hcr=list(trigger=15000)),
#'   args=list(iy=2021, fy=2035))
#' 
#' # Plots results
#' plot(om, list(T14k=run, T15k=run02))

setcontrol <- function(control, ...) {

  # PARSE options
  dots <- list(...)

  # LOOP over named list (modules) and apply over @args
  for(i in names(dots)) {
      control[[i]]@args[names(dots[[i]])] <- as.list(dots[[i]])
  }

  return(control)
}

# }}}

# [, [[<- {{{

#' @rdname mpCtrl-class
setMethod("[", signature(x="mpCtrl", i="ANY", j="missing", drop="missing"),
  function(x, i) {
    return(mpCtrl(callNextMethod()))
})

#setMethod("[[<-", signature(x="mpCtrl", i="ANY", j="missing", value="mseCtrl"),
#  function(x, i, value) {
#    return(mpCtrl(callNextMethod()))
#  })

# }}}

