# FLom-class.R - DESC
# mse/R/FLom-class.R

# Copyright European Union, 2018
# Author: Ernesto JARDIM (MSC) <ernesto.jardim@msc.org>
#         Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the European Union Public Licence (EUPL) V.1.1.


# FLom {{{

#' A class for an operating model (OM)
#'
#' Lorem ipsum dolor sit amet, consectetur adipiscing elit. Pellentesque eleifend
#' odio ac rutrum luctus. Aenean placerat porttitor commodo. Pellentesque eget porta
#' libero. Pellentesque molestie mi sed orci feugiat, non mollis enim tristique. 
#' Suspendisse eu sapien vitae arcu lobortis ultrices vitae ac velit. Curabitur id 
#' 
#' @name FLom
#' @rdname FLom-class
#' @docType class
#' @aliases FLom-class
#'
#' @slot stock The population and catch history, `FLStock`.
#' @slot sr The stock-recruitment relationship, `FLSR`.
#' @slot refpts The estimated reference points, `FLPar`.
#' @slot fleetBehaviour Dynamics of the fishing fleet to be used in projections, `mseCtrl`.
#' @param object,obj,x An FLom object.
#' @param y An FLom object.
#' @param i Iteration number or name.
#' @param control A fwdControl object with the targets and constraints.
#' @param sr The stock-recruitment relationship, an FLSR object.
#' @param deviances Deviances to apply in the projection.
#' @param maxF Maximum fishing mortality allowed in the projection.
#' @param fishery Fishery index, numeric or name.
#' @param metrics Metrics to compute, as passed to `metrics()`.
#' @param values An FLom object to append.
#' @param after Year after which the values are appended.
#'
#' @section Validity:
#'
#'   \describe{
#'     \item{stock and sr dimensions}{Dimensions 2:6 of the `stock` and `sr` slots must match.}
#'     \item{rec age}{Stock and stock recruitment residuals must use the recruitment age.}
#' }
#' You can inspect the class validity function by using
#'    \code{getValidity(getClassDef('FLom'))}
#'
#' @section Accessors:
#' All slots in the class have accessor and replacement methods defined that
#' allow retrieving and substituting individual slots.
#'
#' The values passed for replacement need to be of the class of that slot.
#' A numeric vector can also be used when replacing FLQuant slots, and the
#' vector will be used to substitute the values in the slot, but not its other
#' attributes.
#'
#' @section Constructor:
#' A construction method exists for this class that can take named arguments for
#' any of its slots. All unspecified slots are then created to match the
#' requirements of the class validity function.
#'
#' @section Methods:
#' Methods exist for various calculations based on values stored in the class:
#'
#' \describe{
#'     \item{METHOD}{Neque porro quisquam est qui dolorem ipsum.}
#' }
#'
#' @author The FLR Team
#' @seealso \link[FLCore]{FLStock}, \link[FLCore]{FLSR}
#' @keywords classes
#'
FLom <- setClass("FLom", 
	representation("FLo",
    stock="FLStock",
		sr="FLSR",
    refpts="FLPar")
)

#' @rdname FLom-class
#' @param ... Further arguments passed to the constructor.
#' @aliases FLom FLom-methods
setGeneric("FLom")

setMethod("initialize", "FLom",
  function(.Object, ..., stock, sr, refpts, fleetBehaviour, projection, name) {

      if (!missing(stock))
        .Object@stock <- stock 
      if (!missing(name))
        .Object@name <- name 
      if (!missing(sr))
        .Object@sr <- sr
      else if(missing(sr) & !missing(stock))
        .Object@sr <- as.FLSR(stock)
      if (!missing(refpts))
        .Object@refpts <- refpts
      if (!missing(fleetBehaviour))
        .Object@fleetBehaviour <- fleetBehaviour
      if (!missing(projection))
        .Object@projection <- projection
      else
        .Object@projection <- mseCtrl(method=fwd.om)
      
      # args
      args <- list(...)

      # HANDLE params and/or model
      if("model" %in% names(args)) {
        model(.Object@sr) <- args[['model']]
        args$model <- NULL
      }

      if("params" %in% names(args)){
        # SUBSET params to those matching model
        if(length(.Object@sr@model) > 0) {
          pars <- dimnames(FLCore:::getFLPar(.Object@sr, .Object@sr@model))[[1]]
        }
        .Object@sr@params <- args[['params']][pars,]
        args$params <- NULL
      }

      # HANDLE deviances
      if("deviances" %in% names(args)) {
        deviances(.Object) <- args[['deviances']]
        args$deviances <- NULL
      }

      # DISPATCH
      .Object <- do.call(callNextMethod, c(list(.Object), args))

      return(.Object)
})

setValidity("FLom",
  function(object) {
    # stk and sr must be compatible
	  sd <- dim(object@stock)
	  rd <- dim(object@sr@residuals)
    if (!all.equal(sd[-1], rd[-1]))
      "Stock and stock recruitment residuals must have the same dimensions."
    else TRUE
	  # recruitment must be the same age
	  sd <- dimnames(object@stock@stock.n)$age[1]
      rd <- dimnames(object@sr@residuals)$age[1]
      if (!all.equal(sd, rd)) "Stock and stock recruitment residuals must use the recruitment age." 
      else TRUE
})
# }}}

# accessors to FLom slots {{{

#' @rdname FLom-class

setMethod("stock", "FLom", function(object) object@stock)

#' @rdname FLom-class

setReplaceMethod("stock", signature("FLom", "FLStock"), function(object, value){
	object@stock <- value
	object
})

#' @rdname FLom-class

setMethod("sr", "FLom", function(object) object@sr)

#' @rdname FLom-class
#' @param value Object to assign in slot

setReplaceMethod("sr", signature("FLom", "FLSR"), function(object, value){
	object@sr <- value
	object
})

#' @rdname FLom-class
setReplaceMethod("sr", signature("FLom", "FLQuant"), function(object, value){

  # CONSTRUCT FLSR: value as params, model=rec~a
  pars <- FLPar(c(value), dimnames=list(params='a', year=dimnames(value)$year,
    iter=dimnames(value)$iter))

  sr(object) <- FLSR(model=rec~a, params=pars)

  return(object)
})

# }}}

# accessors to stock slots {{{

#' @rdname FLom-class
setMethod("catch", signature(object="FLom"),
  function(object) {
    return(catch(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("catch.n", signature(object="FLom"),
  function(object) {
    return(catch.n(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("catch.wt", signature(object="FLom"),
  function(object) {
    return(catch.wt(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("landings", signature(object="FLom"),
  function(object) {
    return(landings(stock(object)))
  }
)

setMethod("landings.n", signature(object="FLom"),
  function(object) {
    return(landings.n(stock(object)))
  }
)

setMethod("landings.wt", signature(object="FLom"),
  function(object) {
    return(landings.wt(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("discards", signature(object="FLom"),
  function(object) {
    return(discards(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("discards.n", signature(object="FLom"),
  function(object) {
    return(discards.n(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("discards.wt", signature(object="FLom"),
  function(object) {
    return(discards.wt(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("m", signature(object="FLom"),
  function(object) {
    return(m(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("m.spwn", signature(object="FLom"),
  function(object) {
    return(m.spwn(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("mat", signature(object="FLom"),
  function(object) {
    return(mat(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("harvest", signature(object="FLom"),
  function(object) {
    return(harvest(stock(object)))
  }
)

setMethod("harvest.spwn", signature(object="FLom"),
  function(object) {
    return(harvest.spwn(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("stock.n", signature(object="FLom"),
  function(object) {
    return(stock.n(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("stock.wt", signature(object="FLom"),
  function(object) {
    return(stock.wt(stock(object)))
  }
)

setMethod("discards.ratio", signature(object="FLom"),
  function(object) {
    return(discards.ratio(stock(object)))
  }
)

# ---

#' @rdname FLom-class
setReplaceMethod("catch", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    catch(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("catch.n", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    catch.n(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("catch.wt", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    catch.wt(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("landings", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    landings(stock(object)) <- value
    return(object)
  }
)

setReplaceMethod("landings.n", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    landings.n(stock(object)) <- value
    return(object)
  }
)

setReplaceMethod("landings.wt", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    landings.wt(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("discards", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    discards(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("discards.n", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    discards.n(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("discards.wt", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    discards.wt(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("m", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    m(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("m.spwn", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    m.spwn(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("mat", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    mat(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("harvest", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    harvest(stock(object)) <- value
    return(object)
  }
)

setReplaceMethod("harvest.spwn", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    harvest.spwn(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("stock.n", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    stock.n(stock(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("stock.wt", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    stock.wt(stock(object)) <- value
    return(object)
  }
)

setReplaceMethod("discards.ratio", signature(object="FLom", value="FLQuant"),
  function(object, value) {
    discards.ratio(stock(object)) <- value
    return(object)
  }
)

# }}}

# accessors to sr slots {{{

setMethod("params", signature(object="FLom"),
  function(object) {
    return(params(sr(object)))
  }
)

setReplaceMethod("params", signature(object="FLom", value="FLPar"),
  function(object, value) {
    params(sr(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setMethod("model", signature(object="FLom"),
  function(object) {
    return(model(sr(object)))
  }
)

#' @rdname FLom-class
setReplaceMethod("model", signature(object="FLom", value="formula"),
  function(object, value) {
    model(sr(object)) <- value
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("model", signature(object="FLom", value="list"),
  function(object, value) {
    model(sr(object)) <- value$model
    return(object)
  }
)

#' @rdname FLom-class
setReplaceMethod("model", signature(object="FLom", value="function"),
  function(object, value) {
    model(sr(object)) <- do.call(value, list())$model
    return(object)
  }
)

# }}}

# ssb, tsb {{{

#' @rdname FLom-class
setMethod("ssb", signature(object="FLom"),
  function(object) {

    return(ssb(stock(object)))
  }
)

#' @rdname FLom-class
setMethod("tsb", signature(object="FLom"),
  function(object) {

    return(tsb(stock(object)))
  }
)
# }}}

# fbar {{{

setMethod("fbar", signature(object="FLom"),
  function(object) {
    return(fbar(stock(object)))
  }
) 
# }}}

# hr {{{

#' @rdname FLom-class
setMethod("hr", signature(object="FLom"),
  function(object) {
    return(hr(stock(object)))
  }
) 
# }}}

# rec {{{

#' @rdname FLom-class
setMethod("rec", signature(object="FLom"),
  function(object) {
    return(rec(stock(object)))
  }
) 
# }}}

# summary {{{

setMethod("summary", signature(object="FLom"),
  function(object) {

		cat("An object of class \"", class(object), "\"\n\n", sep="")
    
    # name
		cat("name:", object@name, "\n")
    
    # stock: dims, ages, years ...
    dms <- dims(stock(object))
    dm <- dim(stock(object))
		cat("stock:\n")
		cat("  dims: ", dms$quant, "\tyear\tunit\tseason\tarea\titer\n", sep="")
    cat("  ", dm, "\n", sep="\t")
    cat("  ages: ", dms$min, " - ", dms$max,
      ifelse(is.na(dms$plusgroup), "", "+"), "\n", sep="")
    cat("  years: ", dms$minyear, " - ", dms$maxyear, "\n", sep="")

    # ... & metrics
    metrics <- c("rec", "ssb", "catch", "fbar")

    for(i in metrics) {
      met <- try(iterMedians(do.call(i, list(object))), silent=TRUE)
      if(is(met, "FLQuant"))
        cat(" ", paste0(i, ":"),
          paste(format(range(met, na.rm=TRUE), trim=TRUE, digits=2),
            collapse=' - '),
          paste0(" (", units(met), ")"),
          "\n")
      else
        cat(" ", paste0(i, ": NA - NA (NA)\n"))
    }

    # sr
    cat("sr: \n")
    
    cat("  model:  ")
    nm <- SRModelName(model(sr(object)))
    if(!is.null(nm)) {
      cat(nm, "\n")
    } else {
      print(model(sr(object)), showEnv=FALSE)
    }
    
    cat("  params: \n")
    cat("  ", dimnames(params(sr(object)))$param, "\n", sep="\t")
    cat("  ", apply(params(sr(object)), 1, median), "\n", sep="\t")

    # refpts
    cat("  refpts: \n")
    cat("  ", dimnames(refpts(object))$param, "\n", sep="\t")
    cat("  ", apply(refpts(object), 1, median), "\n", sep="\t")

    # projection
    cat("projection: \n")
    cat("  method: ")
    cat(find_original_name(method(projection(object))), "\n")

    # fleetBehaviour

  }
)
# }}}

# dims {{{
#' @rdname FLom-class
setMethod("dims", signature(obj="FLom"),
  function(obj) {
    dims(stock(obj))
  }
) # }}}

# dimnames {{{
#' @rdname FLom-class
setMethod("dimnames", signature(x="FLom"),
  function(x) {
    dimnames(stock(x))
  }
) # }}}

# window {{{
setMethod("window", signature(x="FLom"),
  function(x, ...) {

    x@stock <- window(x@stock, ...)

    return(x)
  })
# }}}

# fwdWindow {{{

setMethod("fwdWindow", signature(x="FLom", y="missing"),
  function(x, end=dims(x)$maxyear, nsq=3, deviances=NULL, ...) {
    
    stock(x) <- fwdWindow(stock(x), end=end, nsq=nsq, ...)

    sr(x) <- window(sr(x), end=end)

    if(!is.null(deviances))
      deviances(x) <- deviances

    return(x)

  }
) # }}}

# fwd {{{

#' @rdname FLom-class

setMethod("fwd", signature(object="FLom", fishery="missing", control="fwdControl"),
  function(object, control, sr=object@sr, deviances=NULL,
    maxF=4, ...) {

    # HACK for default deviances
    if(is.null(deviances))
      deviances <- deviances(object)

    stock(object) <- fwd(stock(object), sr=sr, control=control,
      maxF=maxF, deviances=deviances, ...)

    return(object)
  })

#' @rdname FLom-class
setMethod("fwd", signature(object="FLom", fishery="ANY", control="missing"),
  function(object, fishery=NULL, sr=object@sr, deviances=NULL,
    maxF=4, ...) {

    # HACK for default deviances
    if(is.null(deviances))
      deviances <- deviances(object)
    
    stock(object) <- fwd(stock(object), sr=sr, maxF=maxF,
      deviances=deviances, ...)

    return(object)
  })

# }}}

# iter {{{

#' @rdname FLom-class
setMethod("iter", signature(obj="FLom"),
  function(obj, i) {

    # stock
    stock(obj) <- iter(stock(obj), i)
    
    # refpts
    refpts(obj) <- iter(refpts(obj), i)

    # sr
    sr(obj) <- iter(sr(obj), i)

    # fleeBehaviour

    # projection

    return(obj)
  }
) # }}}

# combine {{{

#' @rdname FLom-class
#' @examples
#' data(plesim)
#' comb <- combine(iter(om, 1:50), iter(om, 51:100))
#' all.equal(om, comb)

setMethod("combine", signature(x = "FLom", y = "FLom"),
  function(x, y, ...){

  args <- c(list(x, y), list(...))

	if(length(args) > 2) {

		return(combine(combine(x, y), ...))
	
  } else {

    stock(x) <- combine(stock(x), stock(y))
    sr(x) <- combine(sr(x), sr(y))
    refpts(x) <- combine(refpts(x), refpts(y))

    return(x)
	}
})
# }}}

# metrics {{{

#' @rdname FLom-class
setMethod("metrics", signature(object="FLom", metrics="missing"),
  function(object) {

    # CALL on stock
    res <- FLQuants(metrics(stock(object), metrics=list(R=rec, SB=ssb, B=tsb,
      C=catch, L=landings, D=discards, F=fbar, HR=hr)))
    
    # MERGE units
    res[1:6] <- lapply(res[1:6], unitSums)

    res[["HR"]] <- unitMeans(res[["HR"]])
    
    if("F" %in% names(res))
      res[["F"]] <- unitMeans(res[["F"]])

    return(res)
})

#' @rdname FLom-class
setMethod("metrics", signature(object="FLom", metrics="NULL"),
  function(object, metrics) {
    metrics(object)
})

#' @rdname FLom-class
setMethod("metrics", signature(object="FLom", metrics="list"),
  function(object, metrics) {

    # SPLIT formula (e.g. SBMSY=~ssb/SBMSY) from function/character elements
    isform <- unlist(lapply(metrics, is, "formula"))

    res <- vector(mode="list", length=length(metrics))
    names(res) <- names(metrics)

    # DELEGATE non-formula elements to FLStock method
    if(any(!isform))
      res[!isform] <- metrics(stock(object), metrics[!isform])

    # PARSE formula elements, referencing metric functions and/or refpts
    if(any(isform)) {

      rp <- refpts(object)
      rpnames <- dimnames(rp)$params

      res[isform] <- lapply(metrics[isform], function(x) {

        expr <- x[[length(x)]]
        vars <- all.vars(expr)

        # IDENTIFY refpts vs. metric function names
        isrp <- vars %in% rpnames
        funs <- vars[!isrp]

        # CALL metric functions on stock(object)
        mets <- setNames(lapply(funs, function(f) do.call(f,
          list(stock(object)))), funs)

        # SUBSET refpts, as FLPar, to KEEP units and iter matching
        refs <- setNames(lapply(vars[isrp], function(v) rp[v]), vars[isrp])

        eval(expr, c(mets, refs))
      })
    }

    return(FLQuants(res))
})
# }}}

# propagate {{{
setMethod("propagate", signature(object="FLom"),
	function(object, iter, fill.iter=TRUE) {

    stock(object) <- propagate(stock(object), iter=iter, fill.iter=fill.iter)
    sr(object) <- propagate(sr(object), iter=iter, fill.iter=fill.iter)

    return(object)
  }
) # }}}

# dim {{{
#' @rdname FLom-class
setMethod("dim", signature(x="FLom"),
  function(x) {
    return(dim(stock(x)))
  }
) # }}}

# deviances {{{

#' @rdname FLom-class
setMethod("deviances", signature(object="FLom"),
  function(object) {
    return(residuals(sr(object)))
  })

#' @rdname FLom-class
setReplaceMethod("deviances", signature(object="FLom", value="FLQuant"),
  function(object, value) {

    dms <- dims(object)

    residuals(sr(object)) <- append(window(residuals(sr(object)),
      start=dms$minyear, end=dims(value)$minyear - 1), value)

    return(object)
  })
# }}}

# append  {{{
#' @rdname FLom-class
setMethod("append", signature(x="FLom", values="FLom"),
  function(x, values, after=dims(values)$minyear) {

    stock(x) <- append(stock(x), stock(values), after=after)

    return(x)
  }
)
# }}}
