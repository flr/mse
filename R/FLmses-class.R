# FLmses-class.R - DESC
# mse/R/FLmses-class.R

# Copyright Iago MOSQUEIRA (WMR), 2022
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


# FLmses CLASS {{{
setClass("FLmses",
  representation("FLlst", performance="data.table"))

# }}}

# FLmses() {{{

setGeneric("FLmses", function(object, performance, ...)
  standardGeneric("FLmses"))

setMethod("FLmses", signature(object="missing", performance="missing"),
  function(...) {
    args <- list(...)
    FLmses(FLlst(args))
  }
)

setMethod("FLmses", signature(object="FLmse", performance="ANY"),
  function(object, performance, ...) {

    args <- c(object, list(...))

    return(FLmses(args, performance=.standardizeDT(data.table(performance))))

  }
)

setMethod("FLmses", signature(object="FLo", performance="ANY"),
  function(object, performance, ...) {

    args <- c(object, list(...))

    args <- lapply(args, function(x) FLmses(om=x))

    return(FLmses(args, performance=.standardizeDT(data.table(performance))))

  }
)

setMethod("FLmses", signature(object="list", performance="data.frame"),
  function(object, performance) {

    res <- FLmses(object)
    performance(res) <- .standardizeDT(data.table(performance))

    return(res)
  }
)

setMethod("FLmses", signature(object="list", performance="missing"),
 function(object, statistics="missing", years="missing", metrics="missing",
          type="NA", ...) {

    # COMPUTE performance IF statistics
    if(!missing(statistics)) {
      # AND for years
      if(!missing(years)) {
        perf <- performance(object, statistics=statistics, years=years,
          metrics=metrics, type=type, ...)
      } else {
        perf <- performance(object, statistics=statistics,
          metrics=metrics, type=type, ...)
      }
    } else {

      # CHECK performance tables
      perf <- lapply(object, attr, 'performance')

      # IF all elements have 'performance' attr
      if(!any(unlist(lapply(perf, is.null)))) {

        perf <- rbindlist(perf, idcol="mp")

        # EMPTY individual tables
        object <- lapply(object, function(x) {
          attr(x, "performance") <- NULL
          return(x)
        })
      } else {
        perf <- data.table()
      }
    }
    
    res <- new("FLmses", .Data=object, performance=perf,
      names=names(object))

    return(res)
  }
)
# }}}

# c(FLmses) {{{

setMethod("c", "FLmses",
  function(x, ...) {

    # PARSE args
    args <- list(...)

    # ASSEMBLE performance table from args
    perf <- rbindlist(c(list(x@performance), lapply(args, slot, 'performance')))

    # MERGE objects into list
    res <- c(unclass(x), Reduce('c', args))

    # ASSEMBLE FLmses object
    res <- FLmses(res, performance=perf)

    return(res)

})
# }}}

# $<- {{{
setReplaceMethod("$", signature(x="FLmses", value="FLmse"),
	function(x, name, value) {
    
    x[[as.character(name)]] <- value

    return(x)
  }
)
# }}}

# [, [[ {{{

setMethod("[", signature(x="FLmses", i="ANY", j="missing", drop="ANY"),
  function(x, i, drop=FALSE) {

    # GET 
    if(is.numeric(i)) {
      i <- names(x)[i]
    }
    
    # SUBSET in list, need to unclass
    x@.Data <- unclass(x)[i]
    
    if(nrow(performance(x)) > 0) {
      # Subset performance data.table - avoid name conflicts with future::run
      perf <- performance(x)
      performance(x) <- perf[perf$run %in% i, ]
    }

    return(x)
  }
)

# }}}

# tracking {{{
setMethod("tracking", signature(object="FLmses"),
  function(object, ...) {
    
    # COMBINE tracking from each FLmse
    track <- rbindlist(setNames(lapply(object@.Data, tracking),
      nm=names(object)), idcol="run")
    
    return(track)
  }
)
# }}}
