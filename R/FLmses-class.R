# FLmses-class.R - DESC
# mse/R/FLmses-class.R

# Copyright Iago MOSQUEIRA (WMR), 2022
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


# FLmses CLASS {{{
#' A class for the results of multiple MSE runs
#'
#' Holds a list of FLmse objects, one per run, together with the performance
#' metrics of each run.
#'
#' @name FLmses
#' @rdname FLmses-class
#' @docType class
#' @param statistics Statistics to compute, as passed to `performance()`.
#' @param years Years to compute over, as passed to `performance()`.
#' @param metrics Metrics to compute, as passed to `performance()`.
#' @param object,x An FLmses object. For the constructor, an FLmse or FLo object, or a list of them.
#' @param i Index of the run to extract, numeric or name.
#' @param drop Logical, passed to `[`. Defaults to `FALSE`.
#' @param name Name of the run.
#' @param value An FLmse object to assign.
#' @aliases FLmses-class
#'
#' @slot performance Performance metrics of each run, `data.table`.
#' @keywords classes
setClass("FLmses",
  representation("FLlst", performance="data.table"))

# }}}

# FLmses() {{{

#' Create an FLmses object
#'
#' Constructor for FLmses objects, from FLmse objects or a list of them, with
#' an optional table of performance metrics.
#'
#' @param performance A data.frame with the performance metrics of each run.
#' @param ... Further FLmse objects, when `object` is missing.
#'
#' @return An FLmses object.
#' @rdname FLmses-class
#' @aliases FLmses
setGeneric("FLmses", function(object, performance, ...)
  standardGeneric("FLmses"))

#' @rdname FLmses-class
setMethod("FLmses", signature(object="missing", performance="missing"),
  function(...) {
    args <- list(...)
    FLmses(FLlst(args))
  }
)

#' @rdname FLmses-class
setMethod("FLmses", signature(object="FLmse", performance="ANY"),
  function(object, performance, ...) {

    args <- c(object, list(...))

    return(FLmses(args, performance=.standardizeDT(data.table(performance))))

  }
)

#' @rdname FLmses-class
setMethod("FLmses", signature(object="FLo", performance="ANY"),
  function(object, performance, ...) {

    args <- c(object, list(...))

    args <- lapply(args, function(x) FLmses(om=x))

    return(FLmses(args, performance=.standardizeDT(data.table(performance))))

  }
)

#' @rdname FLmses-class
setMethod("FLmses", signature(object="list", performance="data.frame"),
  function(object, performance) {

    res <- FLmses(object)
    performance(res) <- .standardizeDT(data.table(performance))

    return(res)
  }
)

#' @rdname FLmses-class
setMethod("FLmses", signature(object="list", performance="missing"),
 function(object, statistics="missing", years="missing", metrics="missing",
   ...) {

    # COMPUTE performance IF statistics
    if(!missing(statistics)) {
      # AND for years
      if(!missing(years)) {
        perf <- performance(object, statistics=statistics, years=years,
          metrics=metrics, ...)
      } else {
        perf <- performance(object, statistics=statistics,
          metrics=metrics, ...)
      }
    } else {

      # CHECK performance tables
      perf <- lapply(object, attr, 'performance')

      # CHECK for duplicated mp names
      mps <- unlist(Map(function(d, nm)
        if("mp" %in% names(d))
          unique(as.character(d$mp))
        else nm, d=perf, nm=names(perf)))

      if(anyDuplicated(mps))
        stop("Same mp in more than one run: ",
          paste(unique(mps[duplicated(mps)]), collapse=", "))

      # IF all elements have 'performance' attr
      if(!any(unlist(lapply(perf, is.null)))) {

       # MERGE keeping mp col if present
       perf <- rbindlist(Map(function(d, nm) {

        # copy() so := does not change the caller's table
         d <- copy(as.data.table(d))
       
         if(!"mp" %in% names(d))
           d[is.na(mp) | mp == "", mp := nm]

         return(d)
        }, perf, names(perf)), fill=TRUE)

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

#' @rdname FLmses-class
setMethod("c", "FLmses",
  function(x, ...) {

    # PARSE args
    args <- list(...)

    # CHECK all args are FLmses
    if(!all(vapply(args, is, logical(1), "FLmses")))
      stop("All arguments to c() must be FLmses objects", call.=FALSE)

    # ASSEMBLE performance table from args, skipping empty tables
    perfs <- Filter(function(dt) nrow(dt) > 0,
      c(list(x@performance), lapply(args, function(a) a@performance)))

    # STOP if an mp repeats across sets, or an mp and label pair when every
    # table has a label column
    keys <- if(all(vapply(perfs, function(dt) "label" %in% colnames(dt),
      logical(1)))) c("mp", "label") else "mp"

    mpkeys <- rbindlist(lapply(perfs,
      function(dt) unique(dt[, keys, with=FALSE])))

    if(anyDuplicated(mpkeys) > 0)
      stop("Repeated mp and label columns in performance across sets")

    # MERGE performance tables
    perf <- rbindlist(perfs, fill=TRUE)

    # MERGE objects into list, keeping names
    groups <- c(list(x), args)
    items <- list()
    nms <- character()

    for(g in groups) {
      items <- c(items, lapply(seq_along(g), function(j) g[[j]]))
      nms <- c(nms, if(is.null(names(g))) rep("", length(g)) else names(g))
    }
    names(items) <- nms

    # ASSEMBLE FLmses object
    res <- FLmses(items, performance=perf)

    return(res)

})
# }}}

# $<- {{{
#' @rdname FLmses-class
setReplaceMethod("$", signature(x="FLmses", value="FLmse"),
	function(x, name, value) {
    
    x[[as.character(name)]] <- value

    return(x)
  }
)
# }}}

# [, [[ {{{

#' @rdname FLmses-class
setMethod("[", signature(x="FLmses", i="ANY", j="missing", drop="ANY"),
  function(x, i, drop=FALSE) {

    # GET original names
    nms <- names(x)
    
    # GET 
    if(is.numeric(i)) {
      i <- nms[i]
    }

    # SUBSET in list, need to unclass
    x@.Data <- unclass(x)[i]
    names(x) <- i

    # Subset performance data.table
    if(nrow(performance(x)) > 0) {

      perf <- performance(x)
    
      # MATCH performance$label to seq(x)
      if(all(i %in% perf$label)) {
        performance(x) <- perf[perf$label %in% i, ]
      # OR mp
      } else if(all(i %in% perf$mp)) {
        performance(x) <- perf[perf$mp %in% i, ]
      # OR by name
      } else {
        performance(x) <- perf[mp %in% unique(mp)[match(i, nms)]]
      }
    }
    return(x)
  }
)

# }}}

# tracking {{{
#' @rdname FLmses-class
setMethod("tracking", signature(object="FLmses"),
  function(object, ...) {

    # GET mp (and label, if any) of each FLmse
    ids <- .runIds(object)

    # COMBINE tracking from each FLmse, keyed by mp
    track <- rbindlist(setNames(lapply(object@.Data, tracking),
      nm=ids$mp), idcol="mp")

    # ADD the other identifiers (om, label) of each mp
    for(col in setdiff(colnames(ids), "mp"))
      track[, (col) := ids[[col]][match(mp, ids$mp)]]

    # SET column order
    setcolorder(track, intersect(c("om", "biol", "mp", "year", "metric",
      "iter", "data", "label"), names(track)))

    return(track[])
  }
)

# GET mp and label, if available, of each FLmse.
.runIds <- function(object) {

  # GET names and data.table
  nms <- names(object)
  perf <- slot(object, "performance")

  # IF perf empty or no mp col
  if(nrow(perf) == 0 || !"mp" %in% colnames(perf))
    return(data.table(mp=nms))

  # SELECt columns
  cols <- intersect(c("om", "mp", "label"), colnames(perf))
  ids <- unique(perf[, cols, with=FALSE])
  ids[, (cols) := lapply(.SD, as.character), .SDcols=cols]

  if("label" %in% cols && all(nms %in% ids$label))
    return(ids[match(nms, ids$label)])

  if(nrow(ids) == length(nms))
    return(ids)

  data.table(mp=nms)
}
# }}}

# compare {{{

setMethod("compare", signature(result = "FLmses", target = "FLmses"),
  function(result, target) {
 
  res <- Map(function(result, target) {
    slot(result, "tracking") <- slot(result, "tracking")[!metric %in% c("pid", "time")]
    slot(target, "tracking") <- slot(target, "tracking")[!metric %in% c("pid", "time")]
    all.equal(result, target)
    }, result=result, target=target)

  all(unlist(res))
})


# }}}
