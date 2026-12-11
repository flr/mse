# FLombf-class.R - DESC
# mse/R/FLombf-class.R

# Copyright Iago MOSQUEIRA (WMR), 2020
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


# CLASS FLombf {{{

#' A class for an operating model (OM) with biological and fishery components
#'
#' An operating model with one or more biological stocks (`biols`) and
#' fisheries (`fisheries`), each linked through the FCB array.
#'
#' @name FLombf
#' @rdname FLombf-class
#' @docType class
#' @aliases FLombf-class
#'
#' @slot biols The biological stocks, `FLBiols`.
#' @slot fisheries The fisheries exploiting the stocks, `FLFisheries`.
#' @slot refpts The reference points of each stock, `FLPars`.
#' @slot FCB Array linking fisheries, catch and biological stocks.
#' @param stock An FLombf object.
#' @param biol Name or index of the biological stock.
#' @param by Output by `"catch"` or `"fishery"`.
#' @param sel Selectivity or selection values.
#' @param object,obj,x An FLombf object. For `append`, `x` is used up to year `after`.
#' @param control A fwdControl object with the targets and constraints.
#' @param deviances Deviances to apply in the projection.
#' @param window Logical. Should the object be trimmed to the years of the projection?
#' @param i,j,k,l,m,n Indices of the dimensions to subset.
#' @param drop Logical, passed to `[`.
#' @param metrics Metrics to compute, as passed to `metrics()`.
#' @param named Logical. Should the output be named by biological stock?
#' @param names Names of the output elements.
#' @param full Logical. Should the full stock be returned?
#' @param byfishery Logical. Should the output be split by fishery?
#' @param value Object to assign in the slot.
#' @keywords classes
FLombf <- setClass("FLombf", 
	representation("FLo",
    biols="FLBiols",
    fisheries="FLFisheries",
		refpts="FLPars",
    FCB="array")
) 

#' @rdname FLombf-class
#' @param ... Further arguments passed to the constructor.
#' @aliases FLombf FLombf-methods
setGeneric("FLombf")

setMethod("initialize", "FLombf",
  function(.Object, ..., biols, fisheries, name, refpts, fleetBehaviour,
    projection, FCB) {

      if (!missing(name))
        .Object@name <- name
      if (!missing(biols)) 
        .Object@biols <- biols
      if (!missing(fisheries)) 
        .Object@fisheries <- fisheries
      if (!missing(refpts)) 
        .Object@refpts <- refpts
      if (!missing(fleetBehaviour)) 
        .Object@fleetBehaviour <- fleetBehaviour
      if (!missing(projection))
        .Object@projection <- projection
      else
        .Object@projection <- mseCtrl(method=fwd.om)
      if(missing(FCB))
        .Object@FCB <- FLFishery::FCB(fcb2int(guessfcb(biols, fisheries),
          biols, fisheries))
      else
        .Object@FCB <- FCB
      
      .Object <- callNextMethod(.Object, ...)

      return(.Object)
})
  
setValidity("FLombf",
  function(object) {

    # CHECK FCB
    # unique(F) = length(fisheries)
    # C matches Cs per F
    # unique(B) = length(biols)

  # EXTRACT dims
  dis <- c("min", "max", "minyear", "maxyear", "unit", "season",
    "area", "iter")

  bdims <- rbindlist(lapply(biols(object), function(x)
    as.data.table((dims(x)[dis]))
  ), idcol="biol")

  fdims <- rbindlist(lapply(fisheries(object), function(x)
    as.data.table((dims(x)[dis]))
  ), idcol="fishery")

  cdims <- rbindlist(lapply(fisheries(object), function(f)
    rbindlist(lapply(f, function(c) as.data.table(dims(c)[dis])),
      idcol="catch")), idcol="fishery")

  odims <- rbindlist(list(bdims, fdims, cdims), fill=TRUE)

  # CHECK all years match
  if(max(c(length(unique(odims$minyear)), length(unique(odims$maxyear)))) > 1)
    return("'year' dimension does not match on different slots")

  # CHECK iters match
  if(length(unique(odims$iter)) > 1)
    return("'iter' dimension does not match on different slots")

  for (i in unique(odims$biol)[!is.na(unique(odims$biol))])
    if(any(unlist(odims[catch == i, .(max)]) > c(odims[biol == i, .(max)])))
      return("'age' dimensions in biol ", i, " and its catches do not match")
    if(any(unlist(odims[catch == i, .(min)]) < c(odims[biol == i, .(min)])))
      return("'age' dimensions in biol ", i, " and its catches do not match")

  return(TRUE)
})

# }}}

# accessors: biols, fisheries, refpts, sr, FCB {{{

#' @rdname FLombf-class
#' @aliases biol
setGeneric("biol", function(object, ...) standardGeneric("biol"))

#' @rdname FLombf-class
setMethod("biol", signature(object="FLombf"),
  function(object, stock="missing") {

    if (!missing(stock))
      return(object@biols[[stock]])
    else if(length(object@biols) == 1)
      return(object@biols[[1]])
    else
      stop("FLombf object contains more than one biol, but none was selected.")
  })

#' @rdname FLombf-class
#' @aliases biol<-
setGeneric("biol<-", function(object, ..., value) standardGeneric("biol<-"))

#' @rdname FLombf-class
setReplaceMethod("biol", signature(object="FLombf", value="FLBiol"),
  function(object, stock="missing", value) {

    if (!missing(stock)) {
      object@biols[[stock]] <- value
      return(object)
    } else if(length(object@biols) == 1) {
      object@biols[[1]] <- value
      return(object)
    } else
      stop("FLombf object contains more than one biol, but none was selected.")
  })

#' @rdname FLombf-class
#' @aliases biols
setGeneric("biols", function(object, ...) standardGeneric("biols"))

#' @rdname FLombf-class
setMethod("biols", signature(object="FLombf"),
  function(object, stock="missing") {
    return(object@biols)
  })

#' @rdname FLombf-class
#' @aliases biols<-
setGeneric("biols<-", function(object, value) standardGeneric("biols<-"))

#' @rdname FLombf-class
setReplaceMethod("biols", signature(object="FLombf", value="list"),
  function(object, value) {
    object@biols <- FLBiols(value)
    return(object)
  })

#' @rdname FLombf-class
#' @aliases fisheries
setGeneric("fisheries", function(object, ...) standardGeneric("fisheries"))

#' @rdname FLombf-class
setMethod("fisheries", signature(object="FLombf"),
  function(object) {
    return(object@fisheries)
  })

#' @rdname FLombf-class
#' @aliases fisheries<-
setGeneric("fisheries<-", function(object, value) standardGeneric("fisheries<-"))

#' @rdname FLombf-class
setReplaceMethod("fisheries", signature(object="FLombf", value="list"),
  function(object, value) {
    object@fisheries <- FLFisheries(value)
    return(object)
  })

#' @rdname FLombf-class
setMethod("refpts", signature(object="FLombf"),
  function(object, biol="missing") {
    if(missing(biol))
      if(length(object@refpts) == 1)
        return(object@refpts[[1]])
      else
        return(object@refpts)
    else
      return(object@refpts[[biol]])
  })

setGeneric("refpts<-", function(object, ..., value) standardGeneric("refpts<-"))

#' @rdname FLombf-class
setReplaceMethod("refpts", signature(object="FLombf", value="FLPars"),
  function(object, value) {
    object@refpts <- value
    return(object)
  })

#' @rdname FLombf-class
setReplaceMethod("refpts", signature(object="FLombf", value="FLPar"),
  function(object, biol="missing", value) {
    
    if(length(object@refpts) == 1)
      object@refpts[1] <- FLPars(value)
    else if(missing(biol))
      stop("Object contains more than one refpts FLPar, but no element selected")
    else
      object@refpts[[biol]] <- value
    return(object)
  }) 

#' @rdname FLombf-class
setMethod("FCB", signature(object="FLombf"),
  function(object) {
    return(object@FCB)
})

#' @rdname FLombf-class
setReplaceMethod("FCB", signature(object="FLombf"),
  function(object, value) {
    object@FCB <- value
    return(object)
})
# }}}

# accessors: biols slots {{{

.get_biolslotFLombf <- function(object, slot, biol) {
  
  # IF no biol, return FLQuants
  if(is.null(biol))
    return(lapply(biols(object), slot))

  # IF length(biol) == 1
  if(length(biol) == 1)
    return(do.call(slot, list(biols(object)[[biol]])))

  # IF length(biol) > 1, return FLQuants
  return(lapply(biols(object)[biol], slot))
}

# n
#' @rdname FLombf-class
setMethod("n", signature(object="FLombf"),
  function(object, biol=NULL) {
    .get_biolslotFLombf(object, "n", biol=biol)
  }
)

# m
#' @rdname FLombf-class
setMethod("m", signature(object="FLombf"),
  function(object, biol="missing") {
    .get_biolslotFLombf(object, "m", biol)
  }
)

# wt
#' @rdname FLombf-class
setMethod("wt", signature(object="FLombf"),
  function(object, biol="missing") {
    .get_biolslotFLombf(object, "wt", biol)
  }
)

# mat
#' @rdname FLombf-class
setMethod("mat", signature(object="FLombf"),
  function(object, biol="missing") {
    .get_biolslotFLombf(object, "mat", biol)
  }
)

# fec
#' @rdname FLombf-class
setMethod("fec", signature(object="FLombf"),
  function(object, biol="missing") {
    .get_biolslotFLombf(object, "fec", biol)
  }
)

# rec
setMethod("rec", signature(object="FLombf"),
  function(object, biol="missing") {
    .get_biolslotFLombf(object, "rec", biol)
  }
)

# rec.obs
setMethod("rec.obs", signature(object="FLombf"),
  function(object, biol="missing") {
    .get_biolslotFLombf(object, "rec.obs", biol)
  }
)

# sr
setMethod("sr", signature(object="FLombf"),
  function(object, biol="missing") {
    .get_biolslotFLombf(object, "sr", biol)
  }
)
# }}}

# catch, landings, discards {{{

#' @rdname FLombf-class
setMethod("catch", signature(object="FLombf"),
  function(object, by="catch") {
    return(catch(fisheries(object), by=by))
  }
)

#' @rdname FLombf-class
setMethod("landings", signature(object="FLombf"),
  function(object, by="catch") {
    return(landings(fisheries(object), by=by))
  }
)

#' @rdname FLombf-class
setMethod("discards", signature(object="FLombf"),
  function(object, by="catch") {
    return(discards(fisheries(object), by=by))
  }
)
# }}}

# ssb, tsb {{{

#' @rdname FLombf-class
setMethod("ssb", signature(object="FLombf"),
  function(object, biol=NULL) {

    return(FLQuants(Map(ssb, object=biols(object),
      harvest=harvest(object))))

    if(length(biols(object)) == 1)
      return(ssb(biol(object), harvest=harvest(object)))
    else
      return(FLQuants(Map(ssb, object=biols(object),
        harvest=harvest(object))))
  }
)

#' @rdname FLombf-class
setMethod("tsb", signature(object="FLombf"),
  function(object, biol=NULL) {

    res <- FLQuants(mapply(tsb, biols(object),
      f=harvest(object), SIMPLIFY=FALSE))
    
    return(res)
  }
)

setMethod("tb", signature(object="FLombf"),
  function(object, biol=NULL) {

    res <- FLQuants(mapply(tb, biols(object),
      f=harvest(object), SIMPLIFY=FALSE))
    
    return(res)
  }
)

# }}}

# vb {{{

#' @rdname FLombf-class
setMethod("vb", signature(x = "FLombf"),
  function(x, ...) {

    fcb  <- FCB(x)
    bios <- biols(x)
    fish <- fisheries(x)

    # unique biol indices in FCB
    biol_ids <- unique(fcb[, "B"])

    out <- lapply(biol_ids, function(b) {

      bio <- bios[[b]]
      n   <- n(bio)
      wt  <- wt(bio)

      # all fishery/catch rows that work on this biol
      rows <- fcb[fcb[, "B"] == b, , drop = FALSE]

      # sum sel*F across fisheries/catches for this biol
      fsel <- Reduce("+", lapply(seq_len(nrow(rows)), function(i) {
        f <- rows[i, "F"]
        c <- rows[i, "C"]
        catch.sel(fish[[f]][[c]])
      }))

      # vb = sum_age( sel * F * N * Wt )  -- vulnerable biomass
      quantSums(fsel * n * wt)
    })

    names(out) <- names(bios)[biol_ids]
    FLQuants(out)
  }
)

# }}}

# rec {{{

#' @rdname FLombf-class
setMethod("rec", signature(object="FLombf"),
  function(object, biol=NULL) {
    
    res <- FLQuants(lapply(biols(object), rec))

    return(res)
  }
)


# }}}

# harvest, partialF, computeHarvest {{{

#' @rdname FLombf-class
setMethod("harvest", signature(object="FLombf", catch="missing"),
  function(object, biol=seq(biols(object))) {

    # GET partial Fs by biol - fishery
    res <- FLQuants(harvest(biols(object)[biol], fisheries(object)))
    return(res)
  }
)

setMethod("partialF", signature(object="FLombf", fisheries="missing"),
  function(object, biol=seq(biols(object))) {
    
    res <- partialF(biols(object), fisheries=fisheries(object),
      biol=biol, fcb=FCB(object))

      return(res)
  }
)

setMethod("computeHarvest", signature(object="FLombf", catch="missing"),
  function(object) {
    
    # FIND empty years
    sumna <- lapply(biols(object), function(x)
      c(apply(n(x), c(2), function(y) sum(is.na(y)))) == 0)

    # EXTRACT n, m and catch
    ns <- lapply(biols(object), n)
    ms <- lapply(biols(object), m)
    can <- catch.n(fisheries(object))

    fcb <- FCB(object)

    # APPLY over biols
    res <- lapply(setNames(seq(ns), nm=names(biols(object))), function(b) {
      
      # GET n and m
      nb <- n(biols(object)[[b]])[,sumna[[b]]]
      mb <- m(biols(object)[[b]])[,sumna[[b]]]

      # SUBSET fcb for biol
      idx <- fcb[fcb[, "B"] == b,, drop=FALSE]
      
      # GET FLCatches for biol
      can <- mapply(function(x, y) catch.n(x[[y]])[,sumna[[b]]],
        x=fisheries(object)[idx[, "F"]], y=idx[,"C"], SIMPLIFY=FALSE)

      window(harvest(nb, Reduce("+", can), mb), end=dims(ns[[1]])$maxyear)
      }
    )
    
   return(res)
  }
) 

# }}}

# fbar {{{

setMethod("fbar", signature(object="FLombf"),
  function(object, minfbar="missing", maxfbar="missing", biol=NULL) {

    har <- harvest(object)

    range <- lapply(biols(object), function(x) range(x)[c("min", "max")])

    if(!missing(minfbar)) {
      for(i in seq(range))
        range[[i]]["min"] <- rep(minfbar, i)[i]
    }
    
    if(!missing(maxfbar)) {
      for(i in seq(range))
        range[[i]]["max"] <- rep(maxfbar, i)[i]
    }

    res <- FLQuants(Map(function(x, y) quantMeans(x[ac(seq(y[1], y[2])),]),
      x=har, y=range))

    if(!is.null(biol))
      if(length(biol) == 1)
        return(res[[biol]])
      else
        return(res[biol])

    return(res)
  }
) # }}}

# hr {{{

#' Compute partial harvest rates by fishery
#'
#' @title hr
#' @description
#' Compute partial harvest-rate estimates for each fishery in a FLombf operating
#' model objecta. For each fishery the function calculates the ratio:
#'   catch (by fishery) / sum(S_f * N * W)
#' where S_f is the fishery selectivity (catch.sel), N is numbers-at-age and
#' W are weights at age in the population.
#' The resulting object(s) are given units 'hr'.
#'
#' @param om An operating model object (typically an \code{FLombf} or other
#'   object for which \code{fisheries(om)} and \code{biol(om)} are defined).
#' @return A list of FLQuant-like objects (one per fishery) containing the
#'   partial harvest rate with units set to 'hr'.
#' @details The function sums catches across sexes/other dimensions using
#'   \code{unitSums} and similarly aggregates the product of numbers, weights
#'   and selection pattern. The returned values are per-iteration and per-unit
#'   as produced by the underlying FL* methods.

partialHR <- function(om) {

  # LOOP over biols
  res <- lapply(setNames(seq(biols(om)), nm=names(biols(om))), function(x) {

    # COMPUTE C_f / sum(S_f * N * W) for f taking a biol (FCB)
    lapply(catch(fisheries(om))[FCB(om)[,'B'] == x] /

    lapply(fisheries(om)[FCB(om)[,'B'] == x], function(y)
        unitSums(quantSums(catch.sel(y[[1]]) * n(biols(om)[[x]]) *
           wt(biols(om)[[x]])))), setunits, 'hr')
  })
  return(res)
}

.CbyBF <- function(om) {

  # LOOP over biols
  res <- lapply(setNames(seq(biols(om)), nm=names(biols(om))), function(x) {

    # COMPUTE C_f / sum(S_f * N * W) for f taking a biol (FCB)
    catch(fisheries(om))[FCB(om)[,'B'] == x]
  })
  return(res)
}

#' hr method for FLombf
#'
#' @rdname hr
#' @description
#' S4 method for \code{hr(object)} when \code{object} is an \code{FLombf}.
#' The method sums partial harvest-rate contributions across fisheries to
#' produce a total harvest-rate estimate.
#'
#' @param object An \code{FLombf} object.
#' @return An FLQuant (or aggregated FLQuant) that is the sum of the partial
#'   harvest rates across fisheries.
setMethod("hr", signature(object="FLombf"), 
  function(object) {

  res <- lapply(setNames(seq(biols(object)), nm = names(biols(object))),

    function(x) {
    
    fcb_x <- FCB(object)[FCB(object)[,'B'] == x, , drop = FALSE]
    
    # Total catch across fisheries taking this biol
    total_catch <- Reduce('+',
      catch(fisheries(object))[fcb_x[,'F']])  # sum C_f
    
    # Sum of available biomass across fisheries
    total_selB <- Reduce('+',
      lapply(fisheries(object)[fcb_x[,'F']], function(f)
        unitSums(quantSums(
          catch.sel(f[[1]]) * n(biols(object)[[x]]) * wt(biols(object)[[x]])
        ))
      ))
    setunits(total_catch / total_selB, 'hr')
  })

  res <- FLQuants(res)

  return(res)
})

# }}}

# summary {{{

setMethod("summary", signature(object="FLombf"),
  function(object) {

    cat("An object of class \"FLombf\"\n")
		cat("Name:", object@name, "\n")

    # biols
    bis <- biols(object)
    nmb <- names(bis)
    pad <- max(nchar(paste0(nmb, ":")))

    cat("-- biols\n")
    cat(strrep(" ", pad), paste("min\tmax\tfrom\tto\n"))
    for(i in names(bis)) {
      cat(i, strrep(" ", pad - nchar(i) - 1) ,": ", sep="")
		  cat(range(bis[[i]])[-3], "\n", sep="\t")
    }

    # fisheries
    fis <- fisheries(object)
    nmf <- names(fis)
    pad <- max(nchar(paste0(nmf, ":")))

    cat("\n-- fisheries\n")
    cat(strrep(" ", pad), paste("from\tto\tcatches\n"))
    for(i in names(fis)) {
      cat(i, strrep(" ", pad - nchar(i) - 1) ,": ", sep="")
      cat(unname(unlist(dims(fis[[i]])
        [c("minyear", "maxyear")])), sep="\t")
      cat("\t", paste0(names(fis[[i]]), collapse=", "), "\n", sep="")
    }
    cat("\n")
    
    # other slots
    callNextMethod()
    invisible()
  }
) # }}}

# window {{{
setMethod("window", signature(x="FLombf"),
  function(x, ...) {

    x@biols <- lapply(x@biols, window, ...)
    x@fisheries <- lapply(x@fisheries, window, ...)
    x@fisheries <- lapply(x@fisheries, function(y) {
      y@.Data <- lapply(y, window, ...)
      return(y)})

    return(x)
  })
# }}}

# fwdWindow {{{

setMethod("fwdWindow", signature(x="FLombf", y="missing"),
  function(x, end=dims(x)$maxyear + 10, nsq=3, ...) {

    # RETURN if no new years
    if(end == dims(x)$maxyear)
      return(x)
  
    # EXTEND biols
    biols(x) <- lapply(biols(x), fwdWindow, end=end, nsq=nsq, ...)

    # EXTEND fisheries
    fisheries(x) <- lapply(fisheries(x), fwdWindow, end=end, nsq=nsq)

    return(x)
  }
) # }}}

# dims {{{
#' @rdname FLombf-class
setMethod("dims", signature(obj="FLombf"),
  function(obj) {
    dis <- lapply(biols(obj), dims)

    list(
      minyear=min(unlist(lapply(dis, "[[", "minyear"))),
      maxyear=max(unlist(lapply(dis, "[[", "maxyear"))),
      unit=max(unlist(lapply(dis, "[[", "unit"))),
      season=max(unlist(lapply(dis, "[[", "season"))),
      iter=max(unlist(lapply(dis, "[[", "iter")))
    )
  }
) # }}}

# dimnames {{{
#' @rdname FLombf-class
setMethod("dimnames", signature(x="FLombf"),
  function(x) {
    dimnames(biols(x)[[1]])
  }
) # }}}

# fwd (FLombf) {{{

#' @rdname FLombf-class
setMethod("fwd", signature(object="FLombf", fishery="missing", 
  control="fwdControl"), 
  function(object, control, deviances="missing", window=FALSE, ...) {

    # ADD object FCB if missing
    if(all(is.na(FCB(control))))
      FCB(control) <- FCB(object)

    # deviances
    if(missing(deviances)) {
      deviances <- lapply(biols(object), function(x) {
        if(!is.null(x@rec$deviances))
          x@rec$deviances
        else
          n(x)[1,] %=% 1
      })
    }

    # COERCE to FLQuants if given as FLQuant and a single stock
    if(is(deviances, "FLQuant") & length(biols(object)) == 1) {
      deviances <- FLQuants(deviances)
    }

    # CALL fwd(FLBiols, FLFisheries)
    res <- fwd(object@biols, object@fisheries, control=control,
      deviances=deviances, ...)
    
    # EXTRACT results
    object@biols <- res$biols
    object@fisheries <- res$fisheries

    if(window)
      object <- window(object, start=min(control$year) - 1)

    return(object)
  })
# }}}

# index.hat {{{

setGeneric('index.hat', function(object, stock, ...)
		standardGeneric('index.hat'))

#' Predicted index of abundance from abundance estimates
#'
#' @param object An FLIndexBiomass object.
#' @param stock An FLStock object with estimated abundances, *stock.n*.
#'
#' @return An FLQuant for the precited index of abundance in biomass.
#' @aliases index.hat

setMethod("index.hat", signature(object="FLIndexBiomass", stock="FLStock"),
  function(object, stock) {
    
    # SELECT years by index
    yrs <- dimnames(object)$year
    stock <- stock[, yrs]

    quantSums(stock.n(stock) * catch.wt(object) * sel.pattern(object) *
    exp(-z(stock) * mean(range(object, c("startf", "endf"))))) * index.q(object)
}) # }}}

# project {{{
setGeneric("project", function(object, ...) standardGeneric("project"))

setMethod("project", signature(object="FLombf"),
  function(object, control) {
    return(projection(object)@method(object, control))
  }
) # }}}

# [ {{{
#' @rdname FLombf-class
setMethod("[", signature(x="FLombf"),
    function(x, i, j, k, l, m, n, ..., drop=FALSE) {

      if(missing(j))
        stop("'[' for 'FLombf' currently only implemented for 'year' dimension.")

      # BIOLS
      biols(x) <- lapply(biols(x), function(x) x[,j])

      # FISHERIES
      fisheries(x) <- lapply(fisheries(x),
        function(x) {
          x <- x[,j]
          x@.Data <- lapply(x, function(y) y[,j])
          return(x)
        }
      )
      return(x)
    }
) # }}}

# metrics {{{

#' @rdname FLombf-class
setMethod("metrics", signature(object="FLombf", metrics="NULL"),
  function(object, metrics, named=TRUE) {
    metrics(object, named=named)
  }
)

#' @rdname FLombf-class
setMethod("metrics", signature(object="FLombf", metrics="missing"),
  function(object, named=TRUE, ...) {
 
    # CALL for metrics by biol (B, R)
    mets <- lapply(biols(object), metrics)

    # ADD catch, SSB, Fbar and HR by biol
    mets <- Map(function(me, ca, sb, fb, hb, vb) {

      me[['SB']] <- sb
      me[['C']] <- ca
      me[['F']] <- fb
      me[['HR']] <- hb
      me[['VB']] <- vb

      return(me)

    }, me=mets, ca=catch(object), sb=ssb(object), fb=fbar(object),
      hb=hr(object), vb=vb(object))

    # ADD ...
    extra <- list(...)

    # TODO: UGLY hack, FIX!
    if(length(extra) > 0) {
    
      ext <- metrics(object, extra)

      for(i in names(ext)) {
        mets[[i]] <- c(mets[[i]], ext[[i]])
        mets[[i]] <- FLQuants(mets[[i]])
      }
    }

    # TODO: CHECK
    if(length(mets) == 1 & !named)
      return(mets[[1]])

    return(mets)
})

#' @rdname FLombf-class
setMethod("metrics", signature(object="FLombf", metrics="list"),
  function(object, metrics, names=NULL) {

    isform <- unlist(lapply(metrics, is, "formula"))

    res <- vector(mode="list", length=length(metrics))
    names(res) <- names(metrics)

    # NON-FORMULA: call function(object), FLQuants keyed by biol
    if(any(!isform)) {
      res[!isform] <- lapply(metrics[!isform], function(x)
          do.call(x, list(object)))
    }

    # FORMULA, e.g. SBMSY=~ssb/SBMSY: refpts, or function on object
    if(any(isform)) {

      bnames <- names(biols(object))

      # GET refpts FLPar for a given biol, single FLPar is shared by all
      rps <- slot(object, "refpts")

      getrp <- function(bn)
        if(length(rps) == 1) rps[[1]] else rps[[bn]]

      res[isform] <- lapply(metrics[isform], function(fx) {

        expr <- fx[[length(fx)]]
        vars <- all.vars(expr)

        # IDENTIFY refpts names, valid for any biol
        rpnames <- unique(unlist(lapply(bnames, function(bn)
          dimnames(getrp(bn))$params)))

        isrp <- vars %in% rpnames
        funs <- vars[!isrp]

        # CALL metric functions (e.g. ssb, fbar) on object, FLQuants by biol
        fqs <- setNames(lapply(funs, function(f) do.call(f, list(object))),
          funs)

        FLQuants(setNames(lapply(bnames, function(bn) {

          rp <- getrp(bn)

          # EXTRACT this biol's series for each called function
          mets <- setNames(lapply(fqs, '[[', bn), names(fqs))

          # SUBSET refpts, as FLPar, to KEEP units and iter matching
          refs <- setNames(lapply(vars[isrp], function(v) rp[v]), vars[isrp])

          eval(expr, c(mets, refs))
        }), bnames))
      })
    }

    # RESHAPE as biol$metric
    res <- lapply(setNames(nm=names(res[[1]])), function(x)
      FLQuants(lapply(res, function(y) y[[x]]))
    )

    if(!is.null(names))
      res <- res[names]

    return(res)
})

# }}}

# stock {{{

#' @rdname FLombf-class
setMethod("stock", signature(object="FLombf"),
  function(object, full=TRUE, byfishery=FALSE) {

    bios <- names(biols(object))

    # Map fisheries and biols
    fbmap <- lapply(fisheries(object), names)

    # COERCE to FLStock(s)
    res <- FLStocks(
      # LAPPLY over biols
      lapply(setNames(nm=names(biols(object))), function(x) {

        # CHOOSE matching fisheries
        fisheries <- fisheries(object)[unlist(lapply(fbmap, function(i)
          x %in% i))]
        stk <- as.FLStock(biols(object)[[x]], fisheries=fisheries,
          catch=x, full=full)

        # ADD fisheries catch data as areas, if requested
        if(byfishery) {
          dat <- FLQuants(lapply(setNames(nm=c('landings.n', 'landings.wt',
            'discards.n', 'discards.wt')),
            function(s) abind(lapply(fisheries, s, x))))
          stk@landings.n <- dat$landings.n
          stk@landings.wt <- dat$landings.wt
          stk@discards.n <- dat$discards.n
          stk@discards.wt <- dat$discards.wt
          catch(stk) <- computeCatch(stk, 'all')
        }
      return(stk)
      }
    ))

    return(res)
  }
)

# }}}

# propagate {{{
setMethod("propagate", signature(object="FLombf"),
	function(object, iter, fill.iter=TRUE) {

    biols(object) <- lapply(biols(object), propagate, iter=iter,
      fill.iter=fill.iter)

    fisheries(object) <- lapply(fisheries(object), propagate, iter=iter,
      fill.iter=fill.iter)
    
    refpts(object) <- FLPars(lapply(object@refpts, propagate, iter=iter,
      fill.iter=fill.iter))
    
    return(object)
  }
) # }}}

# iter {{{
#' @rdname FLombf-class
setMethod("iter", signature(obj="FLombf"),
  function(obj, i) {

    # biols
    biols(obj) <- lapply(biols(obj), 'iter', i)

    # fisheries
    fisheries(obj) <- lapply(fisheries(obj), 'iter', i)

    # refpts
    obj@refpts <- FLPars(lapply(obj@refpts, 'iter', i))

    # projection
    projection(obj) <- iter(projection(obj), i)

    return(obj)
  }
) 
# }}}

# combine {{{

setMethod("combine", signature(x = "FLombf", y = "FLombf"), function(x, y, ...){
	
  args <- c(list(x, y), list(...))

	if(length(args) > 2) {

		return(combine(combine(x, y), ...))
	
  } else {

    # biols
    biols(x) <- Map(combine, x=biols(x), y=biols(y))

    # fisheries
    fisheries(x) <- Map(function(i, j) {
      combine(i, j)
    }, i=fisheries(x), j=fisheries(y))

    # refpts
    slot(x, 'refpts') <- do.call(combine, lapply(args, slot, 'refpts'))

    return(x)
	}
})
# }}}

# append {{{

#' Append two FLombf objects along the year dimension
#'
#' Joins two \code{FLombf} objects along the year axis: the first object is
#' windowed to \code{after}, and the second from \code{after + 1} to its last
#' year. The two windowed pieces are then combined using \code{FLCore::append}
#' on the underlying \code{FLBiols} and \code{FLFisheries} slots.
#'
#' @param values An \code{FLombf} object, used from year \code{after + 1}.
#' @param after Integer year. The last year taken from \code{x}. Defaults to
#'   the last year of \code{x}.
#'
#' @return A new \code{FLombf} object spanning the years of \code{x} up to
#'   \code{after} joined with the years of \code{values} from \code{after + 1}.
#'
#' @examples
#' data(plesim)
#' # Split an FLombf at year 2020 and re-join
#' om1 <- window(om, end=2020)
#' om2 <- window(om, start=2021)
#' om3 <- append(om1, om2, after=2020)
#'
#' @rdname FLombf-class
#' @aliases append,FLombf,FLombf-method

setMethod("append", signature(x="FLombf", values="FLombf"),
  function(x, values, after=dims(values)$minyear) {

    after <- as.integer(after)

    # WINDOW x up to 'after'
    x <- window(x, end=after)

    # WINDOW values from 'after + 1'
    values <- window(values, start=after + 1L)

    # APPEND biols
    biols(x) <- FLBiols(Map(append, x=biols(x), values=biols(values)))

    # APPEND fisheries: each FLFishery, then each FLCatch within
    fisheries(x) <- FLFisheries(Map(function(fx, fv) {
      # APPEND the FLFishery-level slots (effort, etc.)
      out <- append(fx, fv)
      # APPEND every FLCatch within the fishery
      out@.Data <- Map(append, x=fx@.Data, values=fv@.Data)
      names(out) <- names(fx)
      return(out)
    }, fx=fisheries(x), fv=fisheries(values)))

    return(x)
  }
) # }}}

# deviances {{{

#' @rdname FLombf-class
setMethod("deviances", signature(object="FLombf"),
  function(object, biol=names(biols(object))) {

    res <- lapply(biols(object), deviances)

    if(length(biol) == 1)
      return(res[[biol]])
    else
      return(res[biol])
  })

#' @rdname FLombf-class
setReplaceMethod("deviances", signature(object="FLombf", value="FLQuant"),
  function(object, biol=names(biols(object)), value) {
    
    # HACK
    if(missing(value)) {
      value <- biol
      biol <- names(biols(object))
    }

    if(length(biol) > 1) {
      warning("A single FLQuant will be assigned to more than one biol.")
    }

    value <- FLQuants(setNames(rep(list(value), length(biol)), nm=biol))

    deviances(object, biol=biol) <- value

    return(object)
  })

#' @rdname FLombf-class
setReplaceMethod("deviances", signature(object="FLombf", value="FLQuants"),
  function(object, biol=names(biols(object)), value) {

    # HACK
    if(missing(value)) {
      value <- biol
      biol <- names(biols(object))
    }

    biols(object) <- Map(function(x,y) {
      deviances(x) <- y
      return(x)}, x=biols(object), y=value)

    return(object)
  })
# }}}
