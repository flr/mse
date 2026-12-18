# plot.R - DESC
# mse/R/plot.R

# Copyright (c) WUR, 2022
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

# FLo {{{
setMethod("plot", signature(x="FLo", y="missing"),
  function(x, ..., metrics=list(Rec=rec, SSB=ssb, Catch=catch, F=fbar), 
    window=TRUE) {

    args <- list(...)

    # IF args, plot as list
    if(length(args) >= 1)
      return(plot(x, args, metrics=metrics, window=window))

    # COMPUTE metrics
    mets <- do.call("metrics", list(object=x, metrics=metrics))

    return(plot(mets) + expand_limits(y = 0))
  }
)
# }}}

# FLo, FLo {{{
setMethod("plot", signature(x="FLo", y="FLo"),
  function(x, y, ..., metrics=list(Rec=rec, SSB=ssb, Catch=catch, F=fbar),
    names=LETTERS[seq(length(fqs))]) {

    # GET all args
    args <- c(list(x, y), list(...))

    # ID FLo objects
    idx <- unlist(lapply(args, is, "FLo"))

    # CALL metrics
    fqs <- lapply(args[idx], function(x) metrics(stock(x), metrics=metrics))

    names(fqs) <- names

    plotListFLQuants(fqs)
  }
)
# }}}

# FLo, FLmse {{{

setMethod("plot", signature(x="FLo", y="FLmse"),
  function(x, y, ..., metrics=list(Rec=rec, SSB=ssb, Catch=catch, F=fbar),
    window=TRUE) {

    # MERGE all FLmse args
    y <- c(list(y), list(...))

    plot(x, y, metrics=metrics, window=window)
  }
)
# }}}

# FLmses {{{

setMethod("plot", signature(x="FLmses", y="missing"),
  function(x, ..., metrics=list(Rec=rec, SSB=ssb, Catch=catch, F=fbar)){

    # PARSE args
    args <- list(...)

    # COMPUTE metrics
    mets <- lapply(x, metrics, metrics=metrics)

    # PLOT
    do.call(plotListFLQuants, c(list(x=mets), args))
  }
)
# }}}

# FLo, fwdControl {{{

setMethod("plot", signature(x="FLo", y="fwdControl"),
  function(x, y, fill="#E69F00", ...) {

    yrs <- range(y$year)

    # CREATE standard plot
    p <- plot(x, ...)

    # GET x variable
    if(rlang::as_name(p$mapping$x) == "date") {
      yrs <- range(p$data[with(p$data, year %in% yrs), "date"])
    }

    p + geom_vline(xintercept=yrs[1], alpha=0.4) +
      geom_vline(xintercept=yrs[2], alpha=0.2) +
      annotate("rect", xmin = yrs[1], xmax = yrs[2], ymin = -Inf, ymax = Inf,
        fill = fill, alpha=0.1)
  }
) # }}}

# FLom, list {{{

setMethod("plot", signature(x="FLom", y="list"),
  function(x, y, ..., window=TRUE,
    metrics=list(Rec=rec, SSB=ssb, Catch=catch, F=fbar)){

    # WINDOW om
    if(isTRUE(window))
      maxyear <- min(unlist(lapply(y, function(i) dims(i)$minyear)))
    else if(is.numeric(window))
      maxyear <- window
    else
      maxyear <- min(unlist(lapply(y, function(i) dims(i)$maxyear)))
  
    x <- window(x, end=maxyear)

    # PARSE args
    args <- list(...)

    # COMPUTE metrics
    mets <- lapply(c(list(OM=x), y), metrics, metrics=metrics)

    # PLOT
    do.call(plotListFLQuants, c(list(x=mets), args))
  }
)
# }}}

# FLombf {{{
setMethod("plot", signature(x="FLombf", y="missing"),
  function(x, ..., metrics=NULL) {
    
    # GET extra args
    args <- list(...)

    # IF metrics given, PLOT per-biol FLQuants of computed metrics
    if(!is.null(metrics)) {

      # DISPATCH comparison plot if extra (FLmse/FLombf) args present
      if(length(args) >= 1)
        return(plot(x, args, metrics=metrics))

      mets <- metrics(x, metrics=metrics)

      return(plotListFLQuants(mets))
    }

    # DISPATCH if args are not FLmse
    if(length(args) == 0) {

      # 1. SSB
      bs <- lapply(ssb(x), unitSums)
      ubs <- units(bs[[1]])
      bs <- lapply(bs, function(u) {units(u) <- ""; return(u)})
      p1 <- plot(bs) + expand_limits(y=0) +
        ylab(paste0("SSB (", ubs , ")"))

      # 2. F
      fs <- lapply(fbar(x), unitMeans)
      fs <- lapply(fs, function(u) {units(u) <- ""; return(u)})
      p2 <- plot(fs) + expand_limits(y=0) +
        ylab(paste0("F"))

      # 3. F
      rs <- lapply(rec(x), unitSums)
      urs <- units(rs[[1]])
      rs <- lapply(rs, function(u) {units(u) <- ""; return(u)})
      p3 <- plot(rs) + expand_limits(y=0) +
        ylab(paste0("Rec (", urs , ")"))

      # 4. catch by fleet
      cas <- lapply(catch(fisheries(x)), unitSums)

      p4 <- ggplot(cas, aes(x=date, y=data, group=qname, fill=qname,
          colour=qname)) +
        geom_flquantiles(probs=c(0.25, 0.50, 0.75), alpha=0.3) +
        geom_flquantiles(probs=c(0.05, 0.50, 0.95), alpha=0.3) +
        expand_limits(y=0) +
        ylab(paste0("Catch (", units(cas[[1]]), ")")) +
        xlab("") +
        # TODO: WRITE geom_label_end
          geom_label_repel(data=as.data.frame(
          lapply(cas, function(x) window(iterMedians(x), start=-1)),
          date=TRUE), aes(label = qname), nudge_x = 2, na.rm = TRUE,
          fill='white') +
        theme(legend.position="none")

      # COMBINE p1 + p2
      return(wrap_plots(p1/p2/p3, p4))
    
    } else {

      plot(x, args)

    }
 }) # }}}

# FLombf, FLmse, ... {{{
setMethod("plot", signature(x="FLombf", y="FLmse"),
  function(x, y, window=TRUE, ...) {

    y <- c(list(y), list(...))

    plot(x, y, window=window)

  }
)
# }}}

# FLombf, list, ... {{{
setMethod("plot", signature(x="FLombf", y="list"),
  function(x, y, window=TRUE, ..., metrics=NULL) {

    # IF metrics given, PLOT per-biol comparison of computed metrics
    if(!is.null(metrics)) {

      # WINDOW om to common range across comparison objects
      if(isTRUE(window))
        maxyear <- min(unlist(lapply(y, function(i) dims(i)$minyear)))
      else if(is.numeric(window))
        maxyear <- window
      else
        maxyear <- min(unlist(lapply(y, function(i) dims(i)$maxyear)))

      x <- window(x, end=maxyear)

      # COMPUTE metrics for om and each comparison object, keyed by biol
      mets <- lapply(c(list(OM=x), y), metrics, metrics=metrics)

      # RESHAPE as biol -> (group -> FLQuants)
      bnames <- names(mets[[1]])
      plots <- lapply(setNames(nm=bnames), function(bn)
        plotListFLQuants(lapply(mets, "[[", bn)))

      if(length(plots) == 1)
        return(plots[[1]])

      return(Reduce("|", plots))
    }

    # EXTRACT stock(om) as FLStocks
    oms <- stock(x)

    # EXTRACT FLStocks from each FLmse
    mses <- lapply(y, stock)

    # BUG: LIMIT F
    mses <- lapply(mses, function(x) {
      x <- lapply(x, function(i) {
        harvest(i)[harvest(i) > 4]  <- 4
        return(i)
      })
      return(x)
    })

    # COMBINE by biol
    stks <- lapply(seq(oms), function(i)
      FLStocks(setNames(c(list(oms[[i]]), lapply(mses, "[[", i)),
        nm=c(name(x), names(mses))))
    )

    if(length(stks) == 1)
      .plotom(stks[[1]], window=window, ...)
    else
      Reduce("|", lapply(seq_along(stks), function(i)
      .plotom(stks[[i]], window=window) + ggtitle(names(biols(x))[i]))) +
        patchwork::plot_layout(guides = "collect")
  })
# }}}

# FLmse, missing {{{
setMethod("plot", signature(x="FLmse", y="missing"),
  function(x, ...) {
    # PLOT om
    plot(om(x), ...)
  }
)

# }}}

# .plotom {{{
.plotom <- function(stocks, window=TRUE, ...) {
 
  # WINDOW om
  if(isTRUE(window))
    maxyear <- min(unlist(lapply(stocks[-1], function(i) dims(i)$minyear)))
  else
    maxyear <- min(unlist(lapply(stocks[-1], function(i) dims(i)$maxyear)))
    
  stocks[[1]] <- window(stocks[[1]], end=maxyear)

  # SORT OUT names
  if(is.null(names(stocks)))
    names(stocks) <- c("OM", paste0("MP", seq(length(stocks) - 1)))
 
  # PLOT FLStocks
  plot(FLStocks(stocks), ...)
}
# }}}
