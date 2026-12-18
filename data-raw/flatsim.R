# flatsim.R - FLombf with two stocks and two fisheries
# mse/data-raw/flatsim.R

# Copyright (c) WMR, 2025.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

library(mse)
library(FLRef)

# DIMS
iy <- 1957
cy <- 2000
pk <- 1980
fy <- 2020
ys <- seq(iy, cy)
yf <- seq(iy, fy)
yrs <- seq(iy + 1, fy)
its <- 100

# BUILD FLBiol, refpts and SR for a stock from its history
stockbiol <- function(stk, h=0.42) {

  # FIT SRR to get R0 and B0 (srrTMB does not identify steepness)
  srr0 <- srrTMB(as.FLSR(stk, model=bevholtSV), spr0=mean(spr0y(stk)), s=h)
  ref0 <- Fbrp(computeFbrp(stk, srr0, proxy="msy"))
  R0 <- an(ref0["R0"])
  B0 <- an(ref0["B0"])

  # BEVERTON-HOLT with steepness h, from R0 and B0
  srr <- as.FLSR(stk, model=bevholt)
  params(srr) <- FLPar(a=4 * h * R0 / (5 * h - 1), b=B0 * (1 - h) / (5 * h - 1))
  residuals(srr) <- rlnormar1(n=its, meanlog=0, sdlog=0.3, rho=0.1, years=ys)

  # GET MSY refpts
  brp <- computeFbrp(stk, srr, proxy="msy")

  # START at MSY equilibrium, so SSB ~ Btgt at iy
  fbar(brp) <- FLQuant(rep(an(Fbrp(brp)["Fmsy"]), length(ys)))

  # CONVERT to FLStock & FIX dimensions
  eq <- as(brp, "FLStock")
  dimnames(eq) <- list(year=ys)
  units(eq) <- standardUnits(eq)

  # BUILD FLBiol
  bio <- propagate(as(eq, "FLBiol"), its)
  sr(bio) <- as(srr, "predictModel")

  list(stk=propagate(eq, its), biol=bio, refpts=Fbrp(brp))
}

# -- STOCKS

# PLE
data(ple4)
ple <- stockbiol(transform(window(ple4, end=cy), stock.n=stock.n / 100))

# SOL
load("sol274.rda")
sol <- stockbiol(transform(window(sol, end=cy), stock.n=stock.n / 100))

# -- FISHERIES

# SELECTIVITY shapes
logit <- function(age, a50, slope) 1 / (1 + exp(-(age - a50) / slope))
dome <- function(age, peak, sd) exp(-(age - peak)^2 / (2 * sd^2))

# CATCH of a stock by a fishery, with its own selectivity and catchability
catchof <- function(stk, sel, q) {
  cas <- as(stk, "FLCatch")
  dmn <- dimnames(catch.sel(cas))
  catch.sel(cas) <- FLQuant(sel(as.numeric(dmn$age)), dimnames=dmn)
  catch.q(cas)["alpha", ] <- q
  catch.q(cas)["beta", ] <- 0
  cas
}

# FLEET 1: PLE and SOL with logistic selectivity, different for each stock
fl1 <- FLFishery(
  PLE=catchof(ple$stk, function(a) logit(a, 2.5, 0.7), q=0.03),
  SOL=catchof(sol$stk, function(a) logit(a, 3.0, 0.8), q=0.125)
)

# FLEET 2: PLE and SOL with dome-shaped selectivity, different for each stock
fl2 <- FLFishery(
  PLE=catchof(ple$stk, function(a) dome(a, 4, 2), q=0.02),
  SOL=catchof(sol$stk, function(a) dome(a, 5, 1.5), q=0.075)
)

# HISTORICAL effort, extended to fy by fwdWindow
effort(fl1)[] <- 1
effort(fl2)[] <- 1

# -- FLOMBF

om <- FLombf(biols=FLBiols(PLE=ple$biol, SOL=sol$biol),
  fisheries=FLFisheries(FL1=fl1, FL2=fl2),
  refpts=FLPars(PLE=ple$refpts, SOL=sol$refpts),
  name="NS")

# EXTEND to fy with recruitment deviances
om <- fwdWindow(om, end=fy,
  deviances=FLQuants(
    PLE=rlnormar1(n=its, meanlog=0, sdlog=0.3, rho=0.1, years=yf),
    SOL=rlnormar1(n=its, meanlog=0, sdlog=0.3, rho=0.1, years=yf)))

# -- PROJECT from iy + 1 with effort trajectories per fishery

# EFFORT rises slowly to pk, then declines with oscillations to fy
effort.traj <- function(y, lo, hi, lo2, amp, per)
  ifelse(y <= pk,
    lo + (hi - lo) * (y - iy) / (pk - iy),
    hi + (lo2 - hi) * (y - pk) / (fy - pk) + amp * sin(2 * pi * (y - pk) / per))

effs <- list(
  FL1=effort.traj(yrs, lo=0.5, hi=1.2, lo2=0.7, amp=0.08, per=5),
  FL2=effort.traj(yrs, lo=0.4, hi=0.9, lo2=0.5, amp=0.06, per=4)
)

ctrl <- fwdControl(lapply(seq_along(effs), function(f)
  list(fishery=f, quant="effort", year=yrs, value=effs[[f]])))

om <- fwd(om0, control=ctrl)

plot(om)

# -- CHECKS

# SSB relative to Btgt, median over iters, per stock and year
rel <- Map(function(x, r) x / r["Btgt"], ssb(om), refpts(om))
lapply(rel, function(x) round(iterMedians(x), 2))

# TOTAL landings per year, median over iters, and year of peak
ctot <- Reduce("+", lapply(fisheries(om), function(f) Reduce("+", lapply(f, landings))))
ltot <- iterMedians(ctot)
round(ltot)
names(which.max(ltot))
