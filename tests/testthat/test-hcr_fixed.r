
# test-hcr_fixed.R - Tests for fixed catch and fixed F HCRs
# mse/tests/testthat/test-hcr_fixed.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2

# -- TEST: functioning of fixedC.hcr {{{

test_that("fixedC.hcr returns fixed catch controls and unchanged tracking", {

  # LOAD om
  dat <- new.env()
  data("pleom", package="mse", envir=dat)
  stk <- stock(dat$om)

  # SET module arguments as mp()
  args <- list(ay=2021, iy=2021, mys=2022:2024, it=2)

  # BUILD tracking
  tracking <- data.table::data.table(
    biol="stock", year=2021L, metric="hcr", iter=1:2, data=NA_real_
  )
  original <- data.table::copy(tracking)

  # CALL fixedC.hcr with a numeric target
  result <- fixedC.hcr(stk=stk, ctrg=1500, args=args, tracking=tracking)

  # CHECK result classes
  expect_named(result, c("ctrl", "tracking"))
  expect_s4_class(result$ctrl, "fwdControl")
  expect_s3_class(result$tracking, "data.table")

  # CHECK control years, quantity and target across iterations
  expect_equal(as.integer(result$ctrl$year), 2022:2024)
  expect_equal(as.character(result$ctrl$quant), rep("catch", 3))
  expect_equal(dim(result$ctrl@iters)[3], 2L)
  expect_equal(as.numeric(result$ctrl$value), rep(1500, 6))

  # CHECK tracking is unchanged
  expect_equal(result$tracking, original)

  # CALL fixedC.hcr with a year-varying FLQuant target
  targets <- c(1000, 1500, 2000)
  ctrg <- FLQuant(targets, dimnames=list(year=as.character(2022:2024)))
  result <- fixedC.hcr(stk=stk, ctrg=ctrg, args=args, tracking=tracking)

  # CHECK targets are used for each year and iteration
  expect_equal(as.integer(result$ctrl$year), 2022:2024)
  expect_equal(as.character(result$ctrl$quant), rep("catch", 3))
  expect_equal(dim(result$ctrl@iters)[3], 2L)
  expect_equal(as.numeric(result$ctrl$value), rep(targets, 2))
  expect_equal(result$tracking, original)
})

# }}}

# -- TEST: fixedC.hcr in mp() {{{

test_that("fixedC.hcr returns the specified catch targets in mp()", {

  # LOAD om
  dat <- new.env()
  data("pleom", package="mse", envir=dat)

  # SET control, with targets indexed by management year
  management_years <- 2022:2027
  targets <- c(1000, 1200, 1400, 1600, 1800, 2000)
  ctrg <- FLQuant(targets, dimnames=list(year=as.character(management_years)))
  control <- mpCtrl(list(
    est=mseCtrl(method=perfect.sa),
    hcr=mseCtrl(method=fixedC.hcr, args=list(ctrg=ctrg))
  ))

  # RUN mp
  run <- mp(iter(dat$om, 1), oem=iter(dat$oem, 1), ctrl=control,
    args=list(iy=2021, fy=2027, data_lag=1, management_lag=1, frq=1),
    parallel=FALSE, verbose=FALSE, progress=FALSE)

  # CHECK class and tracking
  expect_s4_class(run, "FLmse")
  track <- as.data.frame(tracking(run))
  rows <- track[track$iter == 1L & track$metric == "hcr", ]
  rows <- rows[order(rows$year), ]

  # CHECK advice-year decisions against management-year targets
  expect_equal(as.integer(rows$year), 2021:2026)
  expect_equal(anyNA(rows$data), FALSE)
  expect_equal(as.numeric(rows$data), targets)
})

# }}}

# -- TEST: functioning of fixedF.hcr {{{

test_that("fixedF.hcr returns fixed F controls and unchanged tracking", {

  # LOAD om
  dat <- new.env()
  data("pleom", package="mse", envir=dat)
  stk <- stock(dat$om)

  # SET module arguments as mp()
  args <- list(ay=2021, iy=2021, mys=2022:2024, it=2)

  # BUILD tracking
  tracking <- data.table::data.table(
    biol="stock", year=2021L, metric="hcr", iter=1:2, data=NA_real_
  )
  original <- data.table::copy(tracking)

  # CALL fixedF.hcr with a numeric target
  result <- fixedF.hcr(stk=stk, ftrg=0.18, args=args, tracking=tracking)

  # CHECK result classes
  expect_named(result, c("ctrl", "tracking"))
  expect_s4_class(result$ctrl, "fwdControl")
  expect_s3_class(result$tracking, "data.table")

  # CHECK control years, quantity and target across iterations
  expect_equal(as.integer(result$ctrl$year), 2022:2024)
  expect_equal(as.character(result$ctrl$quant), rep("fbar", 3))
  expect_equal(dim(result$ctrl@iters)[3], 2L)
  expect_equal(as.numeric(result$ctrl$value), rep(0.18, 6))

  # CALL fixedF.hcr with a year-varying FLQuant target and explicit ages
  targets <- c(0.10, 0.15, 0.20)
  ftrg <- FLQuant(targets, dimnames=list(year=as.character(2022:2024)))
  result <- fixedF.hcr(stk=stk, ftrg=ftrg, ages=c(2, 4), args=args,
    tracking=tracking)

  # CHECK targets and ages for each year and iteration
  expect_equal(as.integer(result$ctrl$year), 2022:2024)
  expect_equal(as.character(result$ctrl$quant), rep("fbar", 3))
  expect_equal(dim(result$ctrl@iters)[3], 2L)
  expect_equal(as.numeric(result$ctrl$value), rep(targets, 2))
  expect_equal(as.numeric(result$ctrl$minAge), rep(2, 3))
  expect_equal(as.numeric(result$ctrl$maxAge), rep(4, 3))
  expect_equal(result$tracking, original)
})

# }}}

# -- TEST: fixedF.hcr in mp() {{{

test_that("fixedF.hcr returns the specified F targets in mp()", {

  # LOAD om
  dat <- new.env()
  data("pleom", package="mse", envir=dat)

  # SET control, with targets indexed by management year
  management_years <- 2022:2027
  targets <- c(0.10, 0.12, 0.14, 0.16, 0.18, 0.20)
  ftrg <- FLQuant(targets, dimnames=list(year=as.character(management_years)))
  control <- mpCtrl(list(
    est=mseCtrl(method=perfect.sa),
    hcr=mseCtrl(method=fixedF.hcr, args=list(ftrg=ftrg))
  ))

  # RUN mp
  run <- mp(iter(dat$om, 1), oem=iter(dat$oem, 1), ctrl=control,
    args=list(iy=2021, fy=2027, data_lag=1, management_lag=1, frq=1),
    parallel=FALSE, verbose=FALSE, progress=FALSE)

  # CHECK class and tracking
  expect_s4_class(run, "FLmse")
  track <- as.data.frame(tracking(run))
  rows <- track[track$iter == 1L & track$metric == "hcr", ]
  rows <- rows[order(rows$year), ]

  # CHECK advice-year decisions against management-year targets
  expect_equal(as.integer(rows$year), 2021:2026)
  expect_equal(anyNA(rows$data), FALSE)
  expect_equal(as.numeric(rows$data), targets)
})

# }}}
