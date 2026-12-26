# test-hcr_hockeystick.R - DESC
# mse/tests/testthat/test-hcr_hockeystick.R

# Copyright (c) WMR, 2026.
# Author: Iago MOSQUEIRA <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


# -- TEST: functioning of hockeystick.hcr {{{

test_that("hockeystick.hcr returns the expected control and tracking", {

  # LOAD om
  dat <- new.env()
  data("pleom", package="mse", envir=dat)

  # EXTRACT stock  
  stk <- stock(dat$om)

  # SET module arguments as mp()
  args <- list(ay=2021, dy=2020, iy=2021, mys=2022, it=1,
    stock=1, data_lag=1, management_lag=1)

  # SET metric values and expected decisions
  cases <- data.frame(
    metric=c(10, 20, 60, 100, 120),
    decision=c(0.10, 0.10, 0.30, 0.50, 0.50),
    rule=c(1, 1, 2, 3, 3)
  )

  for(i in seq_len(nrow(cases))) {

    # BUILD tracking
    tracking <- data.table::data.table(
      biol="stock",
      year=2021L,
      metric="hcr",
      iter=1L,
      data=NA_real_
    )

    # BUILD indicator
    ind <- FLQuants(
      test_metric=FLQuant(
        cases$metric[i],
        dimnames=list(year="2020")
      )
    )

    # CALL hockeystick.hcr
    result <- hockeystick.hcr(
      stk=stk,
      ind=ind,
      metric="test_metric",
      output="fbar",
      lim=20,
      trigger=100,
      min=0.10,
      target=0.50,
      args=args,
      tracking=tracking
    )

    # CHECK result classes
    expect_named(result, c("ctrl", "tracking"))
    expect_s4_class(result$ctrl, "fwdControl")
    expect_s3_class(result$tracking, "data.table")

    # CHECK result contents
    expect_equal(result$ctrl$year, 2022)
    expect_equal(as.character(result$ctrl$quant), "fbar")
    expect_equal(as.numeric(result$ctrl$value), cases$decision[i])

    # CHECK tracking
    track <- result$tracking

    expect_equal(
      track$data[track$metric == "metric.hcr"],
      cases$metric[i]
    )
    expect_equal(
      track$data[track$metric == "decision.hcr"],
      cases$decision[i]
    )
    expect_equal(
      track$data[track$metric == "rule.hcr"],
      cases$rule[i]
    )
  }
})

# }}}

# -- TEST: hockeystick.hcr with a stock metric {{{

test_that("hockeystick.hcr applies the rule to estimated SSB in mp()", {

  # LOAD om
  dat <- new.env()
  data("pleom", package="mse", envir=dat)

  # BUILD control
  pars <- list(lim=0, trigger=14000, min=0, target=0.18)

  control <- mpCtrl(list(
    est=mseCtrl(method=perfect.sa),
    hcr=mseCtrl(method=hockeystick.hcr,
      args=c(pars, list(metric="ssb", output="fbar")))
  ))

  # RUN mp
  run <- mp(iter(dat$om, 1), oem=iter(dat$oem, 1), ctrl=control,
    args=list(iy=2021, fy=2027, data_lag=1, management_lag=1, frq=1),
    parallel=FALSE, verbose=FALSE, progress=FALSE)

  # CHECK class
  expect_s4_class(run, "FLmse")

  # CHECK tracking
  years <- 2021:2026
  track <- as.data.frame(tracking(run))
  track <- track[track$iter == 1L, ]
  track <- track[order(track$year), ]

  for(metric_name in c("SB.est", "metric.hcr", "decision.hcr", "hcr")) {
    rows <- track[track$metric == metric_name, ]
    expect_equal(as.integer(rows$year), as.integer(years))
    expect_equal(anyNA(rows$data), FALSE)
  }

  estimated_ssb <- track$data[track$metric == "SB.est"]
  metric <- track$data[track$metric == "metric.hcr"]
  decision <- track$data[track$metric == "decision.hcr"]
  implemented_ctrl <- track$data[track$metric == "hcr"]

  # CHECK estimated SSB ~ observed SSB
  observed_stk <- observations(oem(run), "stk")
  observed_ssb <- as.numeric(window(ssb(observed_stk),
    start=2020, end=2025))

  expect_equal(length(observed_ssb), length(years))
  expect_equal(estimated_ssb, observed_ssb)
  expect_equal(metric, estimated_ssb)

  # CHECK decision, no change limits.
  fraction <- pmax(0, pmin(1,
    (estimated_ssb - pars$lim) / (pars$trigger - pars$lim)))
  expected <- pars$min + (pars$target - pars$min) * fraction

  expect_equal(decision, expected)
  expect_equal(implemented_ctrl, expected)
})

# }}}

# -- TEST: hockeystick.hcr with a CPUE indicator {{{

test_that("hockeystick.hcr applies the rule to a CPUE indicator", {

  # LOAD om
  dat <- new.env()
  data("pleom", package="mse", envir=dat)

  # SET control
  pars <- list(
    lim=10000, trigger=14000, min=0.02, target=0.18, drop=7000
  )

  control <- mpCtrl(list(
    est=mseCtrl(method=mse::cpue.ind, args=list(index=1, nyears=5)),
    hcr=mseCtrl(method=hockeystick.hcr, args=c(
      list(metric="mean", output="fbar"), pars))
  ))

  # RUN mp
  run <- mp(iter(dat$om, 1), oem=iter(dat$oem, 1), ctrl=control,
    args=list(iy=2021, fy=2027, data_lag=1, management_lag=1, frq=1),
    parallel=FALSE, verbose=FALSE, progress=FALSE, window=FALSE)

  years <- 2021:2026
  track <- as.data.frame(tracking(run))
  track <- track[track$iter == 1L, ]
  track <- track[order(track$year), ]

  # CHECK tracking
  for(metric_name in c("mean.ind", "metric.hcr", "rule.hcr",
    "decision.hcr", "hcr")) {
    rows <- track[track$metric == metric_name, ]
    expect_equal(as.integer(rows$year), as.integer(years))
    expect_equal(anyNA(rows$data), FALSE)
  }

  # COMPARE estimated mean ~ observed CPUE
  idx <- observations(oem(run), "idx")[[1]]
  cpue <- biomass(idx)

  expected_metric <- vapply(years, function(year) {
    data_years <- as.character(seq(year - 5, year - 1))
    values <- as.numeric(cpue[, data_years])
    expect_equal(anyNA(values), FALSE)
    mean(values)
  }, numeric(1))

  # APPLY the rule to compare
  fraction <- pmax(0, pmin(1,
    (expected_metric - pars$lim) / (pars$trigger - pars$lim)))
  expected_decision <- pars$min +
    (pars$target - pars$min) * fraction
  expected_decision[expected_metric < pars$drop] <- pars$min

  expected_rule <- ifelse(expected_metric < pars$drop, 0,
    ifelse(expected_metric <= pars$lim, 1,
      ifelse(expected_metric < pars$trigger, 2, 3)))

  # CHECK tracking values
  expect_equal(track$data[track$metric == "mean.ind"], expected_metric)
  expect_equal(track$data[track$metric == "metric.hcr"], expected_metric)
  expect_equal(track$data[track$metric == "rule.hcr"], expected_rule)
  expect_equal(track$data[track$metric == "decision.hcr"], expected_decision)
  expect_equal(track$data[track$metric == "hcr"], expected_decision)
})

# }}}
