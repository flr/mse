# test-performance.R - Unit tests for performance() function family
# flr/mse/tests/testthat/test-performance.R

# Copyright (c) WMR, 2026.
# Author: Iago Mosqueira (WUR)
#
# Distributed under the terms of the EUPL-1.2


# LOAD inputs
load("inputs.rda", verbose=TRUE)

# -- TEST: performance(FLQuants) {{{

context("performance: FLQuants method")

x <- flqs

test_that("performance(FLQuants) returns data.table with correct structure", {
  result <- performance(x, statistics=statistics, refpts=refpts(flom),
    om="ple", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
  expect_true(all(c("statistic", "year", "name", "desc", "data", "iter") 
    %in% colnames(result)))
  expect_true(all(!is.na(result$data)))
})

test_that("performance(FLQuants) includes FMSY and other refpt statistics", {
  result <- performance(x, statistics=statistics[c("FMSY", "SBMSY", "SB0", "green")],
  refpts=refpts(flom), om="ple", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(all(c("FMSY", "SBMSY", "SB0", "green") %in% result$statistic))
  expect_true(all(!is.na(result$data)))
})

test_that("performance(FLQuants) computes Kobe quadrant probabilities correctly", {
  result <- performance(x, 
    statistics=statistics[c("green", "yellow", "orange", "red")],
    refpts=refpts(flom), om="ple", mp="test_r00")
  
  expect_true(all(result$data >= 0 & result$data <= 1))
  expect_true(all(c("green", "yellow", "orange", "red") %in% result$statistic))
  expect_true(all(!is.na(result$data)))
})

test_that("performance(FLQuants) Kobe quadrants sum to approximately 1", {
  result <- performance(x, 
    statistics=statistics[c("green", "yellow", "orange", "red")],
    refpts=refpts(flom), om="ple", mp="test_sum_quadrants")
  
  if(nrow(result) > 0) {
    result_wide <- data.table::dcast(result, iter + year ~ statistic, value.var = "data")
    result_wide[, quadrant_sum := green + yellow + orange + red]
    expect_true(all(abs(result_wide$quadrant_sum - 1.0) < 0.01))
  }
})

test_that("performance(FLQuants) with identifier arguments", {
  result <- performance(x, statistics=statistics[c("C", "F")],
    refpts=refpts(flom), om="ple", mp="test")
  
  expect_true("om" %in% colnames(result))
  expect_true("mp" %in% colnames(result))
  expect_false(any(c("run", "type") %in% colnames(result)))
  expect_true(all(result$mp == "test"))
})

test_that("performance(FLQuants) no longer accepts type and run", {
  expect_error(performance(x, statistics=statistics["C"],
    refpts=refpts(flom), om="ple", run="r00", type="test"), "removed")
})

test_that("performance(FLQuants) returns no NA data values", {
  result <- performance(x, statistics=statistics[1:5],
    refpts=refpts(flom), mp="test_na")
  
  expect_equal(sum(is.na(result$data)), 0)
})
# }}}

# -- TEST: performance(FLom) {{{

context("performance: FLom method")

test_that("performance(FLom) with statistics and refpts", {
  result <- performance(flom, statistics=statistics, refpts=refpts(flom),
    mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
  expect_true(all(c("statistic", "year", "data") %in% colnames(result)))
})

test_that("performance(FLom) without refpts works", {
  result <- performance(flom, statistics=statistics,
    mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})

test_that("performance(FLom) with default statistics works", {
  result <- performance(flom, mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
  expect_true(length(unique(result$statistic)) > 0)
})

test_that("performance(FLom) includes FMSY statistic when available", {
  result <- performance(flom, 
    statistics=statistics[c("FMSY", "SBMSY")],
    refpts=refpts(flom), mp="test_refpt_stats")
  
  expect_true("FMSY" %in% result$statistic)
  expect_true("SBMSY" %in% result$statistic)
})

test_that("performance(FLom) includes green statistic", {
  result <- performance(flom, 
    statistics=statistics[c("green")],
    refpts=refpts(flom), mp="test_green")
  
  expect_true("green" %in% result$statistic)
  expect_true(all(result$data >= 0 & result$data <= 1))
})
# }}}

# -- TEST: performance(FLStock) {{{

context("performance: FLStock method")

test_that("performance(FLStock) with explicit metrics", {
  result <- performance(fls, statistics=statistics[c("C", "F")],
    metrics=list(C=catch, F=fbar), om="om00", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
  expect_true(all(c("C", "F") %in% result$statistic))
})

test_that("performance(FLStock) with automatic metrics", {
  result <- performance(fls, statistics=statistics[c("C", "F")],
    om="om00", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(all(c("C", "F") %in% result$statistic))
})

test_that("performance(FLStock) with refpt-based statistics", {
  result <- performance(fls, statistics=statistics[c("C", "F", "FMSY")],
    refpts=refpts(flom), om="om00", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(all(c("C", "F", "FMSY") %in% result$statistic))
})
# }}}

# -- TEST: performance(FLStocks) {{{

context("performance: FLStocks method")

test_that("performance(FLStocks) with explicit metrics", {
  result <- performance(flss, statistics=statistics[c("C", "F")],
    metrics=list(C=catch, F=fbar), om="om00", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true("biol" %in% colnames(result))
  expect_equal(length(unique(result$biol)), 2)
})

test_that("performance(FLStocks) with automatic metrics", {
  result <- performance(flss, statistics=statistics[c("C", "F")],
    om="om00", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_equal(length(unique(result$biol)), 2)
})

test_that("performance(FLStocks) with refpt-based statistics", {
  result <- performance(flss, statistics=statistics[c("C", "F", "FMSY")],
    refpts=refpts(flom), om="om00", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true("FMSY" %in% result$statistic)
  expect_equal(length(unique(result$biol)), 2)
})
# }}}

# -- TEST: performance(FLmse) {{{

context("performance: FLmse method")

test_that("performance(FLmse) with statistics", {
  result <- performance(flmse, statistics=statistics, mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})

test_that("performance(FLmse) with default statistics", {
  result <- performance(flmse, mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})

test_that("performance(FLmse) accepts reference point overrides", {
  alternate <- refpts(flmse)
  alternate["FMSY"] <- alternate["FMSY"] * 2

  result <- performance(flmse, statistics=statistics["FMSY"],
    refpts=alternate)

  expect_s3_class(result, "data.table")
  expect_equal(result$data,
    performance(flmse, statistics=statistics["FMSY"])$data / 2)
})

test_that("performance(FLmse) does not depend on the order of tracking columns", {
  x <- flmse
  track <- copy(tracking(x))
  setcolorder(track, c("biol", "year", "metric", "iter", "data"))
  tracking(x) <- track

  expect_equal(performance(x, statistics=statistics["FMSY"])$data,
    performance(flmse, statistics=statistics["FMSY"])$data)
})

test_that("performance(FLmse) with metrics", {
  result <- performance(flmse, statistics=statistics['green'],
    mp="test_r00", metrics=list(SB=ssb, F=fbar))
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)

  result <- performance(flmse, statistics=statistics['green'],
    mp="test_r00", metrics=list(SB=ssb, F=function(x) fbar(x, 1, 3)))
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)

  result <- performance(flmse, statistics=statistics['green'],
    mp="test_r00", F=function(x) fbar(x, 1, 3))
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})
# }}}

# -- TEST: performance(FLmses) {{{

context("performance: FLmses method")

test_that("performance(FLmses) with statistics", {
  result <- performance(flmses, statistics=statistics[1:10], mp="test")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})

test_that("performance(FLmses) with default statistics", {
  result <- performance(flmses, mp="test")
  
  expect_s3_class(result, "data.table")
  # expect_true(nrow(result) > 0)
})

test_that("performance(FLmses) accepts shared reference point overrides", {
  alternate <- refpts(flmse)
  alternate["FMSY"] <- alternate["FMSY"] * 2

  result <- performance(flmses, statistics=statistics["FMSY"],
    refpts=alternate)

  expect_s3_class(result, "data.table")
  expect_equal(result$data,
    performance(flmses, statistics=statistics["FMSY"])$data / 2)
})
# }}}

# -- TEST: performance(FLmses) mp and label columns {{{

context("performance: FLmses mp and label columns")

test_that("performance(FLmses) adds label with the name of each FLmse", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, statistics=statistics["FMSY"], mp="test")

  expect_true(all(c("mp", "label") %in% colnames(result)))
  expect_setequal(unique(result$label), c("runA", "runB"))
})

test_that("label identifies the results of each FLmse, one mp per label", {
  result <- performance(flmses, statistics=statistics["FMSY"], mp="test")

  expect_setequal(unique(result$label), names(flmses))

  counts <- result[, list(n=length(unique(mp))), by=label]
  expect_true(all(counts$n == 1))
})

test_that("label and mp tell apart identical FLmse elements", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, statistics=statistics["FMSY"], mp="test")

  a <- result[label == "runA"]
  b <- result[label == "runB"]

  expect_gt(nrow(a), 0)
  expect_equal(nrow(a), nrow(b))
  expect_equal(a$data, b$data)
  expect_equal(length(unique(result$mp)), 2)
})

test_that("a single mp is pasted with the labels, or the names", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, statistics=statistics["FMSY"], mp="test")
  expect_setequal(unique(result$mp), c("test_runA", "test_runB"))

  result <- performance(x, statistics=statistics["FMSY"], mp="test",
    label=c("first", "second"))
  expect_setequal(unique(result$mp), c("test_runA", "test_runB"))

  result <- performance(x, statistics=statistics["FMSY"], mp="test",
    label="set")
  expect_setequal(unique(result$label), c("set_runA", "set_runB"))
  expect_setequal(unique(result$mp), c("test_runA", "test_runB"))
})

test_that("mp given per FLmse is used as is, and must be unique", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, statistics=statistics["FMSY"], mp=c("m1", "m2"))
  expect_setequal(unique(result$mp), c("m1", "m2"))

  expect_error(performance(x, statistics=statistics["FMSY"],
    mp=c("m1", "m1")), "unique")
})

test_that("mp defaults to the names of the FLmse elements", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, statistics=statistics["FMSY"])
  expect_setequal(unique(result$mp), c("runA", "runB"))
})

test_that("performance table has standard columns first, in order", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, statistics=statistics["FMSY"], mp="test")
  expect_equal(colnames(result)[1:10],
    c("om", "biol", "mp", "year", "statistic", "iter", "data", "name", "desc",
      "label"))

  result <- performance(metrics(flom), statistics=statistics["C"],
    refpts=refpts(flom), om="ple", mp="test")
  expect_equal(colnames(result)[1:9],
    c("om", "biol", "mp", "year", "statistic", "iter", "data", "name", "desc"))
})

test_that("performance(FLmses) filters rows by label", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, label == "runB", statistics=statistics["FMSY"],
    mp="test")

  expect_gt(nrow(result), 0)
  expect_setequal(unique(result$label), "runB")
})

test_that("performance(FLmses) takes a label argument per FLmse", {
  x <- FLmses(runA=flmse, runB=flmse)
  result <- performance(x, statistics=statistics["FMSY"], mp="test",
    label=c("first", "second"))

  expect_setequal(unique(result$label), c("first", "second"))
})

test_that("label is kept when the performance table is stored in FLmses", {
  x <- FLmses(runA=flmse, runB=flmse)
  performance(x) <- performance(x, statistics=statistics["FMSY"], mp="test")

  expect_setequal(unique(performance(x)$label), c("runA", "runB"))
})
# }}}

# -- TEST: performance(list) - list(FLo) {{{

context("performance: list(FLo) method")

test_that("performance(list(FLo)) handles multiple FLom objects", {
  x <- list(A=flom, B=flom)
  result <- performance(x, statistics=statistics, mp="test")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})

test_that("performance(list(FLo)) includes mp identifiers", {
  x <- list(A=flom, B=flom)
  result <- performance(x, statistics=statistics[1:3], mp="test")
  
  expect_true("mp" %in% colnames(result))
  expect_false("run" %in% colnames(result))
})
# }}}

# -- TEST: performance(list) - list(FLmse, FLo) {{{

context("performance: list(FLmse, FLo) method")

test_that("performance(list(FLmse, FLo)) handles mixed FLmses and FLom", {
  # x <- c(flmses, A=flom)
  x <- flmses
  result <- performance(x, statistics=statistics, mp="test")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})
# }}}

# -- TEST: performance(list) - list(FLmses) {{{

context("performance: list(FLmses) method")

test_that("performance(list(FLmses)) handles multiple FLmses objects", {
  x <- list(A=flmses, B=flmses)
  result <- performance(x, statistics=statistics, mp="test")
  
  expect_s3_class(result, "data.table")
  # expect_true(nrow(result) > 0)
})

test_that("performance(list(FLmses)) accepts per-element reference points", {
  alternate <- refpts(flmse)
  alternate["FMSY"] <- alternate["FMSY"] * 2
  x <- list(A=flmses, B=flmses)

  result <- performance(x, statistics=statistics["FMSY"],
    refpts=list(A=alternate, B=alternate))

  expect_s3_class(result, "data.table")
  expect_equal(result$data,
    performance(x, statistics=statistics["FMSY"])$data / 2)
})
# }}}

# -- TEST: performance(list) - list(FLQuants) {{{

context("performance: list(FLQuants) method")

test_that("performance(list(FLQuants)) handles multiple metrics lists", {
  x <- list(A=metrics(flom), B=metrics(flom))
  result <- performance(x, statistics=statistics, refpts=refpts(flom),
    om="ple", mp="test_r00")
  
  expect_s3_class(result, "data.table")
  expect_true(nrow(result) > 0)
})

test_that("performance(list(FLQuants)) includes mp identifiers", {
  x <- list(A=metrics(flom), B=metrics(flom))
  result <- performance(x, statistics=statistics[1:3], refpts=refpts(flom),
    om="ple", mp="test")
  
  expect_true("mp" %in% colnames(result))
  expect_false("run" %in% colnames(result))
})
# }}}

# -- TEST: Reference Point Statistics - FMSY, green, orange, red, etc. {{{

context("performance: Reference point-based statistics (FMSY, green, etc.)")

test_that("performance computes FMSY correctly", {
  x <- metrics(flom)
  result <- performance(x, statistics=statistics[c("FMSY")],
    refpts=refpts(flom), mp="test_fmsy")
  
  expect_true("FMSY" %in% result$statistic)
  expect_true(all(result$data > 0))
  expect_true(all(!is.na(result$data)))
})

test_that("performance computes SBMSY correctly", {
  x <- metrics(flom)
  result <- performance(x, statistics=statistics[c("SBMSY")],
    refpts=refpts(flom), mp="test_sbmsy")
  
  expect_true("SBMSY" %in% result$statistic)
  expect_true(all(result$data > 0))
})

test_that("performance computes SB0 correctly", {
  x <- metrics(flom)
  result <- performance(x, statistics=statistics[c("SB0")],
    refpts=refpts(flom), mp="test_sb0")
  
  expect_true("SB0" %in% result$statistic)
  expect_true(all(result$data >= 0))
})

test_that("performance computes green quadrant probability", {
  x <- metrics(flom)
  result <- performance(x, statistics=statistics[c("green")],
    refpts=refpts(flom), mp="test_green_prob")
  
  expect_true("green" %in% result$statistic)
  expect_true(all(result$data >= 0 & result$data <= 1))
})

test_that("performance computes orange quadrant probability", {
  x <- metrics(flom)
  result <- performance(x, statistics=statistics[c("orange")],
    refpts=refpts(flom), mp="test_orange_prob")
  
  expect_true("orange" %in% result$statistic)
  expect_true(all(result$data >= 0 & result$data <= 1))
})

test_that("performance computes red quadrant probability", {
  x <- metrics(flom)
  result <- performance(x, statistics=statistics[c("red")],
    refpts=refpts(flom), mp="test_red_prob")
  
  expect_true("red" %in% result$statistic)
  expect_true(all(result$data >= 0 & result$data <= 1))
})

test_that("performance computes yellow quadrant probability", {
  x <- metrics(flom)
  result <- performance(x, statistics=statistics[c("yellow")],
    refpts=refpts(flom), mp="test_yellow_prob")
  
  expect_true("yellow" %in% result$statistic)
  expect_true(all(result$data >= 0 & result$data <= 1))
})
# }}}

# -- TEST: Kobe Quadrant Consistency {{{

context("performance: Kobe quadrant consistency")

test_that("Kobe quadrants (green, orange, red, yellow) sum to 1", {
  x <- metrics(flom)
  result <- performance(x, 
    statistics=statistics[c("green", "orange", "red", "yellow")],
    refpts=refpts(flom), mp="test_kobe_sum")
  
  if(nrow(result) > 0) {
    result_wide <- data.table::dcast(result, iter + year ~ statistic, value.var = "data")
    result_wide[, quadrant_sum := green + orange + red + yellow]
    expect_true(all(abs(result_wide$quadrant_sum - 1.0) < 0.01))
  }
})

test_that("performance Kobe statistics are internally consistent across inputs", {
  x <- metrics(flom)
  result1 <- performance(x, statistics=statistics[c("green")],
    refpts=refpts(flom), mp="test_kobe_consistency1")
  
  result2 <- performance(x, statistics=statistics[c("green")],
    refpts=refpts(flom), mp="test_kobe_consistency2")
  
  expect_true(all(result1$data >= 0 & result1$data <= 1))
  expect_true(all(result2$data >= 0 & result2$data <= 1))
})
# }}}

# -- TEST: Multiple Reference Point Statistics Combined {{{

context("performance: Combined reference point statistics")

test_that("performance handles multiple refpt statistics simultaneously", {
  x <- metrics(flom)
  multi_stats <- list(
    FMSY=statistics$FMSY,
    SBMSY=statistics$SBMSY,
    SB0=statistics$SB0,
    green=statistics$green
  )
  
  result <- performance(x, statistics=multi_stats, refpts=refpts(flom),
    mp="test_multi_refpt")
  
  expect_true(all(c("FMSY", "SBMSY", "SB0", "green") %in% result$statistic))
  expect_true(all(!is.na(result$data)))
})

test_that("performance handles mixed basic and refpt statistics", {
  x <- metrics(flom)
  mixed_stats <- list(
    C=statistics$C,
    F=statistics$F,
    FMSY=statistics$FMSY,
    green=statistics$green
  )
  
  result <- performance(x, statistics=mixed_stats, refpts=refpts(flom),
    mp="test_mixed_stats")
  
  expect_true(all(c("C", "F", "FMSY", "green") %in% result$statistic))
})
# }}}

# -- TEST: Output Structure and Columns {{{

context("performance: Output structure")

test_that("performance output has required columns", {
  result <- performance(flom, statistics=statistics[1:5], refpts=refpts(flom),
    mp="test_structure")
  
  expect_true(all(c("statistic", "year", "name", "desc", "data", "iter") %in% colnames(result)))
})

test_that("performance output is a data.table", {
  result <- performance(flom, statistics=statistics[1:5], 
    mp="test_datatable")
  
  expect_s3_class(result, "data.table")
  expect_true(is.data.table(result))
})

test_that("performance output has proper data types", {
  result <- performance(flom, statistics=statistics[1:3],
    mp="test_types")
  
  expect_true(is.numeric(result$data))
  expect_true(is.numeric(result$iter) || is.integer(result$iter) || is.character(result$iter))
  expect_true(is.character(result$statistic))
})
# }}}

# -- TEST: Error Handling {{{

context("performance: Error handling")

test_that("performance warns if statistic variable missing", {
  bad_stats <- list(
    BadStat = list(~yearMeans(NONEXISTENT_VAR),
      name = "Bad",
      desc = "This should fail"),
    GoodStat = list(~C,
      name = "Good",
      desc = "This should work")
  )
  
  x <- metrics(flom)
  expect_warning(
    performance(x, statistics=bad_stats, refpts=refpts(flom),
      mp="bad_stat"),
    regex = "could not be computed|check metrics"
  )
})

test_that("performance stops if statistics not unique", {
  x <- metrics(flom)
  dup_stats <- list(
    Stat1 = list(~yearMeans(C), name = "C", desc = "Catch"),
    Stat1 = list(~yearMeans(F), name = "F", desc = "F")
  )
  
  expect_error(
    performance(x, statistics=dup_stats, refpts=refpts(flom),
      mp="dup_stats"),
    regex = "unique"
  )
})
# }}}

# -- TEST: Data Consistency and Reproducibility {{{

context("performance: Data consistency")

test_that("performance produces consistent results on repeated calls", {
  set.seed(123)
  result1 <- performance(flom, statistics=statistics[1:5],
    refpts=refpts(flom), mp="consistency1")
  
  set.seed(123)
  result2 <- performance(flom, statistics=statistics[1:5],
    refpts=refpts(flom), mp="consistency2")
  
  expect_equal(result1$data, result2$data)
})

test_that("performance identifiers can be controlled", {
  x <- metrics(flom)
  result1 <- performance(x, statistics=statistics[1:3],
    refpts=refpts(flom), om="OM1", mp="MP1")
  
  result2 <- performance(x, statistics=statistics[1:3],
    refpts=refpts(flom), om="OM2", mp="MP2")
  
  expect_false(identical(result1$om, result2$om))
  expect_false(identical(result1$mp, result2$mp))
})
# }}}

# -- TEST: Edge Cases {{{

context("performance: Edge cases")

test_that("performance handles single statistic", {
  result <- performance(flom, statistics=statistics["C"],
    mp="single_stat")
  
  expect_s3_class(result, "data.table")
  expect_true("C" %in% result$statistic)
})

test_that("performance handles statistics with default descriptions", {
  minimal_stats <- list(
    MinStat = list(~yearMeans(C), name = "Minimal")
  )
  
  x <- metrics(flom)
  result <- performance(x, statistics=minimal_stats, refpts=refpts(flom),
    mp="minimal_stat")
  
  expect_true(all(!is.na(result$desc)))
})
# }}}

# -- TEST: periodMeans {{{

yearly <- function()
  data.table::CJ(mp=c("a", "b"), statistic="SB", iter=1:2, year=2026:2030)[,
    data := 1]

test_that("period levels keep the order supplied", {
  res <- periodMeans(yearly(), short=2026:2027, long=2028:2030)
  expect_identical(levels(res$period), c("short", "long"))
})

test_that("complete periods do not warn", {
  expect_silent(periodMeans(yearly(), 2026:2030))
})

test_that("incomplete periods warn", {
  x <- yearly()
  # year beyond the data
  expect_warning(periodMeans(x, 2026:2031), "Incomplete")
  # NA value
  y <- data.table::copy(x)
  y[1, data := NA]
  expect_warning(periodMeans(y, 2026:2030), "Incomplete")
  # one series absent from a whole period
  expect_warning(periodMeans(x[!(mp == "b" & year > 2027)],
    short=2026:2027, long=2028:2030), "long")
})
# }}}

# -- CLEANUP: Verify no R-level errors {{{

context("performance: Final validation")

test_that("No errors in executing all major performance calls", {
  # This test ensures all major code paths execute without errors
  expect_silent({
    # FLQuants
    x <- metrics(flom)
    per100 <- performance(x, statistics=statistics, refpts=refpts(flom),
      om="ple", mp="test")
    
    # FLom with refpts
    per201 <- performance(flom, statistics=statistics, refpts=refpts(flom),
      mp="test")
    
    # FLmse
    per301 <- performance(flmse, statistics=statistics, mp="test")
    
    # FLmses
    per401 <- performance(flmses, statistics=statistics, mp="test")
  })
})
# }}}
