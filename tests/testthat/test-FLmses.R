# test-FLmses.R - Unit tests for FLmses class and methods
# flr/mse/tests/testthat/test-FLmses.R

# Copyright (c) WMR, 2026.
# Author: Iago Mosqueira (WUR)
#
# Distributed under the terms of the EUPL-1.2

# LOAD inputs
load("inputs.rda", verbose=FALSE)

# -- TEST: FLmses constructor {{{

context("FLmses: Constructor")

test_that("FLmses() creates empty object", {
  x <- FLmses()
  
  expect_s4_class(x, "FLmses")
  expect_equal(length(x), 0)
})

test_that("FLmses() from list of FLmse objects", {
  # Use FLmse from inputs.rda
  x <- FLmses(run1=flmse, run2=flmse)
  
  expect_s4_class(x, "FLmses")
  expect_equal(length(x), 2)
  expect_equal(names(x), c("run1", "run2"))
})

test_that("FLmses() from existing FLmses object", {
  # Use FLmses from inputs.rda
  expect_s4_class(flmses, "FLmses")
  expect_gte(length(flmses), 1)
})

# }}}

# -- TEST: FLmses accessors {{{

context("FLmses: Accessors")

test_that("performance() accessor works", {
  # Use existing FLmses from inputs.rda
  x <- flmses
  
  # Get performance
  perf <- performance(x)
  
  expect_s3_class(perf, "data.table")
})

test_that("tracking() accessor for FLmses works", {
  # Use existing FLmses from inputs.rda
  x <- flmses
  
  # Get tracking
  track <- tracking(x)
  
  expect_s3_class(track, "data.table")
  expect_true("mp" %in% colnames(track))
  expect_false("run" %in% colnames(track))
})

test_that("tracking(FLmses) takes mp and label from the performance table", {
  x <- FLmses(runA=flmse, runB=flmse)
  performance(x) <- performance(x, statistics=statistics["FMSY"], mp="test")

  track <- tracking(x)

  expect_setequal(unique(track$mp), c("test_runA", "test_runB"))
  expect_setequal(unique(track$label), c("runA", "runB"))
  expect_true("om" %in% colnames(track))
  expect_equal(colnames(track)[1:8], c("om", "biol", "mp", "year", "metric",
    "iter", "data", "label"))
})

test_that("tracking(FLmses) uses the names as mp without performance", {
  x <- FLmses(runA=flmse)

  track <- tracking(x)

  expect_equal(unique(track$mp), "runA")
  expect_false("label" %in% colnames(track))
})

test_that("Subsetting FLmses works", {
  # Create FLmses with 3 elements
  x <- FLmses(run1=flmse, run2=flmse, run3=flmse)
  
  # Subset by index with [
  y <- x[1]
  expect_s4_class(y, "FLmses")
  expect_equal(length(y), 1)
  expect_equal(names(y), "run1")
  
  # Subset by name with [
  z <- x["run2"]
  expect_s4_class(z, "FLmses")
  expect_equal(length(z), 1)
  expect_equal(names(z), "run2")
  
  # Subset multiple elements
  w <- x[c(1, 3)]
  expect_s4_class(w, "FLmses")
  expect_equal(length(w), 2)
  expect_equal(names(w), c("run1", "run3"))
  
  # Subset by index with [[
  y2 <- x[[1]]
  expect_s4_class(y2, "FLmse")
  
  # Subset by name with [[
  z2 <- x[["run2"]]
  expect_s4_class(z2, "FLmse")
  
  # Check length
  expect_equal(length(x), 3)
  expect_equal(names(x), c("run1", "run2", "run3"))
})

# }}}

# -- TEST: FLmses combination {{{

context("FLmses: Combination")

test_that("c() combines FLmses objects using inputs.rda", {
  # Use existing FLmses from inputs.rda
  x <- FLmses(run1=flmse)
  y <- FLmses(run2=flmse)
  
  # Combine
  z <- c(x, y)
  
  expect_s4_class(z, "FLmses")
  expect_equal(length(z), 2)
  expect_equal(names(z), c("run1", "run2"))
})

test_that("$ assignment works for FLmses", {
  # Use existing FLmse from inputs.rda
  x <- FLmses(run1=flmse)
  
  # Add via $
  x$run2 <- flmse
  
  expect_equal(length(x), 2)
  expect_equal(names(x), c("run1", "run2"))
})

# }}}

# -- TEST: c() method with various object types {{{

context("FLmses: c() method with various object types")

test_that("c(FLmses, FLmses) stops on repeated mp when no label column", {
  # Stored table without label: the same mp in both sets is a repeat
  p <- performance(flmses, statistics=statistics["FMSY"], mp="test")
  p[, label := NULL]
  x <- flmses
  performance(x) <- p

  expect_error(c(x, x), "Repeated mp and label")
})

test_that("c(FLmses, FLmses) preserves names of original objects", {
  x <- FLmses(run1=flmse)
  y <- FLmses(run2=flmse, run3=flmse)

  result <- c(x, y)

  expect_equal(names(result), c("run1", "run2", "run3"))
})

test_that("c() handles empty FLmses", {
  empty <- FLmses()
  result <- c(empty, FLmses(run1=flmse))

  expect_s4_class(result, "FLmses")
  expect_equal(length(result), 1)
  expect_equal(names(result), "run1")
})

test_that("c(FLmses, FLmse) is rejected", {
  expect_error(c(flmses, newrun=flmse), "must be FLmses")
})

test_that("c(FLmses, FLo) is rejected", {
  expect_error(c(flmses, om_run=flom), "must be FLmses")
})

test_that("c() rejects mixed FLmses and non-FLmses arguments", {
  expect_error(c(flmses, flmses, flom), "must be FLmses")
})

# }}}

# -- TEST: performance table kept by c() and [ {{{

context("FLmses: performance table with c() and [")

with_perf <- function(x) {
  performance(x) <- performance(x, statistics=statistics["FMSY"], mp="test")
  x
}

test_that("c() keeps the performance rows of both FLmses", {
  x <- with_perf(FLmses(run1=flmse))
  y <- with_perf(FLmses(run2=flmse))

  z <- c(x, y)

  expect_equal(nrow(performance(z)),
    nrow(performance(x)) + nrow(performance(y)))
  expect_setequal(unique(performance(z)$label), c("run1", "run2"))
})

test_that("c() keeps performance when one FLmses has none", {
  x <- with_perf(FLmses(run1=flmse))

  z <- c(FLmses(run0=flmse), x)

  expect_equal(nrow(performance(z)), nrow(performance(x)))
  expect_setequal(unique(performance(z)$label), "run1")
})

test_that("c() stops when mp and label repeat across FLmses", {
  x <- with_perf(FLmses(run1=flmse))

  expect_error(c(x, x), "Repeated mp and label")
})

test_that("[ keeps only the performance rows of the selected FLmses", {
  x <- with_perf(FLmses(run1=flmse, run2=flmse, run3=flmse))

  y <- x["run2"]
  expect_setequal(unique(performance(y)$label), "run2")
  expect_equal(unique(performance(y)$mp),
    unique(performance(x)[label == "run2"]$mp))

  w <- x[c(1, 3)]
  expect_setequal(unique(performance(w)$label), c("run1", "run3"))
  expect_equal(nrow(performance(w)),
    nrow(performance(x)[label %in% c("run1", "run3")]))
})

test_that("[ works on an FLmses built with c()", {
  z <- c(with_perf(FLmses(run1=flmse)), with_perf(FLmses(run2=flmse)))

  expect_setequal(unique(performance(z["run2"])$label), "run2")
  expect_setequal(unique(performance(z[2])$label), "run2")
})

# }}}

# }}}
