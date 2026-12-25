yearly <- function()
  data.table::CJ(mp=c("a", "b"), statistic="SB", iter=1:2, year=2026:2030)[,
    data := 1]

test_that("period levels keep the order supplied", {
  res <- periodMeans(yearly(), list(short=2026:2027, long=2028:2030))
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
    list(short=2026:2027, long=2028:2030)), "long")
})
