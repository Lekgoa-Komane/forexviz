# tests/testthat/test-fct_overlay_swing_times.R
#
# A swing must sit on a candle that is on the chart. A swing with no candle
# cannot be hidden by the zoom, so its price would stretch the price axis and
# squash the candles. These tests keep that from coming back.

utc <- function(x) as.POSIXct(x, tz = "UTC")

# A small registry: type, formed_at, invalidated_at (far future = not broken)
swing_registry <- function(types, formed_at, prices) {
  data.table::data.table(
    type = types,
    formed_at = utc(formed_at),
    invalidated_at = utc("2999-12-31 23:59:59"),
    critical_value = prices
  )
}

# All the prices that end up in the four swing series
series_prices <- function(res) {
  unname(unlist(lapply(res, function(s) {
    vapply(s$data, function(pt) pt$value[[2]], numeric(1))
  })))
}

series_times <- function(res) {
  unname(unlist(lapply(res, function(s) {
    vapply(s$data, function(pt) pt$value[[1]], character(1))
  })))
}

daily_candles <- utc(c(
  "2020-01-06 00:00:00", "2020-01-07 00:00:00", "2020-01-08 00:00:00",
  "2020-01-09 00:00:00", "2020-01-10 00:00:00"
))

test_that("a swing on a candle is kept and uses the candle's own time text", {
  reg <- swing_registry("swing_high", "2020-01-08 00:00:00", 0.95)

  res <- build_swing_series(reg, utc("2020-01-10"), 5L, candle_times = daily_candles)

  expect_equal(series_times(res), "2020-01-08 00:00:00")
  expect_equal(series_prices(res), 0.95)
})

test_that("a swing older than the first candle is left out (the squash bug)", {
  reg <- swing_registry(
    c("swing_high", "swing_low", "swing_high"),
    c("2015-03-02 00:00:00", "2020-01-07 00:00:00", "2020-01-09 00:00:00"),
    c(1.10, 0.90, 0.95)
  )

  res <- build_swing_series(reg, utc("2020-01-10"), 5L, candle_times = daily_candles)

  # the old swing at 1.10 must not reach the chart, or it would stretch the axis
  expect_false(1.10 %in% series_prices(res))
  expect_setequal(series_prices(res), c(0.90, 0.95))
})

test_that("a swing far after the last candle is left out", {
  reg <- swing_registry("swing_low", "2020-03-01 00:00:00", 0.80)

  res <- build_swing_series(reg, utc("2020-01-10"), 5L, candle_times = daily_candles)

  expect_length(series_prices(res), 0L)
})

test_that("a daily registry time at the bar close lands on that day's candle", {
  reg <- swing_registry("swing_high", "2020-01-08 23:59:00", 0.95)

  res <- build_swing_series(reg, utc("2020-01-10"), 5L, candle_times = daily_candles)

  expect_equal(series_times(res), "2020-01-08 00:00:00")
})

test_that("a weekly registry time at the Friday close lands on the Monday candle", {
  weekly <- utc(c("2020-01-06 00:00:00", "2020-01-13 00:00:00", "2020-01-20 00:00:00"))
  reg <- swing_registry("swing_low", "2020-01-17 23:59:00", 0.88)

  res <- build_swing_series(reg, utc("2020-01-20"), 5L, candle_times = weekly)

  expect_equal(series_times(res), "2020-01-13 00:00:00")
})

test_that("h4 times that equal a candle time are unchanged", {
  h4 <- utc(c("2020-01-06 04:00:00", "2020-01-06 08:00:00", "2020-01-06 12:00:00"))
  reg <- swing_registry("swing_high", "2020-01-06 08:00:00", 0.93)

  res <- build_swing_series(reg, utc("2020-01-06 12:00:00"), 5L, candle_times = h4)

  expect_equal(series_times(res), "2020-01-06 08:00:00")
})

test_that("when every swing has no candle the series are empty and nothing fails", {
  reg <- swing_registry(
    c("swing_high", "swing_low"),
    c("2010-01-04 00:00:00", "2010-01-05 00:00:00"),
    c(1.20, 0.70)
  )

  res <- build_swing_series(reg, utc("2020-01-10"), 5L, candle_times = daily_candles)

  expect_length(res, 4L)
  expect_length(series_prices(res), 0L)
})

test_that("without candle_times nothing is dropped (the old behaviour)", {
  reg <- swing_registry(
    c("swing_high", "swing_low"),
    c("2010-01-04 00:00:00", "2020-01-07 00:00:00"),
    c(1.20, 0.90)
  )

  res <- build_swing_series(reg, utc("2020-01-10"), 5L)

  expect_setequal(series_prices(res), c(1.20, 0.90))
})

test_that("swing_candle_index copes with no candles and with one candle", {
  expect_equal(swing_candle_index(utc("2020-01-07"), utc(character(0))), NA_integer_)
  expect_equal(
    swing_candle_index(utc("2020-01-06 00:00:00"), utc("2020-01-06 00:00:00")),
    1L
  )
})
