test_that("a tsibble with different frequnecy", {
  x1 <- ts(1:10)
  tsbl1 <- as_tsibble(x1)
  y1 <- as.ts(tsbl1)
  expect_equal(x1, y1)
  expect_equal(frequency(y1), 1)
  expect_equal(start(y1), c(1, 1))
  x2 <- ts(1:10, start = 2000)
  tsbl2 <- as_tsibble(x2)
  y2 <- as.ts(tsbl2)
  expect_equal(x2, y2)
  expect_equal(start(y2), c(2000, 1))
  x3 <- ts(1:10, start = c(2000, 1), frequency = 4)
  tsbl3 <- as_tsibble(x3)
  y3 <- as.ts(tsbl3)
  expect_equal(x3, y3)
  expect_equal(frequency(y3), 4)
  expect_equal(start(y3), c(2000, 1))
  x4 <- ts(1:10, start = c(2000, 1), frequency = 12)
  tsbl4 <- as_tsibble(x4)
  y4 <- as.ts(tsbl4)
  expect_equal(x4, y4)
  expect_equal(frequency(y4), 12)
  expect_equal(start(y4), c(2000, 1))
  tsbl5 <- tsbl4 %>%
    mutate(value2 = rnorm(10))
  expect_equal(ncol(as.ts(tsbl5)), 2)
  expect_s3_class(as.ts(tsbl5), "mts")
  expect_equal(NCOL(as.ts(tsbl5, value = value2)), 1)
  expect_s3_class(as.ts(tsbl5, value = value2), "ts")
})

test_that("a tsibble with a single key", {
  x <- ts(matrix(1:10, ncol = 2))
  tsbl1 <- as_tsibble(x)
  y1 <- as.ts(x)
  expect_identical(x, y1)
})

test_that("a tsibble with a single key but multiple variables #261", {
  ts <- ts(5, start = 1, end = 12)
  tsbl <- tsibble(i = 1:12, q = 5, a = "x", b = "y", index = "i", key = c(a, b))
  expect_identical(as.ts(tsbl), ts)
})

harvest <- tsibble(
  year = c(2010, 2011, 2013, 2011, 2012, 2014),
  fruit = rep(c("kiwi", "cherry"), each = 3),
  kilo = sample(1:10, size = 6), farm = 1L,
  key = fruit, index = year
)

test_that("as.ts.tbl_ts()", {
  skip_on_cran()
  expected <- ts(matrix(fill_gaps(harvest, .full = TRUE)$kilo, ncol = 2),
    start = 2010, frequency = 1)
  colnames(expected) <- c("cherry", "kiwi")
  expect_equal(as.matrix(as.ts(harvest, value = kilo)), expected)

  # Temporarily removed (#325)
  # freq <- frequency(EuStockMarkets)
  # x <- head(EuStockMarkets)
  # y <- as_tsibble(x)
  # expect_equal(
  #   as.double(as.ts(y, frequency = freq)),
  #   as.double(x)
  # )
})

test_that("a tsibble with more than one measured vars", {
  expect_error(as.ts(harvest), "Can't determine column `value`:")
  expect_error(as.ts(harvest, value = year), "`value` must be one of them:")
  y <- as.ts(harvest, value = kilo)
  expect_s3_class(y, "mts")
  expect_equal(frequency(y), 1)
  expect_equal(ncol(y), 2)
  expect_equal(nrow(y), length(unique(harvest[["year"]])))
})

test_that("as.ts.tbl_ts(fill = )", {
  expect_error(as.ts(harvest, value = kilo, fill = NULL), "not TRUE")
  y <- as.ts(harvest, value = kilo, fill = 0)
  expect_false(anyNA(y))
})

test_that("time.* and guess_frequency.*", {
  dat <- seq(as.Date("2017-01-01"), as.Date("2017-01-31"), by = 1)
  y <- time_ts(dat)
  expect_equal(frequency(y), 7)
  expect_equal(guess_frequency(dat), 7)
  dat_min <- seq(
    as.POSIXct("2017-01-01 00:00"), as.POSIXct("2017-01-10 23:00"),
    by = "1 min"
  )
  expect_equal(guess_frequency(dat_min), 60)
  dat_sec <- seq(
    as.POSIXct("2017-01-01 00:00"), as.POSIXct("2017-01-10 23:00"),
    by = 1
  )
  expect_equal(guess_frequency(dat_sec), 60)
})

test_that("guess_frequency() for one observation #124", {
  expect_identical(guess_frequency(as.Date("2017-01-01")), 7)
  expect_identical(guess_frequency(yearmonth(as.Date("2017-01-01"))), 12)
  one_obs <- tsibble(date = as.Date("2017-01-01"), gdp = 5)
  expect_identical(frequency(as.ts(one_obs)), 7)
  expect_identical(frequency(as.ts(one_obs, frequency = 12)), 12)
})

test_that("as.ts() automatically fills implicit missings #160", {
  my_tsbl <- as_tsibble(data.frame(
    date = structure(c(18058, 18059, 18060, 18061, 18064, 18065, 18066, 18067, 18072, 18073), class = "Date"),
    val = rnorm(10)), index = date)
  expect_identical(
    as.ts(fill_gaps(my_tsbl), frequency = 365.25),
    as.ts((my_tsbl), frequency = 365.25))
})

test_that("as.ts() for multiple keys", {
  expect_error(as.ts(tourism), "the key of multiple")
})

test_that("as.ts() for weekly (yearweek) tsibbles", {
  wk <- yearweek("2020 W01") + 0:9
  tsbl <- tsibble(week = wk, value = 1:10, index = week)
  y <- as.ts(tsbl)
  expect_s3_class(y, "ts")
  expect_equal(as.numeric(y), 1:10)
  expect_equal(frequency(y), 52.18)
  expect_equal(start(y), lubridate::decimal_date(as.Date("2019-12-30")))
  expect_equal(frequency(time_ts(wk)), 52.18)
  expect_equal(
    as.numeric(time_ts(wk)),
    lubridate::decimal_date(as.Date(wk))
  )
})

test_that("as.ts(drop = FALSE) keeps a single series as a matrix #282", {
  tsbl <- as_tsibble(
    tibble(value = 1:12, key = "all", time = make_yearmonth(2000, 1:12)),
    index = time, key = key
  )
  expected <- ts(
    matrix(1:12, dimnames = list(NULL, "all")),
    start = 2000, frequency = 12
  )
  expect_identical(as.ts(tsbl, drop = FALSE), expected)
  expect_equal(
    as.ts(tsbl, drop = FALSE),
    structure(1:12, dim = c(12L, 1L), dimnames = list(NULL, "all"),
      tsp = c(2000, 2000.91666666667, 12), class = "ts")
  )
  # default is unchanged
  expect_identical(as.ts(tsbl), ts(1:12, start = 2000, frequency = 12))
  expect_identical(as.ts(tsbl, drop = TRUE), as.ts(tsbl))

  # no key: the measured variable names the column
  no_key <- tsibble(i = 1:3, a = 1:3, index = i)
  expect_identical(
    as.ts(no_key, drop = FALSE),
    ts(matrix(1:3, dimnames = list(NULL, "a")))
  )
  expect_identical(as.ts(no_key), ts(1:3))

  # multiple key variables with a single series are pasted together
  multi_key <- tsibble(
    i = 1:3, q = 5, a = "x", b = "y",
    index = "i", key = c(a, b)
  )
  expect_identical(
    as.ts(multi_key, drop = FALSE),
    ts(matrix(5, nrow = 3, dimnames = list(NULL, "x/y")))
  )

  # multiple series or measured variables are unaffected by `drop`
  expect_identical(
    as.ts(harvest, value = kilo, drop = FALSE),
    as.ts(harvest, value = kilo)
  )
  two_vars <- tsibble(i = 1:3, a = 1:3, b = 4:6, index = i)
  expect_identical(as.ts(two_vars, drop = FALSE), as.ts(two_vars))

  expect_error(as.ts(tsbl, drop = NA), "is_bool")
})

test_that("a one-column matrix ts round trips via as_tsibble() #282", {
  x <- ts(matrix(1:12, dimnames = list(NULL, "all")), start = 2000, frequency = 12)
  tsbl <- as_tsibble(x)
  expect_identical(key_vars(tsbl), "key")
  expect_identical(unique(tsbl$key), "all")
  expect_identical(as.ts(tsbl, drop = FALSE), x)
  expect_identical(names(as_tsibble(x, pivot_longer = FALSE)), c("index", "all"))
  # ts() names matrix columns by default, as for a multi-column mts
  expect_identical(
    unique(as_tsibble(ts(matrix(1:12), start = 2000, frequency = 12))$key),
    "Series 1"
  )
  # a one-column matrix without column names is treated as a vector ts
  unnamed <- ts(matrix(1:12), start = 2000, frequency = 12)
  colnames(unnamed) <- NULL
  expect_identical(
    as_tsibble(unnamed),
    as_tsibble(ts(1:12, start = 2000, frequency = 12))
  )
})

test_that("guess_frequency() is the number of observations in a period", {
  time <- as.POSIXct("2020-01-01", tz = "UTC")
  expect_equal(guess_frequency(time + 10 * 0:9), 6)
  expect_equal(guess_frequency(time + 0.5 * 0:9), 120)
  expect_equal(guess_frequency(time + 0:9), 60)
  expect_equal(guess_frequency(time + 60 * 0:9), 60)
  expect_equal(guess_frequency(time + 300 * 0:9), 288)
  expect_equal(guess_frequency(time + 3600 * 0:9), 24)
  expect_equal(guess_frequency(seq(2000, 2010, by = 2)), 0.5)
  expect_equal(guess_frequency(2000:2010), 1)
})

test_that("as.ts() keeps the times of data every two years", {
  x <- tsibble(year = seq(2000, 2010, by = 2), y = 1:6, index = year)
  expect_equal(as.ts(x), ts(1:6, start = 2000, frequency = 0.5))
  expect_equal(as.numeric(time(as.ts(x))), x$year)
})

test_that("guess_frequency() for several keys observed once", {
  expect_equal(guess_frequency(c(2000, 2000)), 1)
  expect_equal(guess_frequency(rep(as.Date("2017-01-01"), 2)), 7)
  expect_equal(guess_frequency(rep(yearmonth(as.Date("2017-01-01")), 2)), 12)
  expect_equal(guess_frequency(rep(as.POSIXct("2020-01-01", tz = "UTC"), 2)), 1)
})
