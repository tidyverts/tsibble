# Extracted from test-subset.R:151

# prequel ----------------------------------------------------------------------
idx_day <- seq.Date(ymd("2017-02-01"), ymd("2017-02-05"), by = 1)
dat_x <- tibble(
  date = rep(idx_day, 2),
  group = rep(letters[1:2], each = 5),
  value = rnorm(10)
)
tsbl <- as_tsibble(dat_x, key = group, index = date)
tsbl1 <- tsibble(date = as.Date("2010-01-01") + 0:10)
dat_x <- tibble::tribble(
  ~date, ~group1, ~group2, ~value,
  ymd("2017-10-01"), "a", "x", 1,
  ymd("2017-10-02"), "a", "x", 1,
  ymd("2017-10-01"), "a", "y", 3,
  ymd("2017-10-02"), "a", "y", 3,
  ymd("2017-10-01"), "b", "x", 2,
  ymd("2017-10-02"), "b", "y", 2
)
tsbl <- as_tsibble(dat_x, key = c(group1, group2), index = date)

# test -------------------------------------------------------------------------
x <- tsibble(t = as.Date("2020-01-01") + 0:3, y = 1:4, index = t)
expect_identical(vctrs::vec_c(x, x), vctrs::vec_rbind(as_tibble(x), as_tibble(x)))
