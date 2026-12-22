idx_day <- seq.Date(ymd("2017-02-01"), ymd("2017-02-05"), by = 1)
dat_x <- tibble(
  date = rep(idx_day, 2),
  group = rep(letters[1:2], each = 5),
  value = rnorm(10)
)

tsbl <- as_tsibble(dat_x, key = group, index = date)

test_that("if it's an atomic vector", {
  expect_s3_class(tsbl$date, "Date")
  expect_s3_class(tsbl[["date"]], "Date")
  expect_type(tsbl$group, "character")
  expect_type(tsbl[["group"]], "character")
  expect_type(tsbl$value, "double")
  expect_type(tsbl[["value"]], "double")
})

test_that("if it's a tibble", {
  expect_s3_class(pedestrian[2], "tbl_df")
  expect_s3_class(tsbl[, "date"], "tbl_df")
  expect_s3_class(tsbl[, "date"], "tbl_df")
  expect_s3_class(tsbl[1, "group"], "tbl_df")
  expect_equal(NROW(tsbl[1, "group"]), 1)
  # expect_equal(NROW(tsbl[1:11, "group"]), 11)
  expect_s3_class(tsbl[1, c("group", "date")], "tbl_ts")
  expect_equal(class(tsbl[, 1])[1], "tbl_df")
  expect_equal(class(tsbl[, 2])[1], "tbl_df")
  expect_equal(class(tsbl[, 3])[1], "tbl_df")
  expect_equal(class(tsbl[, 2:3])[1], "tbl_df")
  expect_equal(class(tsbl[, c(1, 3)])[1], "tbl_df")
  expect_equal(class(tsbl[c(3, 3), ])[1], "tbl_df")
  tsbl_tmp <- tsbl %>% filter(group == "a")
  expect_s3_class(tsbl_tmp[, "date"], "tbl_ts")
  expect_s3_class(tsbl_tmp["date"], "tbl_ts")
})

tsbl1 <- tsibble(date = as.Date("2010-01-01") + 0:10)
test_that("if it's a vector", {
  expect_equal(tsbl1[, 1, drop = TRUE], tsbl1$date)
  tsbl2 <- tsbl1[1, ]
  expect_equal(tsbl2[, 1, drop = TRUE], as.Date("2010-01-01"))
})

test_that("if it's a tsibble", {
  # expect_identical(tsbl[1:11, ], as_tibble(tsbl)[1:11, ])
  expect_equal(tsbl[], tsbl)
  expect_s3_class(tsbl[, c(1, 2)], "tbl_ts")
  expect_identical(tsbl[FALSE, ], tsbl[0, ])
  expect_identical(tsbl[TRUE, ], tsbl)
  tsbl2 <- tsbl[1, ]
  expect_s3_class(tsbl2, "tbl_ts")
  expect_true(is_regular(tsbl2))
})

test_that("logical i inputs #162", {
  expect_equal(tsbl[c(TRUE, TRUE, rep(FALSE, 8)), ], tsbl[1:2, ])
})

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

test_that("subset 2 variables in a tsibble", {
  expect_s3_class(tsbl[, c(1, 2, 4)], "tbl_df")
  expect_s3_class(tsbl[, c(1, 3, 4)], "tbl_df")
  expect_s3_class(tsbl[, 2:4], "tbl_df")
})

# test_that("`[<-.tbl_ts", {
#   expect_error(tsbl[] <- 0, "Oops!")
#   expect_error(tsbl[1] <- 0, "Can't retain")
#   expect_error(tsbl[1:7, 2] <- 0, "not exceed")
#   expect_s3_class({tsbl[4] <- 0; tsbl}, "tbl_ts")
#   expect_s3_class({tsbl["value"] <- 0; tsbl}, "tbl_ts")
#   expect_s3_class({tsbl["value2"] <- 0; tsbl}, "tbl_ts")
#   expect_equal({tsbl["value2"] <- 0; NCOL(tsbl)}, 5)
#   expect_equal({tsbl[6] <- 0; NCOL(tsbl)}, 5 + 1)
#   expect_equal({tsbl[, 7] <- 0; NCOL(tsbl)}, 5 + 2)
#   expect_equal({tsbl[6] <- 0; names(tsbl)[6]}, "6")
#   expect_error(tsbl[1:5, 2] <- 0, "Can't retain")
#   expect_s3_class({tsbl[4, 2] <- "c"; tsbl}, "tbl_ts")
#   expect_identical({tsbl[2, "value"] <- 1; tsbl[, 1:3]}, tsbl[, 1:3])
# })

test_that("`$<-.tbl_ts", {
  expect_s3_class({tsbl$value <- 0; tsbl}, "tbl_ts")
  expect_s3_class({tsbl$value2 <- 0; tsbl}, "tbl_ts")
  expect_equal({tsbl$value2 <- 0; NCOL(tsbl)}, 5)
  expect_s3_class({tsbl$date <- 0; tsbl}, "tbl_df")
})

test_that("is_ordered() reflects the rows of every key after subsetting", {
  x <- tsibble(
    t = rep(as.Date("2020-01-01") + 0:3, 2), k = rep(c("a", "b"), each = 4),
    y = 1:8, key = k, index = t)
  ordering <- "temporal ordering"
  expect_warning(res <- x[4:1, ], ordering)
  expect_false(is_ordered(res))
  expect_warning(res <- x[c(1:4, 8:5), ], ordering)
  expect_false(is_ordered(res))
  expect_warning(res <- slice(x, c(1:4, 8:5)), ordering)
  expect_false(is_ordered(res))
  expect_warning(res <- filter(res, y > 2), ordering)
  expect_false(is_ordered(res))
  expect_warning(res <- arrange(x, k, dplyr::if_else(k == "b", -y, y)), ordering)
  expect_false(is_ordered(res))

  expect_false(is_ordered(vctrs::vec_slice(x, 4:1)))
  expect_false(is_ordered(vctrs::vec_slice(x, c(1:4, 8:5))))

  expect_true(is_ordered(x[c(5:8, 1:4), ]))
  expect_true(is_ordered(x[-1, ]))
  expect_true(is_ordered(x[x$y > 2, ]))
  expect_true(is_ordered(vctrs::vec_slice(x, c(1, 3, 5))))
  expect_true(is_ordered(arrange(x, t)))
})

test_that("base assignment to the key or index gives a tibble", {
  x <- tsibble(
    t = rep(as.Date("2020-01-01") + 0:3, 2), k = rep(c("a", "b"), each = 4),
    y = 1:8, key = k, index = t)
  day <- as.Date("2020-01-02")
  expect_tibble <- function(x) expect_identical(class(x), class(tibble()))

  res <- x; res[["t"]] <- day; expect_tibble(res)
  res <- x; res["t"] <- day; expect_tibble(res)
  res <- x; res[1, "t"] <- day; expect_tibble(res)
  res <- x; res[, "t"] <- day; expect_tibble(res)
  res <- x; res[["k"]] <- "a"; expect_tibble(res)
  res <- x; res[["t"]] <- NULL; expect_tibble(res)
  res <- x; res[9, ] <- x[1, ]; expect_tibble(res)

  res <- x; res[["y"]] <- 8:1; expect_identical(res, dplyr::mutate(x, y = 8:1))
  res <- x; res["y"] <- 8:1; expect_identical(res, dplyr::mutate(x, y = 8:1))
  res <- x; res[1, "y"] <- 9L; expect_s3_class(res, "tbl_ts")
  res <- x; res["z"] <- 1; expect_s3_class(res, "tbl_ts")
  res <- x; res[x$y > 4, "y"] <- 0L; expect_s3_class(res, "tbl_ts")
})

test_that("vctrs functions that repeat key and index pairs give a tibble", {
  x <- tsibble(t = as.Date("2020-01-01") + 0:3, y = 1:4, index = t)
  expect_identical(vctrs::vec_c(x, x), vctrs::vec_rbind(as_tibble(x), as_tibble(x)))
  expect_false(is_tsibble(vctrs::vec_rbind(x, x)))
  expect_false(is_tsibble(vctrs::vec_slice(x, c(1, 1))))
  expect_s3_class(vctrs::vec_rbind(x[1:2, ], x[3:4, ]), "tbl_ts")
  expect_error(dplyr::bind_rows(x, x), "not a valid tsibble")
})

test_that("the ordering warning only names columns that exist", {
  x <- tsibble(t = 1:3, y = 1:3, index = t)
  expect_warning(x[3:1, ], "sort by `t` first", fixed = TRUE)
  x <- tsibble(t = 1:3, k = "a", y = 1:3, key = k, index = t)
  expect_warning(x[3:1, ], "sort by `k`, `t` first", fixed = TRUE)
})

test_that("vec_slice() keeps an irregular tsibble irregular", {
  x <- tsibble(t = as.Date("2020-01-01") + 0:3, y = 1:4, index = t, regular = FALSE)
  expect_false(is_regular(vctrs::vec_slice(x, 1:3)))
})
