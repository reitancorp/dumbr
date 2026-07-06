make_corr_df <- function(nr = 200) {
  x <- rnorm(nr, 100, 15)
  data.frame(
    x   = x,
    y   = x * 0.8 + rnorm(nr, 0, 5),   # strongly correlated with x
    grp = sample(c("a", "b", "c"), nr, replace = TRUE),
    id  = seq_len(nr)
  )
}

test_that("check reports preserved marginals and broken correlations", {
  df <- make_corr_df()
  res <- dumbr_check(df, seed = 1)
  expect_s3_class(res, "dumbr_check")
  expect_true(all(res$marginals$status == "exact"))          # shuffle keeps them
  expect_gt(res$relationships$max_before, 0.7)               # x~y strong before
  expect_lt(res$relationships$max_after, 0.3)                # broken after
})

test_that("check sees relationships kept by keep_together", {
  df <- make_corr_df()
  res <- dumbr_check(df, keep_together = c("x", "y"), seed = 1)
  expect_gt(res$relationships$max_after, 0.7)                # x~y survives
})

test_that("check counts rows that survive intact", {
  df <- make_corr_df()
  res <- dumbr_check(df, seed = 1)
  expect_type(res$privacy$identical_rows, "integer")
  expect_lt(res$privacy$fraction, 0.1)                       # few survive
})

test_that("check ignores dropped and marker columns", {
  df <- make_corr_df()
  res <- dumbr_check(df, sens_cols = "id", seed = 1)
  expect_false("id" %in% res$columns$shared)
  expect_true("id" %in% res$columns$dropped)
  expect_true("dumb" %in% res$columns$marker)
})

test_that("check flags approximate marginals for synthetic/jitter", {
  df <- make_corr_df()
  res <- dumbr_check(df, method = "synthetic", jitter = TRUE, seed = 1)
  expect_true(any(res$marginals$status == "approx"))
})

test_that("check accepts an explicit dumb set and handles too-few numerics", {
  df <- data.frame(a = 1:20, g = rep(c("x", "y"), 10), stringsAsFactors = FALSE)
  res <- dumbr_check(df, dumbr(df, seed = 1))
  expect_equal(res$rows[["original"]], 20)
  expect_true(is.na(res$relationships$max_after))            # only 1 numeric col
})

test_that("check errors when the two sets share no columns", {
  a <- data.frame(x = 1:5)
  b <- data.frame(y = 1:5)
  expect_error(dumbr_check(a, b), "share no columns")
})

test_that("print returns its input invisibly", {
  df <- make_corr_df(50)
  res <- dumbr_check(df, seed = 1)
  expect_output(print(res), "dumbr check")
  expect_invisible(print(res))
})
