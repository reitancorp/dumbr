make_df <- function(nr = 50) {
  data.frame(
    id    = seq_len(nr),
    group = rep(c("a", "b"), length.out = nr),
    score = as.numeric(seq_len(nr)),
    stringsAsFactors = FALSE
  )
}

test_that("output has the right shape and columns", {
  df <- make_df(20)
  out <- dumbr(df, seed = 1, mark = FALSE)
  expect_s3_class(out, "data.frame")
  expect_equal(dim(out), dim(df))
  expect_equal(names(out), names(df))
})

test_that("distributions are preserved but rows are reordered", {
  df <- make_df(50)
  out <- dumbr(df, seed = 1)
  # same multiset of values per column
  expect_equal(sort(out$score), sort(df$score))
  expect_equal(sort(out$id), sort(df$id))
  expect_equal(table(out$group), table(df$group))
  # relationships broken: id == score in the input, should mostly differ after
  expect_true(mean(out$id == out$score) < 0.5)
})

test_that("seed makes output reproducible", {
  df <- make_df(30)
  expect_identical(dumbr(df, seed = 42), dumbr(df, seed = 42))
})

test_that("n larger than nrow samples with replacement (the old bug)", {
  df <- make_df(5)
  out <- dumbr(df, n = 20, seed = 1)
  expect_equal(nrow(out), 20)
  expect_true(any(duplicated(out$id)))
})

test_that("n > nrow without replace is a clear error", {
  df <- make_df(5)
  expect_error(dumbr(df, n = 20, replace = FALSE), "replace")
})

test_that("keep_together preserves the joint relationship", {
  df <- make_df(40)
  out <- dumbr(df, keep_together = c("id", "score"), seed = 1)
  # id and score are equal in the input; block-shuffling keeps them paired
  expect_equal(out$id, out$score)
})

test_that("by shuffles within groups and keeps group sizes", {
  df <- make_df(40)
  out <- dumbr(df, by = "group", seed = 1)
  expect_equal(table(out$group), table(df$group))
  # every score stays within its group's value set
  in_a <- df$score[df$group == "a"]
  out_a <- out$score[out$group == "a"]
  expect_true(all(out_a %in% in_a))
})

test_that("by does not drop rows when the grouping value is NA", {
  df <- data.frame(g = c("a", "a", NA, "b", NA, "b"), v = 1:6,
                   stringsAsFactors = FALSE)
  out <- dumbr(df, by = "g", seed = 1, mark = FALSE)
  expect_equal(nrow(out), nrow(df))
  expect_equal(sum(is.na(out$g)), sum(is.na(df$g)))
})

test_that("sens_cols drops columns", {
  df <- make_df(10)
  out <- dumbr(df, sens_cols = "id", seed = 1, mark = FALSE)
  expect_false("id" %in% names(out))
  expect_equal(names(out), c("group", "score"))
})

test_that("sens_cols errors on unknown column", {
  expect_error(dumbr(make_df(10), sens_cols = "nope"), "not found")
})

test_that("synthetic method draws from the empirical distribution", {
  df <- make_df(100)
  out <- dumbr(df, method = "synthetic", seed = 1)
  expect_equal(nrow(out), 100)
  # without jitter, values are resampled originals
  expect_true(all(out$score %in% df$score))
})

test_that("synthetic with jitter produces new numeric values in range", {
  df <- make_df(100)
  out <- dumbr(df, method = "synthetic", jitter = TRUE, seed = 1)
  expect_true(all(out$score >= min(df$score) & out$score <= max(df$score)))
  # jitter should introduce values not present in the original
  expect_true(any(!(out$score %in% df$score)))
})

test_that("synthetic preserves missing values in the distribution", {
  df <- data.frame(x = c(1, 2, NA, 4, NA, 6, 7, NA, 9, 10))
  out <- dumbr(df, n = 400, method = "synthetic", seed = 1, mark = FALSE)
  # ~30% NA in the input should be reflected (roughly) in the output
  expect_gt(sum(is.na(out$x)), 0)
  expect_lt(abs(mean(is.na(out$x)) - 0.3), 0.1)
})

test_that("column classes are preserved", {
  df <- data.frame(
    i = 1:20L,
    d = as.double(1:20),
    f = factor(rep(c("x", "y"), 10)),
    dt = as.Date("2020-01-01") + 0:19,
    stringsAsFactors = FALSE
  )
  out <- dumbr(df, seed = 1)
  expect_type(out$i, "integer")
  expect_type(out$d, "double")
  expect_s3_class(out$f, "factor")
  expect_s3_class(out$dt, "Date")
  expect_equal(levels(out$f), levels(df$f))
})

test_that("input class round-trips (matrix and tibble)", {
  m <- matrix(1:12, ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  expect_true(is.matrix(dumbr(m, seed = 1)))

  skip_if_not_installed("tibble")
  tb <- tibble::as_tibble(make_df(10))
  expect_s3_class(dumbr(tb, seed = 1), "tbl_df")
})

test_that("results are marked as dumb data by default", {
  df <- make_df(10)
  out <- dumbr(df, seed = 1)
  expect_equal(names(out)[1], "dumb")   # marker is the first column
  expect_true(all(out$dumb))
  expect_type(out$dumb, "logical")
  expect_equal(ncol(out), ncol(df) + 1L)
})

test_that("mark = FALSE adds no marker and mark accepts a custom name", {
  df <- make_df(10)
  expect_false("dumb" %in% names(dumbr(df, seed = 1, mark = FALSE)))
  out <- dumbr(df, seed = 1, mark = "is_fake")
  expect_equal(names(out)[1], "is_fake")
  expect_true(all(out$is_fake))
})

test_that("marker collision with an existing column errors", {
  df <- make_df(10)
  df$dumb <- "real"
  expect_error(dumbr(df, seed = 1), "already exists")
})

test_that("matrices are marked with an attribute, not a column", {
  m <- matrix(1:12, ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  out <- dumbr(m, seed = 1)
  expect_true(is.matrix(out))
  expect_equal(ncol(out), 3L)
  expect_true(isTRUE(attr(out, "dumb")))
})

test_that("keep_as_is copies columns through verbatim", {
  df <- make_df(30)
  out <- dumbr(df, keep_as_is = "group", seed = 1, mark = FALSE)
  expect_identical(out$group, df$group)          # unchanged, original order
  expect_false(all(out$score == df$score))       # others still shuffled
})

test_that("keep_as_is works under the synthetic method too", {
  df <- make_df(30)
  out <- dumbr(df, method = "synthetic", keep_as_is = "id", seed = 1, mark = FALSE)
  expect_identical(out$id, df$id)
})

test_that("keep_as_is validates input", {
  df <- make_df(10)
  expect_error(dumbr(df, keep_as_is = "nope"), "not found")
  expect_error(dumbr(df, keep_as_is = "id", keep_together = c("id", "score")),
               "both")
})

test_that("is_dumb detects marked objects", {
  df <- make_df(10)
  expect_true(is_dumb(dumbr(df, seed = 1)))
  expect_false(is_dumb(df))
  expect_false(is_dumb(dumbr(df, seed = 1, mark = FALSE)))
  expect_true(is_dumb(dumbr(df, seed = 1, mark = "is_fake"), mark = "is_fake"))
})

test_that("is_dumb detects marked matrices", {
  m <- matrix(1:12, ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  expect_true(is_dumb(dumbr(m, seed = 1)))
  expect_false(is_dumb(m))
})

test_that("is_dumb rejects an unmarked column that happens to be named dumb", {
  df <- data.frame(dumb = c(TRUE, FALSE, TRUE), x = 1:3)
  expect_false(is_dumb(df))  # not all TRUE
})

test_that("column names with spaces are preserved", {
  df <- data.frame(a = 1:5, b = 6:10)
  names(df) <- c("my col", "another one")
  out <- dumbr(df, seed = 1, mark = FALSE)
  expect_equal(names(out), c("my col", "another one"))
})

test_that("non-data input errors", {
  expect_error(dumbr(1:10), "data.frame")
  expect_error(dumbr("hello"), "data.frame")
})
