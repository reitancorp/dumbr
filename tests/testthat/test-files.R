make_df <- function(nr = 20) {
  data.frame(id = seq_len(nr), grp = rep(c("x", "y"), length.out = nr),
             val = as.numeric(seq_len(nr)), stringsAsFactors = FALSE)
}

test_that("dumbr_file round-trips a csv and drops sens_cols", {
  dir <- withr::local_tempdir()
  src <- file.path(dir, "data.csv")
  write.csv(make_df(20), src, row.names = FALSE)

  out <- dumbr_file(src, seed = 1, sens_cols = "id", quiet = TRUE)
  expect_true(file.exists(out))
  expect_equal(basename(out), "data_dumb.csv")

  res <- read.csv(out)
  expect_equal(nrow(res), 20)
  expect_false("id" %in% names(res))
  # the dumb marker survives the trip through csv
  expect_true("dumb" %in% names(res))
  expect_true(all(res$dumb))
})

test_that("dumbr_file honours n and writes rds", {
  dir <- withr::local_tempdir()
  src <- file.path(dir, "d.rds")
  saveRDS(make_df(10), src)

  out <- dumbr_file(src, n = 25, seed = 1, quiet = TRUE)
  expect_equal(nrow(readRDS(out)), 25)
})

test_that("dumbr_file refuses to overwrite unless asked", {
  dir <- withr::local_tempdir()
  src <- file.path(dir, "data.csv")
  write.csv(make_df(10), src, row.names = FALSE)

  dumbr_file(src, seed = 1, quiet = TRUE)
  expect_error(dumbr_file(src, seed = 1, quiet = TRUE), "exists")
  expect_silent(dumbr_file(src, seed = 1, overwrite = TRUE, quiet = TRUE))
})

test_that("dumbr_file errors on a missing file", {
  expect_error(dumbr_file("nope.csv"), "not found")
})

test_that("is_dumb detects marked files", {
  dir <- withr::local_tempdir()
  real <- file.path(dir, "real.csv")
  write.csv(make_df(10), real, row.names = FALSE)
  expect_false(is_dumb(real))

  dumb <- dumbr_file(real, seed = 1, quiet = TRUE)
  expect_true(is_dumb(dumb))

  expect_error(is_dumb(file.path(dir, "missing.csv")), "not found")
})

test_that("dumbr_file preserves column names with spaces", {
  dir <- withr::local_tempdir()
  src <- file.path(dir, "data.csv")
  d <- data.frame(a = 1:3, b = 4:6)
  names(d) <- c("my col", "b")
  write.csv(d, src, row.names = FALSE)

  out <- dumbr_file(src, seed = 1, mark = FALSE, quiet = TRUE)
  expect_true("my col" %in% names(read.csv(out, check.names = FALSE)))
})

test_that("dumbr_file round-trips parquet when a backend is available", {
  skip_if_not(.dumbr_parquet_pkg() != "", "no parquet backend installed")
  dir <- withr::local_tempdir()
  src <- file.path(dir, "data.parquet")
  .dumbr_write_parquet(make_df(15), src)

  out <- dumbr_file(src, seed = 1, sens_cols = "id", quiet = TRUE)
  expect_equal(basename(out), "data_dumb.parquet")
  res <- .dumbr_read_parquet(out)
  expect_equal(nrow(res), 15)
  expect_false("id" %in% names(res))
  expect_true(all(res$dumb))
})

test_that("dumbr_dir processes every file and returns a summary", {
  dir <- withr::local_tempdir()
  write.csv(make_df(10), file.path(dir, "a.csv"), row.names = FALSE)
  write.csv(make_df(8),  file.path(dir, "b.csv"), row.names = FALSE)
  saveRDS(make_df(5),    file.path(dir, "c.rds"))

  res <- dumbr_dir(dir, seed = 1, quiet = TRUE)
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 3)
  expect_true(all(res$status == "ok"))
  expect_setequal(sort(res$rows), c(5, 8, 10))
  expect_true(all(file.exists(res$output)))
})

test_that("dumbr_dir ignores previously generated dumb files", {
  dir <- withr::local_tempdir()
  write.csv(make_df(10), file.path(dir, "a.csv"), row.names = FALSE)
  write.csv(make_df(10), file.path(dir, "a_dumb.csv"), row.names = FALSE)

  res <- dumbr_dir(dir, output_dir = file.path(dir, "out"), seed = 1, quiet = TRUE)
  expect_equal(nrow(res), 1)
  expect_equal(basename(res$input), "a.csv")
})

test_that("dumbr_dir warns when nothing matches", {
  dir <- withr::local_tempdir()
  expect_warning(res <- dumbr_dir(dir, quiet = TRUE), "No matching")
  expect_equal(nrow(res), 0)
})
