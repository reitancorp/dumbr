make_patients <- function(nr = 300) {
  set.seed(42)
  data.frame(
    pnr   = sprintf("19%06d-%04d", sample(1e5:9e5, nr), sample(1000:9999, nr)),
    age   = c(round(rnorm(nr - 1, 65, 10)), 104),               # one extreme value
    sex   = sample(c("F", "M"), nr, replace = TRUE),
    site  = c(sample(c("Danderyd", "Solna", "Huddinge"), nr - 2, replace = TRUE), "Visby", "Kiruna"),
    adm   = as.Date("2020-01-01") + sample(0:700, nr, replace = TRUE),
    smoker = sample(c(TRUE, FALSE, NA), nr, replace = TRUE),
    note  = replicate(nr, paste(sample(letters, 45, replace = TRUE), collapse = "")),
    stringsAsFactors = FALSE
  )
}

test_that("meta describes columns without leaking values", {
  df <- make_patients()
  m <- dumbr_meta(df)
  expect_s3_class(m, "dumbr_meta")
  txt <- paste(format(m), collapse = "\n")
  expect_false(grepl("104", txt))                     # no exact maximum
  expect_false(grepl("Visby|Kiruna", txt))            # rare levels not named
  expect_true(grepl("Danderyd", txt))                 # common levels named
  expect_false(any(vapply(df$pnr[1:20], grepl, TRUE, x = txt, fixed = TRUE)))  # no identifiers
  expect_true(grepl("`99999999-9999`", txt))          # pattern instead
  expect_false(grepl("2020-01-0[1-9]", txt))          # dates coarsened to month
  cols <- m$tables$data$columns
  note <- cols[[which(vapply(cols, `[[`, "", "name") == "note")]]
  expect_identical(note$role, "free text")
})

test_that("rare levels are counted, not named", {
  df <- make_patients()
  site <- dumbr_meta(df)$tables$data$columns[[4]]
  expect_equal(site$rare_levels$n_levels, 2)
  expect_setequal(names(site$levels), c("Danderyd", "Solna", "Huddinge"))
})

test_that("joins are reported for shared columns", {
  a <- data.frame(id = 1:50, x = rnorm(50))
  b <- data.frame(id = c(1:40, 101:110), y = rnorm(50))
  m <- dumbr_meta(list(persons = a, visits = b))
  expect_length(m$joins, 1)
  expect_equal(m$joins[[1]]$match_from_pct, 80)
  expect_true(grepl("Possible joins", paste(format(m), collapse = "\n")))
})

test_that("synthetic data from meta matches the description but no real values", {
  df <- make_patients()
  m <- dumbr_meta(df)
  s <- dumbr_from_meta(m, n = 500, seed = 1)
  expect_equal(nrow(s), 500)
  expect_true(all(names(df) %in% names(s)))
  expect_true("dumb" %in% names(s))
  expect_s3_class(s$adm, "Date")
  expect_true(all(s$age >= m$tables$data$columns[[2]]$p05 & s$age <= m$tables$data$columns[[2]]$p95, na.rm = TRUE))
  expect_length(intersect(s$pnr, df$pnr), 0)
  expect_true(all(grepl("^[0-9]{8}-[0-9]{4}$", s$pnr)))
  expect_setequal(unique(s$sex), c("F", "M"))
})

test_that("synthetic tables can still be joined", {
  a <- data.frame(id = 1:50, x = rnorm(50))
  b <- data.frame(id = rep(1:25, 2), y = rnorm(50))
  s <- dumbr_from_meta(dumbr_meta(list(persons = a, visits = b)), n = 50, seed = 1)
  expect_gt(mean(s$visits$id %in% s$persons$id), 0.9)
})

test_that("meta can be written as markdown and json", {
  m <- dumbr_meta(make_patients())
  md <- tempfile(fileext = ".md"); dumbr_meta_write(m, md)
  expect_true(any(grepl("^## data", readLines(md))))
  skip_if_not_installed("jsonlite")
  js <- tempfile(fileext = ".json"); dumbr_meta_write(m, js)
  expect_equal(jsonlite::fromJSON(js)$tables$data$rows, 300)
})
