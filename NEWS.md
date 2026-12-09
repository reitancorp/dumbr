# dumbr 0.4.0 (development)

## New in this release

* Wording: the documentation now says *safer*, not *safe*, and *de-identified*
  rather than *anonymised*, and the README has a section on the user's
  responsibility: how much protection the methods give depends on the data,
  and each user has to judge whether they are useful and sufficient.

* `dumbr_meta()` describes a data set without including its data values, so you can
  hand the description to a colleague or a coding agent instead of the data.
  It reports names, types, missingness, rounded 5th–95th percentiles (never the
  exact min/max), category levels only when each has at least `k`
  observations, dates coarsened to month or year, identifier and free-text
  columns by pattern or length, key candidates and, for several tables, the
  columns that join them. `print()` gives Markdown ready to paste into a prompt;
  `dumbr_meta_write()` saves it as `.md` or `.json`. Accepts a data frame, a
  named list of data frames, a file or a directory.
* `dumbr_from_meta()` turns a description into fully synthetic data — no real
  value is used — so code written from the description can be run. Shared key
  columns are drawn from a common pool so tables still join.

# dumbr 0.3.0

## New in this release

* `id_cols=` pseudonymises identifier columns instead of shuffling them: each
  distinct value is replaced by a stable, information-free code (numeric IDs
  become opaque integers, other IDs random-looking codes). The mapping is
  deterministic given `seed`, so the same value always yields the same code —
  across columns, files and runs — keeping joins and repeated-ID (panel)
  structure intact while removing the original values. Pass the same `seed` to
  each file to anonymise a multi-file project consistently. Uses a dependency
  -free base-R hash.
* `method = "uniform"` draws each column uniformly from its *distinct* values,
  keeping only the set of possible values and discarding their frequencies. It
  is the strongest of the three scramblers — it breaks the marginal
  distribution as well as the relationships between columns. `jitter` works with
  it too.

# dumbr 0.2.0

## New in this release

* `is_dumb()` checks whether an object or a data file is marked as dumb data —
  the companion to `mark`, e.g. `stopifnot(!is_dumb(data))`.
* `keep_as_is=` copies chosen columns through unchanged (a key or category you
  need intact), under either method.
* `dumbr_check()` compares an original data set with its dumb copy and reports
  whether distributions were preserved, whether relationships were broken, and
  how many real rows survived intact.

## Bug fixes

* The core column shuffle was indexing its randomisation matrix incorrectly,
  which silently returned the wrong number of rows and under-shuffled the data.
  The shuffle is now a correct per-column resample.
* Requesting more rows than the input (`n > nrow(x)`) is no longer silently
  capped; values are sampled with replacement (or you get a clear error if
  `replace = FALSE`).
* `by=` no longer drops rows whose grouping value is `NA` (they now form their
  own group).

## New features

* `method = "synthetic"` draws brand new values from each column's
  distribution, with `jitter = TRUE` adding distribution-scaled noise to
  numeric/date columns so exact original values are unlikely to appear.
  Synthetic output preserves observed frequencies *and* the rate of missing
  values.
* `by=` shuffles/synthesises within groups, preserving group-level structure.
* `keep_together=` shuffles a set of columns as a block so their mutual
  relationships survive.
* `seed=` for reproducible output; `secure=` to seed from random.org via the
  **random** package, with a base-R fallback.
* `mark` (default `TRUE`) stamps results as dumb data with a `dumb` marker
  column (an attribute for matrices) so they cannot be mistaken for real data.
* Column classes are preserved (factors, dates, integer vs double), and the
  input class round-trips (`data.frame`, tibble, `matrix`).
* New `dumbr_file()` anonymises a data file on disk and `dumbr_dir()` a whole
  directory, supporting csv/tsv/txt, rds, xlsx/xls (**readxl**/**writexl**),
  sav/dta (**haven**) and parquet (**nanoparquet** or **arrow**).

## Internal

* Core rewritten in base R; `dplyr`/`magrittr` are no longer dependencies.
* Added a `testthat` suite; package passes `R CMD check` cleanly.
