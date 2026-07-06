# dumbr
### Create dumb data sets based on your own data.

Imagine one of the following:

* You have a coding problem and want to ask for help, but you cannot share your data because it contains sensitive information.
* You have sensitive data and want a dumb set to experiment with in a non-secure or not-allowed environment (for instance Posit/RStudio Cloud).
* You have level 1000 scientific integrity and want to build your analyses on a dumb set before looking at the real results.

`dumbr()` helps with this. It takes your data set and returns a new "dumb" one, *keeping formatting, values and distributions*. Because the dumb values come from your original data, each column's distribution is the same. By default the relationships **between** columns are broken (each column is shuffled independently), so a baseline table stays meaningful but a regression will not — unless you ask to keep specific relationships.

The point is that you can write and test your code against dumb data and simply switch to the real data when you are ready.

### Installation

```r
# install.packages("remotes")
remotes::install_github("reitancorp/dumbr")
```

### Usage

```r
library(dumbr)

df <- data.frame(
  id    = 1:6,
  group = rep(c("a", "b"), each = 3),
  score = c(10, 12, 9, 20, 22, 19)
)

# Independent shuffle: distributions kept, relationships broken
dumbr(df, seed = 1)

# Make a bigger dumb set (values are sampled with replacement)
dumbr(df, n = 100, seed = 1)

# Keep the id <-> score relationship, break everything else
dumbr(df, keep_together = c("id", "score"), seed = 1)

# Shuffle within each group, preserving group-level structure
dumbr(df, by = "group", seed = 1)

# Keep a column exactly as-is (e.g. a category you need intact)
dumbr(df, keep_as_is = "group", seed = 1)

# Drop sensitive columns entirely
dumbr(df, sens_cols = "id", seed = 1)

# Generate brand-new numeric values instead of reusing originals
dumbr(df, method = "synthetic", jitter = TRUE, sens_cols = "id", seed = 1)
```

#### Check that it worked

`dumbr_check()` compares the original with its dumb copy and reports whether the
distributions were preserved, whether the relationships were broken, and how
many real rows survived intact:

```r
dumbr_check(df, seed = 1)             # dumb it and check
dumbr_check(df, dumbr(df, seed = 1))  # or check a specific dumb set
#> max |correlation|:  original 0.82  ->  dumb 0.04
```

#### Files and directories

For multi-file projects you can dumb data straight from disk:

```r
# One file -> writes patients_dumb.csv next to it
dumbr_file("data/patients.csv", sens_cols = "ssn", seed = 1)

# A whole folder -> writes to data_dumb/, keeping file names
dumbr_dir("data", sens_cols = "ssn", seed = 1)
```

`dumbr_file()` detects the format from the extension (`csv`, `tsv`, `txt`, `rds`;
`xlsx`/`xls` via **readxl**/**writexl**; `sav`/`dta` via **haven**;
`parquet`/`pq` via **nanoparquet**, or **arrow** if you have it). Both helpers
pass extra arguments straight through to `dumbr()`.

#### Telling dumb data apart from the real thing

Mixing up fake and real data can be disastrous, so every result is **marked**:

* An in-data marker column (`dumb = TRUE`, the first column) that survives export
  to CSV and other flat files. Rename it with `mark = "is_fake"`, or switch it
  off with `mark = FALSE`.
* File outputs get a `_dumb` suffix, and directory outputs go to a `_dumb`
  folder.

```r
dumbr(df, seed = 1)              # first column is `dumb = TRUE`
dumbr(df, seed = 1, mark = FALSE)  # no marker column
```

Check the mark before trusting data as real — works on objects and files:

```r
is_dumb(dumbr(df))        # TRUE
is_dumb(df)               # FALSE
is_dumb("data/patients_dumb.csv")  # TRUE, without loading the whole file
stopifnot(!is_dumb(data)) # guard a real analysis
```

### Options at a glance

| Argument | What it does |
|---|---|
| `n` | Number of rows in the result (sampled with replacement when larger than the input). |
| `method` | `"shuffle"` (reuse values) or `"synthetic"` (draw new values from each column's distribution). |
| `by` | Shuffle/synthesise **within** these groups, keeping group-level structure. |
| `keep_together` | Column names to shuffle as a block, so their mutual relationships survive. |
| `keep_as_is` | Column names to copy through unchanged (a key/category you need intact). |
| `sens_cols` | Column names to drop before processing. |
| `jitter` | For `method = "synthetic"`: add distribution-scaled noise to numeric columns so exact original values are unlikely to appear. |
| `seed` | Reproducible output. |
| `secure` | Seed from true randomness (random.org) via the **random** package, with a base-R fallback. |
| `mark` | Stamp the result as dumb data. `TRUE` (default) adds a `dumb` marker column; a string renames it; `FALSE` disables it. |

### Notes

* With `method = "shuffle"` the function does **not** create new values — it reuses those already in the data. Individual values can therefore still contain sensitive information (names, social security numbers, …). Drop such columns with `sens_cols`, or use `method = "synthetic"` for numeric columns.
* If you request more rows than the original data has, values are sampled with replacement, so duplicates appear. Consider this for ID variables, dates and so on.
* For generating entirely new variables, the [`wakefield`](https://cran.r-project.org/package=wakefield) package (great name) pairs well with `dumbr`.
