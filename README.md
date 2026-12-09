# dumbr
### A package to create (more) anonymous data

> **Disclaimer.** dumbr makes data *safer* to share, not *safe*. Whether it protects your data well enough depends on the data, and judging that is up to you. See [Your responsibility](#your-responsibility).

Imagine one of the following:

* You have a coding problem and want to ask for help, but you cannot share your data because it contains sensitive information.
* You have sensitive data and want a dumb set to experiment with in a non-secure or not-allowed environment (for instance a cloud platform or an AI service).
* You have level 1000 scientific integrity and want to build your analyses on a dumb set before looking at the real results.

`dumbr()` helps with this. It takes your data set and returns a new "dumb" one, *keeping formatting, values and distributions*. Because the dumb values come from your original data, each column's distribution is the same. By default the relationships **between** columns are broken (each column is shuffled independently), so a baseline table stays meaningful but a regression will not — unless you ask to keep specific relationships.

The point is that you can write and test your code against dumb data and simply switch to the real data when you are ready.

### Describe your data instead of sharing it

Often a colleague or a coding agent does not need your data at all, only to know what it looks like. `dumbr_meta()` produces that description without any data values:

```r
meta <- dumbr_meta(list(patients = patients, admissions = admissions))
meta                                   # Markdown, ready to paste into a prompt
dumbr_meta_write(meta, "data_description.md")
```

It is built to reduce the risk of revealing individuals through the metadata: ranges are rounded 5th–95th percentiles rather than min/max, category levels are named only when each has at least `k` (default 10) observations, dates are shown by month, and identifiers and free text are described by their pattern (`99999999-9999`) or length. Columns shared between tables are reported as possible joins.

`dumbr_from_meta(meta, n = 200)` then generates fully synthetic data from the description — no real value is used — so the code an agent writes can be run before it ever touches the real data.

Whether even aggregated metadata may leave a secure environment depends on your data-use agreements; check them.

### Your responsibility

dumbr makes data and metadata *safer* to share; it does not make them *safe*. How much protection the methods give depends entirely on your data: its size, rare values and rare combinations of values, how the result could be linked with other sources, and who will receive it. Shuffled data reuse real values, small data sets are easy to re-identify, and even aggregated metadata can reveal individuals. The output may still be personal data under the GDPR.

It is therefore up to each user to judge whether these methods are useful and sufficiently protective for their data at all, and to follow the data-use agreements, ethical approvals and advice from their data protection officer that apply. dumbr comes with no warranty (see the licence).

### Installation

```r
# install.packages("remotes")
remotes::install_github("reitancorp/dumbr")
```

### A quick example

```r
library(dumbr)

df <- data.frame(
  age   = c(31, 45, 27, 52, 39, 44),
  spend = c(120, 340, 90, 510, 260, 300)
)

dumbr(df, seed = 1, mark = FALSE)
#>   age spend
#> 1  31    90
#> 2  52   340
#> 3  27   300
#> 4  44   510
#> 5  45   120
#> 6  39   260
```

Every column still holds exactly its original values, so summaries match — but
the strong `age`–`spend` link is gone, so the data is safer to share.
`dumbr_check()` confirms both at once:

```r
dumbr_check(df, seed = 1)
#> Distributions preserved:  age exact, spend exact
#> max |correlation|:  original 0.98  ->  dumb 0.32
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

# Pseudonymise an identifier: opaque codes that still join and repeat correctly
dumbr(df, id_cols = "id", seed = 1)

# Generate brand-new numeric values instead of reusing originals
dumbr(df, method = "synthetic", jitter = TRUE, sens_cols = "id", seed = 1)

# Strongest scramble: draw uniformly from each column's distinct values,
# discarding the distribution as well as the relationships
dumbr(df, method = "uniform", seed = 1)
```

### How the de-identification works

A `dumbr()` call combines two ideas. First it **scrambles values** with a
`method`, breaking the links between columns so the data is safer to share — the
three methods trade realism for protection:

| `method` | What it does | Reach for it when |
|---|---|---|
| `"shuffle"` (default) | reorders each column on its own — same values, same distribution, links broken | you want the most realistic dummy set |
| `"synthetic"` | resamples each column's distribution (add `jitter` for brand-new numbers) | verbatim original values must not appear |
| `"uniform"` | draws evenly from each column's *distinct* values, dropping the distribution too | you want the strongest scramble and don't need realism |

Then it lets you **protect specific columns** from the scramble: `keep_together`
and `by` *preserve* chosen relationships, `keep_as_is` copies a column through
untouched, `id_cols` *pseudonymises* an identifier into opaque but join-stable
codes (see below), and `sens_cols` drops a column entirely.

#### Check that it worked

`dumbr_check()` compares the original with its dumb copy and reports whether the
distributions were preserved, whether the relationships were broken, and how
many real rows survived intact:

```r
dumbr_check(df, seed = 1)             # dumb it and check
dumbr_check(df, dumbr(df, seed = 1))  # or check a specific dumb set
#> max |correlation|:  original 0.82  ->  dumb 0.04
```

#### Pseudonymising identifiers

The scramble methods *break* row identity; sometimes you instead want to *keep*
the identity but strip its meaning — an opaque key that still joins across tables
and repeats correctly within a panel. `id_cols` pseudonymises: every distinct
value is replaced by a stable, information-free code (numeric IDs become opaque
integers, text IDs become random codes), missing values stay missing, and the
mapping is deterministic given `seed`.

```r
dumbr(patients, id_cols = "pid", seed = 7)  # "A7X" -> 94a06d5da4c3bc94
dumbr(visits,   id_cols = "pid", seed = 7)  # "A7X" -> 94a06d5da4c3bc94 (same!)
```

Because the code depends only on the value and the seed, **passing the same
`seed` to every file keeps joins working across a whole multi-file project** —
so a pseudonymised `dumbr_dir()` run stays relationally intact. Unlike a shuffled
value, a pseudonym does not reuse the original value, so it is better suited to
direct identifiers (names, SSNs, …) than shuffling. Note that the `seed` works as
a key: anyone who has it can recompute the code for any candidate value, and
identifiers such as personal identity numbers can be enumerated. Keep the seed
secret, and remember that pseudonymised data usually remain personal data.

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
| `method` | `"shuffle"` (reuse values), `"synthetic"` (resample each column's distribution), or `"uniform"` (draw evenly from each column's distinct values, dropping the distribution). |
| `by` | Shuffle/synthesise **within** these groups, keeping group-level structure. |
| `keep_together` | Column names to shuffle as a block, so their mutual relationships survive. |
| `keep_as_is` | Column names to copy through unchanged (a key/category you need intact). |
| `id_cols` | Identifier columns to pseudonymise: stable, information-free codes that preserve joins and repeated-ID structure (same value, same seed → same code, across files). |
| `sens_cols` | Column names to drop before processing. |
| `jitter` | For `method = "synthetic"`: add distribution-scaled noise to numeric columns so exact original values are unlikely to appear. |
| `seed` | Reproducible output. |
| `secure` | Seed from true randomness (random.org) via the **random** package, with a base-R fallback. |
| `mark` | Stamp the result as dumb data. `TRUE` (default) adds a `dumb` marker column; a string renames it; `FALSE` disables it. |

### Notes

* With `method = "shuffle"` the function does **not** create new values — it reuses those already in the data. Individual values can therefore still contain sensitive information (names, social security numbers, …). Drop such columns with `sens_cols`, or use `method = "synthetic"` for numeric columns.
* If you request more rows than the original data has, values are sampled with replacement, so duplicates appear. Consider this for ID variables, dates and so on.
* For generating entirely new variables, the [`wakefield`](https://cran.r-project.org/package=wakefield) package (great name) pairs well with `dumbr`.
