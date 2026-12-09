#' Create dumb copies of every data file in a directory
#'
#' Applies [dumbr_file()] to each matching data file in a directory. Useful for
#' multi-file projects where you want a full de-identified copy of a data folder to
#' develop against.
#'
#' By default the dumb files are written to `output_dir` (a sibling folder
#' named `"<input_dir>_dumb"` if not given), keeping the original file names so
#' code that reads them keeps working after you switch the path. Each file is
#' also stamped with a `dumb` marker column (via [dumbr()]), so the fakes stay
#' identifiable even if a single file is copied out of the folder.
#'
#' @param input_dir Directory to read data files from.
#' @param output_dir Directory to write dumb files to. Defaults to
#'   `paste0(input_dir, "_dumb")`. Created if it does not exist.
#' @param pattern Regular expression of file names to include. Defaults to the
#'   supported data extensions (csv, tsv, tab, txt, rds, xlsx, xls, sav, dta,
#'   parquet, pq).
#' @param recursive Recurse into sub-directories (mirroring the tree in
#'   `output_dir`). Defaults to `FALSE`.
#' @param ... Passed on to [dumbr_file()] / [dumbr()] (e.g. `n`, `seed`,
#'   `method`, `sens_cols`).
#' @param overwrite Overwrite existing output files. Defaults to `FALSE`.
#' @param quiet Suppress per-file messages. Defaults to `FALSE`.
#'
#' @return A `data.frame` (one row per file) with columns `input`, `output`,
#'   `rows` and `status` (`"ok"` or an error message), returned invisibly.
#'
#' @examples
#' \dontrun{
#' # Dumb the whole data folder into data_dumb/, dropping an id column
#' dumbr_dir("data", seed = 1, sens_cols = "patient_id")
#' }
#'
#' @export
dumbr_dir <- function(input_dir, output_dir = NULL,
                      pattern = "\\.(csv|tsv|tab|txt|rds|xlsx|xls|sav|dta|parquet|pq)$",
                      recursive = FALSE, ..., overwrite = FALSE, quiet = FALSE) {
  if (!dir.exists(input_dir)) stop("Directory not found: ", input_dir, call. = FALSE)
  output_dir <- output_dir %||% paste0(sub("/+$", "", input_dir), "_dumb")

  files <- list.files(input_dir, pattern = pattern, recursive = recursive,
                      full.names = FALSE, ignore.case = TRUE)
  # never treat previously generated dumb files as fresh input
  files <- files[!grepl("_dumb\\.", files)]

  if (length(files) == 0L) {
    warning("No matching data files found in ", input_dir, ".", call. = FALSE)
    return(invisible(.dumbr_dir_result(character(), character(),
                                       integer(), character())))
  }

  in_paths  <- file.path(input_dir, files)
  out_paths <- file.path(output_dir, files)
  rows   <- integer(length(files))
  status <- character(length(files))

  for (i in seq_along(files)) {
    dir.create(dirname(out_paths[i]), recursive = TRUE, showWarnings = FALSE)
    n_written <- tryCatch({
      dumbr_file(in_paths[i], output = out_paths[i], ...,
                 overwrite = overwrite, quiet = quiet)
      status[i] <- "ok"
      nrow(.dumbr_read(out_paths[i], .dumbr_ext(out_paths[i])))
    }, error = function(e) {
      if (!quiet) message("dumbr: skipped ", in_paths[i], " (", conditionMessage(e), ")")
      status[i] <<- conditionMessage(e)
      NA_integer_
    })
    rows[i] <- n_written
  }

  out <- .dumbr_dir_result(in_paths, out_paths, rows, status)
  n_ok <- sum(status == "ok")
  if (!quiet) message("dumbr: ", n_ok, "/", length(files),
                      " file(s) written to ", output_dir)
  invisible(out)
}

#' @noRd
.dumbr_dir_result <- function(input, output, rows, status) {
  data.frame(input = input, output = output, rows = rows, status = status,
             stringsAsFactors = FALSE)
}
