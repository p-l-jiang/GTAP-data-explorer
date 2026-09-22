## ---------------------------------------------------------------------------
##  extract.R -- batch conversion of GEMPACK output into tidy data
##
##  For the parts of the workflow that should not involve a human at all:
##  turning a RunDynam run directory into CSVs (or a database table, or a
##  parquet file) with one command.
##
##  Usage from the shell:
##      Rscript scripts/extract.R <run_directory> <output_directory>
##
##  Or source the file and call the functions directly.
## ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(HARr)
})

source(file.path("R", "dictionary.R"))
source(file.path("R", "har_utils.R"))

## --- One HAR file -> a list of tidy data frames ----------------------------

har_tidy <- function(path, headers = NULL) {
  dat <- HARr::read_har(path, toLowerCase = TRUE)
  if (!is.null(headers)) dat <- dat[intersect(tolower(headers), names(dat))]
  out <- lapply(names(dat), function(cd) {
    x <- dat[[cd]]
    if (is.character(x)) return(NULL)
    df <- har_long(x, cd, value_name = "value")
    df$header <- toupper(cd)
    df$variable <- header_info(cd)$label
    df
  })
  stats::setNames(out[!vapply(out, is.null, logical(1))],
                  names(dat)[!vapply(out, is.null, logical(1))])
}

## --- One SL4 file -> one long data frame of every variable -----------------

sl4_tidy <- function(path, variables = NULL, total_only = TRUE) {
  sol <- read_sl4_file(path)
  if (!is.null(variables)) sol <- sol[intersect(tolower(variables), names(sol))]
  rows <- lapply(names(sol), function(v) {
    x <- sol[[v]]
    df <- har_long(x, "", value_name = "value")
    if (total_only && "SUBTOTAL" %in% names(df)) {
      df <- df[grepl("^total$", tolower(df$SUBTOTAL)), , drop = FALSE]
    }
    if (!nrow(df)) return(NULL)
    ## fold the dimension columns into one descriptive key so that variables
    ## with different dimensionality can live in the same long table
    dim_cols <- setdiff(names(df), c("value", grep(" name$", names(df), value = TRUE)))
    key <- if (length(dim_cols)) do.call(paste, c(df[dim_cols], sep = ".")) else ""
    lab <- {
      nm <- grep(" name$", names(df), value = TRUE)
      if (length(nm)) do.call(paste, c(df[nm], sep = " / ")) else ""
    }
    data.frame(variable = v,
               description = var_label(v, with_code = FALSE),
               units = var_units(v),
               elements = key,
               labels = lab,
               value = df$value,
               stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

## --- A whole RunDynam run --------------------------------------------------

#' Collect every solution file in a directory into one panel.
#'
#' RunDynam writes one solution per period. If the file names carry the year
#' (for example run2025.sl4, run2026.sl4) the digits are lifted into a `period`
#' column so the result is ready to plot or regress on directly.
collect_run <- function(run_dir, variables = NULL, pattern = "[.]sl4$") {
  fs <- list.files(run_dir, pattern = pattern, ignore.case = TRUE, full.names = TRUE)
  if (!length(fs)) stop("No solution files found in ", run_dir)
  rows <- lapply(fs, function(f) {
    message("Reading ", basename(f))
    df <- sl4_tidy(f, variables)
    if (is.null(df)) return(NULL)
    df$file <- basename(f)
    yr <- regmatches(basename(f), regexpr("[0-9]{4}", basename(f)))
    df$period <- if (length(yr)) as.integer(yr) else NA_integer_
    df
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  out <- do.call(rbind, rows)
  out[order(out$variable, out$period, out$elements), , drop = FALSE]
}

## --- Command line ----------------------------------------------------------

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  run_dir <- if (length(args) >= 1) args[1] else "."
  out_dir <- if (length(args) >= 2) args[2] else file.path(run_dir, "tidy")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  for (f in list.files(run_dir, pattern = "[.](har|prm)$", ignore.case = TRUE,
                       full.names = TRUE)) {
    message("Reading ", basename(f))
    tid <- har_tidy(f)
    stem <- tools::file_path_sans_ext(basename(f))
    for (h in names(tid)) {
      utils::write.csv(tid[[h]],
                       file.path(out_dir, sprintf("%s_%s.csv", stem, toupper(h))),
                       row.names = FALSE)
    }
  }

  sl4s <- list.files(run_dir, pattern = "[.]sl4$", ignore.case = TRUE)
  if (length(sl4s)) {
    panel <- collect_run(run_dir)
    utils::write.csv(panel, file.path(out_dir, "solution_panel.csv"), row.names = FALSE)
    message("Wrote solution_panel.csv with ", nrow(panel), " rows.")
  }
  message("Done. Output in ", normalizePath(out_dir))
}
