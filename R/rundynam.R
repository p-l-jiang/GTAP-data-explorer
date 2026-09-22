## ---------------------------------------------------------------------------
##  rundynam.R
##
##  Understanding a RunDynam results folder.
##
##  RunDynam names every output file <stream>-<year>.<ext> or, for files that
##  span an interval, <prefix>-<stream>-<from>-<to>.<ext>. The stream name
##  accumulates as you move down the three runs, so the number of segments
##  identifies the run:
##
##      bs1b                 one segment    Base case
##      bs1b-br1r            two segments   Rerun (base re-solved over the
##                                          policy years, same closure as the
##                                          policy run)
##      bs1b-br1r-pl1p       three segments Policy run
##
##  The policy result is the deviation of the policy run from the RERUN, not
##  from the base. That is the whole reason the rerun exists.
## ---------------------------------------------------------------------------

RD_ROLES <- c("Base", "Rerun", "Policy")

#' Index every file in a RunDynam results folder without reading any of them.
rd_index <- function(dir) {
  if (!dir.exists(dir)) return(NULL)
  fs <- list.files(dir, full.names = TRUE, recursive = FALSE)
  fs <- fs[!dir.exists(fs)]
  if (!length(fs)) return(NULL)

  base <- basename(fs)
  stem <- tools::file_path_sans_ext(base)
  ext  <- tolower(tools::file_ext(base))
  low  <- tolower(stem)
  n    <- length(fs)

  ## --- years -------------------------------------------------------------
  y_from <- rep(NA_integer_, n); y_to <- rep(NA_integer_, n)
  m2 <- grepl("-[0-9]{4}-[0-9]{4}$", low)
  m1 <- !m2 & grepl("-[0-9]{4}$", low)
  if (any(m2)) {
    y_from[m2] <- as.integer(sub(".*-([0-9]{4})-[0-9]{4}$", "\\1", low[m2]))
    y_to[m2]   <- as.integer(sub(".*-[0-9]{4}-([0-9]{4})$", "\\1", low[m2]))
  }
  if (any(m1)) {
    y_to[m1]   <- as.integer(sub(".*-([0-9]{4})$", "\\1", low[m1]))
    y_from[m1] <- y_to[m1]
  }

  ## --- stream, after stripping the year and any content prefix ------------
  stream <- low
  stream[m2] <- sub("-[0-9]{4}-[0-9]{4}$", "", low[m2])
  stream[m1] <- sub("-[0-9]{4}$", "", low[m1])
  prefix <- rep("", n)
  for (p in c("dat", "sum", "vol", "wel", "tax")) {
    hit <- grepl(paste0("^", p, "-"), stream)
    prefix[hit] <- p
    stream[hit] <- sub(paste0("^", p, "-"), "", stream[hit])
  }
  stream[is.na(y_to)] <- NA_character_

  nseg <- rep(NA_integer_, n)
  ok <- !is.na(stream)
  nseg[ok] <- vapply(strsplit(stream[ok], "-", fixed = TRUE), length, integer(1))
  role <- rep(NA_character_, n)
  role[ok] <- RD_ROLES[pmin(nseg[ok], 3L)]

  ## --- what kind of file is it -------------------------------------------
  kind <- rep("Other", n)
  kind[ext %in% c("har", "prm")]                        <- "Header array data"
  kind[ext == "csv"]                                    <- "RunDynam spreadsheet"
  kind[ext %in% c("cmf", "log", "bot", "seq", "ds3",
                  "ds4", "ds5", "xxx", "")]             <- "Run control"
  kind[ext %in% c("sol", "sli", "rsl")]                 <- "ViewSOL support"
  kind[ext == "avc"]                                    <- "Average coefficients"
  kind[ext == "udc"]                                    <- "Post-simulation coefficients"
  kind[ext == "slc"]                                    <- "Pre-simulation coefficients"
  kind[ext == "sl4"]                                    <- "Solution"
  kind[prefix == "dat"]                                 <- "Updated database"
  kind[prefix == "sum"]                                 <- "Summary output"
  kind[prefix == "vol"]                                 <- "Volume output"
  kind[prefix == "wel"]                                 <- "Welfare decomposition"
  kind[prefix == "tax"]                                 <- "Tax rate output"

  ## Which of these can this app actually open?
  readable <- ext %in% c("har", "prm", "sl4", "slc", "udc", "avc")

  lab <- ifelse(is.na(role), base,
                ifelse(y_from == y_to,
                       sprintf("%s %d", role, y_to),
                       sprintf("%s %d-%d", role, y_from, y_to)))

  out <- data.frame(
    File = base, Kind = kind, Case = role, Stream = stream,
    `Year from` = y_from, `Year to` = y_to, Label = lab,
    Readable = ifelse(readable, "Yes", "No"), path = fs,
    stringsAsFactors = FALSE, check.names = FALSE
  )
  out[order(out$Kind, out$Case, out$`Year to`, out$File), , drop = FALSE]
}

#' Read the aahist provenance note RunDynam writes into the results folder.
rd_history <- function(dir) {
  f <- file.path(dir, "aahist")
  if (!file.exists(f)) return(NULL)
  tryCatch(paste(readLines(f, warn = FALSE), collapse = "\n"), error = function(e) NULL)
}

#' Build a levels panel from every updated database in the run.
#'
#' Reads each dat-*.har in turn, computes the regional macro aggregates, and
#' discards the database again so that a twenty-year run does not sit in
#' memory. Optionally re-runs the accounting identities on each year, which is
#' the cheapest quality check available on a dynamic run.
rd_levels_panel <- function(idx, check = TRUE, tick = NULL) {
  files <- idx[idx$Kind == "Updated database" & !is.na(idx$`Year to`), , drop = FALSE]
  if (!nrow(files)) return(NULL)
  files <- files[order(files$Case, files$`Year to`), , drop = FALSE]

  panel <- list(); qa <- list()
  for (i in seq_len(nrow(files))) {
    if (is.function(tick)) tick(i, nrow(files), files$File[i])
    d <- tryCatch(HARr::read_har(files$path[i], toLowerCase = TRUE),
                  error = function(e) NULL)
    if (is.null(d)) next
    m <- tryCatch(gtap_macro(d, NULL), error = function(e) NULL)
    if (!is.null(m)) {
      m$Case <- files$Case[i]
      m$Year <- files$`Year to`[i]
      m$Stream <- files$Stream[i]
      panel[[length(panel) + 1L]] <- m
    }
    if (isTRUE(check)) {
      ck <- tryCatch(gtap_checks(d), error = function(e) NULL)
      if (!is.null(ck)) {
        worst <- which.max(ck$`Relative to largest value`)
        qa[[length(qa) + 1L]] <- data.frame(
          Case = files$Case[i], Year = files$`Year to`[i], File = files$File[i],
          `Identities checked` = nrow(ck),
          `Failing` = sum(ck$Status != "OK"),
          `Worst identity` = ck$Check[worst],
          `Worst relative gap` = ck$`Relative to largest value`[worst],
          Status = if (any(ck$Status != "OK")) "Review" else "OK",
          check.names = FALSE, stringsAsFactors = FALSE)
      }
    }
    rm(d); gc(verbose = FALSE)
  }
  list(panel = if (length(panel)) do.call(rbind, panel) else NULL,
       qa    = if (length(qa))    do.call(rbind, qa)    else NULL)
}

#' Policy deviation in levels: policy run less rerun, year by year.
rd_deviation <- function(panel, indicator, policy = "Policy", reference = "Rerun") {
  if (is.null(panel) || !indicator %in% names(panel)) return(NULL)
  keep <- c("Region", "Region name", "Year", indicator)
  a <- panel[panel$Case == policy, keep, drop = FALSE]
  b <- panel[panel$Case == reference, c("Region", "Year", indicator), drop = FALSE]
  if (!nrow(a) || !nrow(b)) return(NULL)
  names(a)[4] <- "Policy"
  names(b)[3] <- "Reference"
  m <- merge(a, b, by = c("Region", "Year"), all = FALSE)
  if (!nrow(m)) return(NULL)
  m$Difference <- m$Policy - m$Reference
  m$`Per cent difference` <- zdiv(m$Difference, m$Reference, 100)
  names(m)[names(m) == "Policy"] <- paste0(indicator, ": policy")
  names(m)[names(m) == "Reference"] <- paste0(indicator, ": ", tolower(reference))
  m[order(m$Region, m$Year), , drop = FALSE]
}

#' Indicator columns available in a levels panel.
rd_indicators <- function(panel) {
  if (is.null(panel)) return(character(0))
  num <- names(panel)[vapply(panel, is.numeric, logical(1))]
  setdiff(num, c("Year"))
}
