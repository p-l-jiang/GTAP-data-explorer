## ---------------------------------------------------------------------------
##  tariff_us.R
##
##  U.S. tariff schedules as GTAP shocks, from the Budget Lab at Yale's
##  tariff-rate-tracker (or any table in the same shape). The tracker already
##  does the hard part - every authority (MFN, Section 232, 301, IEEPA,
##  Section 122, ...) stacked into one total rate per HTS10 x country - so
##  this adapter only reads, joins and hands over to R/tariff_shocks.R.
##
##  Inputs
##    rates    a tracker snapshot  <vintage>/<series>/snapshots/valid_from=<d>/rates.parquet,
##             a tracker interval panel rate_timeseries.{parquet,rds} (sliced
##             at the step's date), or any CSV/RDS with an HTS10 code, a
##             Census country code and a total rate (fraction)
##    weights  the bundle's <vintage>/weights/import_weights_hs10_country.{parquet,csv.gz}
##             (2024 Census imports re-keyed to the panel's HTS10 codes), the
##             tracker's hs10_by_country_gtap_2024_con.rds, or any CSV with
##             hts10, cty_code, imports
##
##  Parquet needs the arrow package; everything else is base R.
## ---------------------------------------------------------------------------

us_read_any <- function(path) {
  stopifnot(file.exists(path))
  if (grepl("[.]parquet$", path)) {
    if (!requireNamespace("arrow", quietly = TRUE)) stop("Reading parquet needs the arrow package: ", path)
    as.data.frame(arrow::read_parquet(path))
  } else if (grepl("[.]rds$", path)) {
    as.data.frame(readRDS(path))
  } else {
    utils::read.csv(path, colClasses = "character", na.strings = "")
  }
}

us_pick <- function(x, choices, what) {
  hit <- intersect(choices, names(x))
  if (!length(hit)) stop("No ", what, " column (looked for ", paste(choices, collapse = ", "), ")")
  hit[1]
}

#' Rates on one date: line (HTS10), cty_code (Census), rate (fraction).
us_read_rates <- function(path, date = NULL) {
  x <- us_read_any(path)
  line <- us_pick(x, c("hts10", "hs10", "line"), "HTS10")
  cty <- us_pick(x, c("cty_code", "country", "partner"), "country")
  rate <- us_pick(x, c("rate_total", "total_rate", "rate"), "total rate")
  if (all(c("valid_from", "valid_until") %in% names(x)) && !is.null(date)) {
    d <- as.Date(date)
    vf <- as.Date(x$valid_from); vu <- as.Date(x$valid_until)
    x <- x[vf <= d & (is.na(vu) | d < vu), , drop = FALSE]  # tracker: valid_until is exclusive
    if (!nrow(x)) stop("No interval of ", basename(path), " covers ", date)
  }
  out <- data.frame(line = sprintf("%010s", as.character(x[[line]])), cty_code = as.character(x[[cty]]),
                    rate = as.numeric(x[[rate]]), stringsAsFactors = FALSE)
  out$line <- gsub(" ", "0", out$line, fixed = TRUE)
  if (anyDuplicated(paste(out$line, out$cty_code))) stop("Duplicate HTS10 x country rows in ", basename(path))
  if (max(out$rate, na.rm = TRUE) > 20) warning("Rates above 2000% in ", basename(path), ": are they per cent rather than fractions?")
  out
}

#' Import weights: line (HTS10), cty_code (Census), value (USD).
us_read_weights <- function(path) {
  x <- us_read_any(path)
  line <- us_pick(x, c("hts10", "hs10", "line"), "HTS10")
  cty <- us_pick(x, c("cty_code", "country", "partner"), "country")
  val <- us_pick(x, c("imports", "value", "con_val_mo"), "import value")
  w <- data.frame(line = as.character(x[[line]]), cty_code = as.character(x[[cty]]),
                  value = as.numeric(x[[val]]), stringsAsFactors = FALSE)
  key <- paste(w$line, w$cty_code)
  if (anyDuplicated(key)) {  # monthly or by-district rows: sum to the pair
    s <- tapply(w$value, key, sum)
    w <- w[!duplicated(key), ]
    w$value <- as.vector(s[paste(w$line, w$cty_code)])
  }
  w[w$value > 0, , drop = FALSE]
}

#' U.S. Census Schedule C country code -> ISO2.
us_census_iso2 <- function(path = ts_path("us", "census_country_iso2.csv")) {
  m <- utils::read.csv(path, colClasses = "character", na.strings = "")
  stats::setNames(m$iso2, m$cty_code)
}

#' A rate per step for every weighted HTS10 x country pair.
#'
#' The join is driven from the weights (every traded pair must get a rate):
#' exact HTS10 first, then the partner's mean rate over the same HTS8, HTS6
#' and HTS4 - the Budget Lab's fallback ladder. A pair with no rate even at
#' HTS4 stops the run rather than silently dropping trade.
#'
#' @param steps list of list(label, schedule = rate file or data.frame, date)
us_path_rates <- function(weights, steps) {
  iso <- us_census_iso2()
  weights$partner <- unname(iso[weights$cty_code])
  miss <- is.na(weights$partner)
  if (any(miss)) {
    message(sprintf("  %d weighted pairs (%.3g USD) have a Census code with no ISO2; dropped",
                    sum(miss), sum(weights$value[miss])))
    weights <- weights[!miss, , drop = FALSE]
  }
  for (st in steps) {
    lab <- as.character(st$label)
    r <- if (is.data.frame(st$schedule)) st$schedule else us_read_rates(st$schedule, st$date)
    col <- paste0("rate_", lab)
    weights[[col]] <- r$rate[match(paste(weights$line, weights$cty_code), paste(r$line, r$cty_code))]
    exact <- sum(weights$value[!is.na(weights[[col]])]) / sum(weights$value)
    message(sprintf("  Step %s: %.3f%% of import value matched an exact HTS10 x country rate", lab, 100 * exact))
    rt <- data.frame(line = r$line, partner = unname(iso[r$cty_code]), rate = r$rate)
    rt <- rt[!is.na(rt$partner) & !is.na(rt$rate), , drop = FALSE]
    weights <- ts_prefix_fill(weights, rt, col, label = paste("step", lab))
    if (anyNA(weights[[col]])) {
      bad <- is.na(weights[[col]])
      stop(sprintf("Step %s: %d pairs (%.3g USD) have no rate even at HTS4", lab, sum(bad), sum(weights$value[bad])))
    }
    if (length(st$overlays)) {
      weights[[col]] <- weights[[col]] + ts_overlay(weights, st$overlays, date = st$date)
    }
  }
  weights
}
