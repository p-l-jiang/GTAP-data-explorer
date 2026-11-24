## ---------------------------------------------------------------------------
##  tariff_shocks.R
##
##  Tariff schedule -> trade-weighted effective tariff rates -> GTAP tms
##  shocks, written as a RunDynam policy shock file (.PSH).
##
##  This is the generic engine. It knows nothing about any one country's
##  tariff schedule: a country adapter (R/tariff_canada.R, R/tariff_us.R)
##  turns a schedule into a "pairs" frame, and everything from there on is
##  shared:
##
##      pairs     one row per tariff line x exporting country that traded in
##                the weight year:
##                  line     national tariff line, digits only (>= 6 digits;
##                           the first six are the HS subheading)
##                  partner  ISO 3166-1 alpha-2 code of the exporter
##                  value    import value in the weight year (any currency)
##                  rate_*   one column per scenario or year: the applied ad
##                           valorem rate, or its equivalent, as a fraction
##
##  The method is the one the Budget Lab at Yale uses for U.S. tariffs
##  (BLY-Tariff-Model src/00a_prepare_rate_inputs.R): the line-level rate is
##  rolled up to GTAP commodity x source region by an import-value-weighted
##  mean with fixed base-period weights, and the change is shocked into tms.
##  Two differences, both deliberate, are spelled out in
##  docs/TARIFF_SHOCKS.md: the shock is the change in the POWER of the tariff
##  rather than the change in percentage points, and the aggregation follows
##  the database's own sets.har mapping rather than a fixed 8-partner list.
## ---------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

ts_path <- function(...) file.path("tariffs", ...)

## --- Concordances ----------------------------------------------------------

#' HS6 subheading -> GTAP 65-commodity code (lowercase).
#'
#' The default file is the Budget Lab's HS6 -> GTAP crosswalk (MIT licence,
#' see tariffs/README.md). HS6 is the internationally harmonised layer of every
#' national tariff schedule, so the same file serves Canada and the U.S.
ts_hs6_gtap <- function(path = ts_path("concordances", "hs6_gtap65.csv")) {
  m <- utils::read.csv(path, colClasses = "character", na.strings = "")
  m <- m[!is.na(m$gtap65) & nzchar(m$gtap65), c("hs6", "gtap65")]
  m$gtap65 <- tolower(m$gtap65)
  if (anyDuplicated(m$hs6)) stop("HS6 codes mapped twice in ", path)
  m
}

#' GTAP commodity for each tariff line: exact HS6, then the modal GTAP
#' commodity of the HS4 heading, then of the HS2 chapter. Returns the code
#' and the tier used, so the audit can say how much trade needed a fallback.
ts_gtap65_of <- function(line, hs6_map) {
  hs6 <- substr(line, 1, 6)
  out <- hs6_map$gtap65[match(hs6, hs6_map$hs6)]
  tier <- ifelse(is.na(out), NA_character_, "hs6")
  modal <- function(k) {
    key <- substr(hs6_map$hs6, 1, k)
    tab <- table(key, hs6_map$gtap65)
    stats::setNames(colnames(tab)[max.col(tab, ties.method = "first")], rownames(tab))
  }
  for (k in c(4L, 2L)) {
    miss <- is.na(out)
    if (!any(miss)) break
    mk <- modal(k)
    fill <- unname(mk[substr(line[miss], 1, k)])
    out[miss] <- fill
    tier[miss][!is.na(fill)] <- paste0("hs", k)
  }
  list(gtap65 = out, tier = tier)
}

#' Country -> GTAP region concordance (ISO2/ISO3 -> GTAP region code), built
#' from the GTAP Center's published regional composition for each release.
ts_gtap_regions <- function(version = "11",
                            path = ts_path("concordances", "gtap_regions.csv")) {
  m <- utils::read.csv(path, colClasses = "character", na.strings = "")
  m <- m[m$gtap_version == as.character(version) & !is.na(m$iso2), , drop = FALSE]
  if (!nrow(m)) stop("No GTAP ", version, " regions in ", path)
  m
}

#' GTAP source region for each ISO2 partner.
#'
#' With the database's own DREG set (from sets.har) a country whose ISO3 code
#' is a DREG element maps to itself; anything else goes to the composite
#' region the published concordance assigns it to, provided that composite is
#' in DREG. Without DREG the published concordance is used as it stands.
ts_region_of <- function(iso2, version = "11", dreg = NULL) {
  m <- ts_gtap_regions(version)
  reg <- m$gtap_region[match(iso2, m$iso2)]
  if (!is.null(dreg)) {
    dreg <- tolower(dreg)
    iso3 <- tolower(m$iso3[match(iso2, m$iso2)])
    direct <- !is.na(iso3) & iso3 %in% dreg
    reg[direct] <- iso3[direct]
    reg[!is.na(reg) & !(reg %in% dreg)] <- NA_character_
  }
  reg
}

#' The model's own aggregation: which aggregate region each GTAP region
#' belongs to, and which aggregate commodity each of the 65 GTAP commodities
#' belongs to.
#'
#' @param sets     sets.har as read by read_har_file(), or NULL. Its DREG/MREG
#'                 and DCOM/MCOM headers give both mappings directly.
#' @param regions_csv, commodities_csv  CSV overrides (columns gtap_region,
#'                 model_region / gtap65, model_comm) for when there is no
#'                 sets.har, or to regroup on purpose.
#' @return list(reg = named chr, comm = named chr, dreg = chr or NULL)
ts_model_maps <- function(sets = NULL, regions_csv = NULL, commodities_csv = NULL) {
  pull_map <- function(detail, agg, what) {
    if (is.null(detail) || is.null(agg)) return(NULL)
    detail <- as.character(detail); agg <- as.character(agg)
    if (length(agg) != length(detail)) {
      stop(sprintf("sets.har: %s mapping has %d entries for %d source elements",
                   what, length(agg), length(detail)))
    }
    stats::setNames(tolower(agg), tolower(detail))
  }
  reg <- pull_map(sets$dreg, sets$mreg, "MREG")
  comm <- pull_map(sets$dcom, sets$mcom, "MCOM")
  if (!is.null(regions_csv)) {
    r <- utils::read.csv(regions_csv, colClasses = "character")
    reg <- stats::setNames(tolower(r$model_region), tolower(r$gtap_region))
  }
  if (!is.null(commodities_csv)) {
    k <- utils::read.csv(commodities_csv, colClasses = "character")
    comm <- stats::setNames(tolower(k$model_comm), tolower(k$gtap65))
  }
  list(reg = reg, comm = comm, dreg = if (!is.null(sets$dreg)) tolower(as.character(sets$dreg)))
}

## --- Rolling lines up to the model -----------------------------------------

#' Attach GTAP commodity, GTAP region, and the model's commodity and region to
#' a pairs frame, then roll every rate column up to model commodity x source
#' region with an import-value-weighted mean.
#'
#' @param pairs     line, partner, value, rate_* (see the header of this file)
#' @param importer  the importing region as named in the model (e.g. "can")
#' @param importer_iso2  ISO2 code of the importing country; its own goods
#'                  (re-imports) are not a bilateral flow and are dropped
#' @param maps      ts_model_maps() output
#' @param version   GTAP release whose regional concordance to use
#' @param drop_chapters HS chapters that are not ordinary merchandise
#'                  (98, 99: special classification provisions)
#' @return list(rates = model-level frame, lines = line-level frame with every
#'         code attached, coverage = what was kept and dropped, in value)
ts_rollup <- function(pairs, importer, importer_iso2, maps = ts_model_maps(),
                      version = "11", hs6_map = ts_hs6_gtap(),
                      drop_chapters = c("98", "99")) {
  rate_cols <- grep("^rate_", names(pairs), value = TRUE)
  if (!length(rate_cols)) stop("pairs has no rate_* columns")
  for (rc in rate_cols) {
    if (anyNA(pairs[[rc]])) stop(sum(is.na(pairs[[rc]])), " missing values in ", rc,
                                 "; the adapter must resolve every traded pair")
  }
  if (anyNA(pairs$line) || anyNA(pairs$partner) || anyNA(pairs$value)) {
    stop("pairs has missing line, partner or value (if a partner is Namibia, ",
         "read ISO2 codes with na.strings = \"\" so \"NA\" stays a code)")
  }
  pairs <- pairs[pairs$value > 0, , drop = FALSE]
  total <- sum(pairs$value)
  cov <- list()
  note <- function(what, keep) {
    cov[[length(cov) + 1L]] <<- data.frame(step = what, pairs = sum(!keep),
                                           value = sum(pairs$value[!keep]),
                                           share_pct = 100 * sum(pairs$value[!keep]) / total)
  }

  keep <- !(substr(pairs$line, 1, 2) %in% drop_chapters)
  note(sprintf("dropped: HS chapters %s", paste(drop_chapters, collapse = ", ")), keep)
  pairs <- pairs[keep, , drop = FALSE]

  keep <- pairs$partner != importer_iso2
  note(sprintf("dropped: re-imports from %s itself", importer_iso2), keep)
  pairs <- pairs[keep, , drop = FALSE]

  g <- ts_gtap65_of(pairs$line, hs6_map)
  pairs$gtap65 <- g$gtap65
  pairs$gtap65_tier <- g$tier
  keep <- !is.na(pairs$gtap65)
  note("dropped: no GTAP commodity for the HS code", keep)
  pairs <- pairs[keep, , drop = FALSE]

  pairs$gtap_region <- ts_region_of(pairs$partner, version, maps$dreg)
  keep <- !is.na(pairs$gtap_region)
  if (any(!keep)) {
    miss <- tapply(pairs$value[!keep], pairs$partner[!keep], sum)
    message("  No GTAP region for partner(s): ",
            paste(sprintf("%s (%.3g)", names(miss), miss), collapse = ", "))
  }
  note("dropped: partner has no GTAP region", keep)
  pairs <- pairs[keep, , drop = FALSE]

  pairs$comm <- if (is.null(maps$comm)) pairs$gtap65 else unname(maps$comm[pairs$gtap65])
  pairs$src <- if (is.null(maps$reg)) pairs$gtap_region else unname(maps$reg[pairs$gtap_region])
  keep <- !is.na(pairs$comm) & !is.na(pairs$src)
  note("dropped: not in the model's commodity or region mapping", keep)
  pairs <- pairs[keep, , drop = FALSE]

  importer <- tolower(importer)
  keep <- pairs$src != importer
  note(sprintf("dropped: source region is the importer (%s)", importer), keep)
  pairs <- pairs[keep, , drop = FALSE]

  key <- paste(pairs$comm, pairs$src, sep = "\r")
  w <- tapply(pairs$value, key, sum)
  out <- data.frame(comm = sub("\r.*$", "", names(w)), src = sub("^.*\r", "", names(w)),
                    dst = importer, weight = as.vector(w), stringsAsFactors = FALSE)
  for (rc in rate_cols) {
    num <- tapply(pairs$value * pairs[[rc]], key, sum)
    out[[rc]] <- as.vector(num[names(w)]) / out$weight
  }
  out <- out[order(out$src, out$comm), , drop = FALSE]
  rownames(out) <- NULL

  coverage <- do.call(rbind, cov)
  coverage <- rbind(coverage, data.frame(step = "kept", pairs = nrow(pairs),
                                         value = sum(pairs$value),
                                         share_pct = 100 * sum(pairs$value) / total))
  list(rates = out, lines = pairs, coverage = coverage)
}

## --- Shocks ----------------------------------------------------------------

#' The tms shock that moves a tariff from rate t_from to rate t_to.
#'
#' tms is the per-cent change in the POWER of the tariff, 1 + t. "power" is
#' exact: 100 * ((1 + t_to) / (1 + t_from) - 1). "pp" is the Budget Lab
#' convention, 100 * (t_to - t_from), which equals the exact shock only when
#' t_from is zero and overstates it by the factor (1 + t_from) otherwise.
ts_tms_shock <- function(t_from, t_to, method = c("power", "pp")) {
  method <- match.arg(method)
  if (method == "power") 100 * ((1 + t_to) / (1 + t_from) - 1) else 100 * (t_to - t_from)
}

#' Year-on-year shocks along a path of rates.
#'
#' @param rates  ts_rollup()$rates; its rate_* columns are the steps of the
#'               path, in order. The first is the anchor (the tariffs already
#'               in the database at the start of the policy), so each later
#'               step gets the shock from the step before it.
#' @param steps  rate column names in path order (default: as they appear)
#' @return long frame comm, src, dst, step, from, to, shock
ts_path_shocks <- function(rates, steps = grep("^rate_", names(rates), value = TRUE),
                           method = c("power", "pp")) {
  method <- match.arg(method)
  if (length(steps) < 2) stop("A path needs an anchor and at least one later step")
  out <- lapply(seq_along(steps)[-1], function(i) {
    data.frame(comm = rates$comm, src = rates$src, dst = rates$dst,
               weight = rates$weight, step = sub("^rate_", "", steps[i]),
               from = rates[[steps[i - 1]]], to = rates[[steps[i]]],
               shock = ts_tms_shock(rates[[steps[i - 1]]], rates[[steps[i]]], method),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' Shock that moves the database's existing tariff to a target LEVEL, using
#' the power the database itself carries, VMSB / VCIF (both commodity x
#' source x destination). Useful when the database's tariffs and the
#' schedule's should be reconciled outright; note that it then shocks any
#' methodological difference between the two along with the policy.
ts_level_shocks <- function(rates, db, rate_col, importer = rates$dst[1]) {
  vmsb <- db$vmsb; vcif <- db$vcif
  if (is.null(vmsb) || is.null(vcif)) stop("Level shocks need VMSB and VCIF in the database")
  dn <- lapply(dimnames(vmsb), tolower)
  dimnames(vmsb) <- dn; dimnames(vcif) <- dn
  idx <- cbind(match(rates$comm, dn[[1]]), match(rates$src, dn[[2]]),
               match(tolower(importer), dn[[3]]))
  if (anyNA(idx)) stop("Commodity or region not found in the database's VMSB")
  power0 <- vmsb[idx] / vcif[idx]
  data.frame(rates[, c("comm", "src", "dst", "weight")], step = sub("^rate_", "", rate_col),
             from = power0 - 1, to = rates[[rate_col]],
             shock = 100 * ((1 + rates[[rate_col]]) / power0 - 1), stringsAsFactors = FALSE)
}

## --- Writing the shock file -------------------------------------------------

#' Write GEMPACK shock statements to a RunDynam policy shock file (.PSH).
#'
#' One statement per commodity x source:
#'     ashock tms("mvh","usa","can") = 2.5;
#' "ashock" (the default) adds the policy change on top of whatever the base
#' case does to tms that year, which is what a RunDynam policy shock means;
#' "shock" and "tshock" are offered for other uses (a plain RunGTAP CMF, or a
#' shock that should override the base). RunDynam picks one PSH per year on
#' its Closure/Shocks page, so write one file per year of the path.
#'
#' @param shocks  frame with comm, src, dst, shock (one step only)
#' @param tol     statements whose rounded value is below tol in absolute
#'                value are left out, and the trade they cover is reported
#' @return invisibly, the statements written
ts_write_psh <- function(shocks, file, variable = "tms", statement = "ashock",
                         digits = 4, tol = 10^-digits, header = character()) {
  statement <- match.arg(statement, c("ashock", "shock", "tshock"))
  if (length(unique(shocks$step %||% "x")) > 1) stop("Write one step (year) per PSH file")
  v <- round(shocks$shock, digits)
  keep <- abs(v) >= tol
  sh <- shocks[keep, , drop = FALSE]
  v <- v[keep]
  stmt <- sprintf('%s %s("%s","%s","%s") = %s;', statement, variable,
                  sh$comm, sh$src, sh$dst, formatC(v, format = "f", digits = digits))
  if (any(nchar(stmt) > 500)) stop("A shock statement is longer than GEMPACK accepts")

  lines <- c(paste("!", header), "!")
  for (s in unique(sh$src)) {
    lines <- c(lines, sprintf("! --- imports from %s ---", s), stmt[sh$src == s], "")
  }
  if (!nrow(sh)) lines <- c(lines, "! No non-zero shocks in this step.")
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  writeLines(lines, file)
  dropped <- sum(!keep)
  message(sprintf("  Wrote %d statements to %s%s", nrow(sh), file,
                  if (dropped) sprintf(" (%d cells below %g left out)", dropped, tol) else ""))
  invisible(stmt)
}

#' Header lines that make a PSH file self-describing: what made it, from
#' what, and how. They are GEMPACK comments, so they cost nothing at run time.
ts_psh_header <- function(title, step, info = list()) {
  c(title, sprintf("Step: %s", step),
    sprintf("Written %s by GTAP-data-explorer R/tariff_shocks.R", format(Sys.time(), "%Y-%m-%d %H:%M")),
    vapply(names(info), function(k) sprintf("%s: %s", k, paste(info[[k]], collapse = ", ")),
           character(1)))
}

#' Write everything a run needs: one PSH per step after the anchor, the
#' model-level rates and shocks as CSV, and the coverage report.
#'
#' @param roll   ts_rollup() output
#' @param out_dir, prefix  where, and the file stem ("ca_tariffs" ->
#'               ca_tariffs_2026.psh, ca_tariffs_rates.csv, ...)
ts_write_outputs <- function(roll, out_dir, prefix, method = "power", statement = "ashock",
                             digits = 4, info = list(), title = "Tariff shocks") {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  sh <- ts_path_shocks(roll$rates, method = method)
  files <- character(0)
  for (st in unique(sh$step)) {
    f <- file.path(out_dir, sprintf("%s_%s.psh", prefix, st))
    hdr <- ts_psh_header(title, st, c(info, list(
      `Shock` = sprintf("%s tms(comm, source, %s); method = %s", statement, roll$rates$dst[1], method),
      `Rates` = "import-value-weighted mean of line-level applied rates, fixed weights")))
    ts_write_psh(sh[sh$step == st, ], f, statement = statement, digits = digits, header = hdr)
    files <- c(files, f)
  }
  rates_out <- roll$rates
  for (rc in grep("^rate_", names(rates_out), value = TRUE)) rates_out[[rc]] <- 100 * rates_out[[rc]]
  utils::write.csv(rates_out, file.path(out_dir, paste0(prefix, "_rates_pct.csv")), row.names = FALSE)
  utils::write.csv(sh, file.path(out_dir, paste0(prefix, "_shocks.csv")), row.names = FALSE)
  utils::write.csv(roll$coverage, file.path(out_dir, paste0(prefix, "_coverage.csv")), row.names = FALSE)
  invisible(c(files, file.path(out_dir, paste0(prefix, c("_rates_pct.csv", "_shocks.csv", "_coverage.csv")))))
}

## --- Shared helpers for adapters ---------------------------------------------

#' Additional duties layered on top of a schedule: surtaxes, countermeasures,
#' safeguards - anything imposed by a separate order rather than printed in
#' the schedule itself.
#'
#' Each overlay CSV has the columns
#'     measure      a name; rows of one measure do not stack (the highest
#'                  matching row applies), different measures add up
#'     line_prefix  tariff-line prefix it covers, any length (dots ignored;
#'                  blank = every line)
#'     partner      ISO2 code(s), separated by spaces or ";", or "*" for all
#'     surtax_pct   additional ad valorem duty, per cent
#'     valid_from, valid_to  ISO dates, valid_to exclusive; blank = open
#'     note         free text (the order, the list, the source)
#' Lines starting with "#" are comments.
#'
#' @param date  the overlay in force on this date counts in full ...
#' @param year  ... or, if given, each row counts by the share of that
#'              calendar year it was in force (an annual model's average)
#' @return numeric vector, one additional rate (fraction) per pair
ts_overlay <- function(pairs, files, date = NULL, year = NULL) {
  ov <- do.call(rbind, lapply(files, function(f) {
    utils::read.csv(f, colClasses = "character", na.strings = "", comment.char = "#",
                    strip.white = TRUE)
  }))
  need <- c("measure", "line_prefix", "partner", "surtax_pct", "valid_from", "valid_to")
  if (!all(need %in% names(ov))) stop("Overlay needs columns ", paste(need, collapse = ", "))
  if (!nrow(ov)) return(rep(0, nrow(pairs)))
  ov$line_prefix <- gsub("[^0-9]", "", ov$line_prefix)
  ov$line_prefix[is.na(ov$line_prefix)] <- ""
  ov$pct <- as.numeric(ov$surtax_pct)
  if (anyNA(ov$pct)) stop("Overlay rows without a numeric surtax_pct")
  from <- as.Date(ov$valid_from); to <- as.Date(ov$valid_to)
  if (!is.null(year)) {
    y0 <- as.Date(sprintf("%d-01-01", year)); y1 <- as.Date(sprintf("%d-01-01", year + 1))
    a <- pmax(from, y0, na.rm = TRUE); b <- pmin(to, y1, na.rm = TRUE)
    ov$w <- pmax(0, as.numeric(b - a)) / as.numeric(y1 - y0)
  } else {
    date <- as.Date(date)
    ov$w <- as.numeric((is.na(from) | from <= date) & (is.na(to) | date < to))
  }
  ov <- ov[ov$w > 0, , drop = FALSE]
  if (!nrow(ov)) return(rep(0, nrow(pairs)))
  ## one row per partner
  parts <- strsplit(ifelse(is.na(ov$partner), "*", ov$partner), "[ ;,]+")
  ov <- ov[rep(seq_len(nrow(ov)), lengths(parts)), , drop = FALSE]
  ov$partner <- toupper(unlist(parts))
  ov$add <- ov$pct * ov$w / 100

  total <- rep(0, nrow(pairs))
  for (m in unique(ov$measure)) {
    om <- ov[ov$measure == m, , drop = FALSE]
    best <- rep(0, nrow(pairs))
    for (k in unique(nchar(om$line_prefix))) {
      ok <- om[nchar(om$line_prefix) == k, , drop = FALSE]
      pk <- substr(pairs$line, 1, k)
      for (all_p in c(FALSE, TRUE)) {
        o <- ok[(ok$partner == "*") == all_p, , drop = FALSE]
        if (!nrow(o)) next
        ko <- if (all_p) o$line_prefix else paste(o$line_prefix, o$partner)
        kp <- if (all_p) pk else paste(pk, pairs$partner)
        mx <- tapply(o$add, ko, max)
        hit <- unname(mx[kp]); hit[is.na(hit)] <- 0
        best <- pmax(best, hit)
      }
    }
    total <- total + best
  }
  total
}

#' Fill line x partner rates that have no exact line in a rate table from the
#' mean rate of the same partner's lines sharing a shorter prefix (8, 6, 4
#' digits) - the Budget Lab's apply_prefix_rate_fallback ladder. Reports how
#' much trade each tier carried.
ts_prefix_fill <- function(pairs, rate_tbl, col, label = col, lens = c(8L, 6L, 4L)) {
  miss <- is.na(pairs[[col]])
  if (!any(miss)) return(pairs)
  for (k in lens) {
    miss <- is.na(pairs[[col]])
    if (!any(miss)) break
    key_t <- paste(substr(rate_tbl$line, 1, k), rate_tbl$partner)
    avg <- tapply(rate_tbl$rate, key_t, mean)
    key_p <- paste(substr(pairs$line[miss], 1, k), pairs$partner[miss])
    fill <- unname(avg[key_p])
    got <- !is.na(fill)
    if (any(got)) {
      message(sprintf("  %s: HS%d fallback filled %d pairs (%.3g in value)", label, k,
                      sum(got), sum(pairs$value[miss][got])))
      pairs[[col]][which(miss)[got]] <- fill[got]
    }
  }
  pairs
}
