## ---------------------------------------------------------------------------
##  tariff_canada.R
##
##  Canada's Customs Tariff as a GTAP shock: the schedule the CBSA publishes
##  (01-99-<year>-<n>-eng.accdb, table TPHS) plus Statistics Canada import
##  weights (Canadian International Merchandise Trade, HS10 x country) give
##  the applied rate on every tariff item x exporting country that traded,
##  which R/tariff_shocks.R then rolls up to the model and writes as a .PSH.
##
##  The steps, in the order the code runs them:
##
##    1. ca_read_tphs()     read the schedule (Access via mdb-export, or a
##                          CSV export of table TPHS)
##    2. ca_schedule()      keep the 8-digit tariff items and their rate in
##                          each of the 26 tariff treatments
##    3. ca_parse_rate()    parse every rate string: "Free", "6.5 %",
##                          "2.45 c/kg", "5.42 c/kg plus 4 %",
##                          "245.5 % but not less than $4.52/kg",
##                          "5 % but not less than 4.74 c/kg or more than ..."
##    4. ca_eligibility()   which treatments each country may claim on a date
##                          (CBSA "List of countries and applicable tariff
##                          treatments", tariffs/canada/country_treatments.csv)
##    5. ca_applied_rates() for every traded pair, the lowest rate among the
##                          treatments it is entitled to, with specific duties
##                          converted to ad valorem equivalents at the pair's
##                          own unit value (value / quantity) from StatCan
##    6. ts_overlay()       optional surtaxes on top (U.S. countermeasures,
##                          China surtax orders, steel surtaxes ...). They are
##                          separate orders, not part of the schedule.
##
##  The one assumption that moves numbers most: every importer claims the
##  best treatment it is entitled to (pref_utilization = 1). Lower it to
##  model under-claiming; docs/TARIFF_SHOCKS.md discusses why.
## ---------------------------------------------------------------------------

#' The tariff treatment columns of TPHS, as named in the file.
CA_TREATMENTS <- c("MFN", "General Tariff", "UST", "MXT", "CEUT", "UKT", "CPTPT",
                   "CPUKT", "KRT", "CIAT", "CT", "CRT", "IT", "NT", "SLT", "PT",
                   "COLT", "JT", "PAT", "HNT", "UAT", "AUT", "NZT", "CCCT", "LDCT", "GPT")

## --- 1-2. The schedule --------------------------------------------------------

#' Read table TPHS from the CBSA Customs Tariff database.
#'
#' @param path an .accdb/.mdb file (needs mdbtools' mdb-export on the PATH;
#'             on Windows, export TPHS to CSV from Access instead) or a CSV
#'             export of TPHS
ca_read_tphs <- function(path) {
  stopifnot(file.exists(path))
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("accdb", "mdb")) {
    exe <- Sys.which("mdb-export")
    if (!nzchar(exe)) {
      stop("Reading ", basename(path), " needs mdb-export (mdbtools). Install it, or ",
           "open the database in Access and export table TPHS to CSV, then pass the CSV.")
    }
    ## Via a file, and with encoding = "UTF-8" (mark, do not convert): in a
    ## non-UTF-8 locale a text connection would rewrite the cent sign as
    ## the literal text "<c2><a2>".
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp), add = TRUE)
    st <- system2(exe, c(shQuote(path), "TPHS"), stdout = tmp)
    if (!identical(as.integer(st), 0L)) stop("mdb-export failed on ", path)
    path <- tmp
  }
  utils::read.csv(path, colClasses = "character", check.names = FALSE,
                  na.strings = character(), encoding = "UTF-8")
}

#' The 8-digit tariff items with their rate under each treatment.
#'
#' TPHS mixes headings (4-6 digits), tariff items (8 digits, "0101.21.00")
#' and statistical suffixes (10 digits, "0101.21.00.00"). Rates belong to the
#' tariff item; the statistical rows repeat them and carry the unit of
#' measure, which is borrowed here for rates that omit their unit.
ca_schedule <- function(tphs) {
  code <- trimws(tphs$TARIFF)
  item <- grepl("^[0-9]{4}\\.[0-9]{2}\\.[0-9]{2}$", code)
  stat <- grepl("^[0-9]{4}\\.[0-9]{2}\\.[0-9]{2}\\.[0-9]{2}$", code)
  tr <- intersect(CA_TREATMENTS, names(tphs))
  s <- tphs[item, c("TARIFF", "EFF_DATE", "DESC1", tr), drop = FALSE]
  s$line <- gsub(".", "", trimws(s$TARIFF), fixed = TRUE)
  uom <- tphs$UOM[stat]
  names(uom) <- substr(gsub(".", "", code[stat], fixed = TRUE), 1, 8)
  uom <- uom[nzchar(uom)]
  s$uom <- unname(uom[s$line])
  s$eff_date <- as.Date(substr(s$EFF_DATE, 1, 8), format = "%m/%d/%y")
  for (t in tr) s[[t]] <- trimws(s[[t]])
  if (anyDuplicated(s$line)) stop("Tariff item listed twice in TPHS")
  attr(s, "treatments") <- tr
  s[, c("line", "eff_date", "uom", "DESC1", tr)]
}

## --- 3. Rate strings ----------------------------------------------------------

#' Units a specific duty can be expressed in, and how to convert a StatCan
#' quantity (in its own unit of measure, UOM) into that unit.
CA_UNIT_FACTORS <- list(
  kg    = c(KGM = 1, GRM = 1e-3, HGM = 0.1, DTN = 100, TNE = 1000, KTN = 1e6, MGM = 1e-6),
  tonne = c(KGM = 1e-3, GRM = 1e-6, DTN = 0.1, TNE = 1, KTN = 1000),
  litre = c(LTR = 1, HLT = 100, MLT = 1e-3, CLT = 0.01, DLT = 0.1, MTQ = 1000),
  hl    = c(HLT = 1, LTR = 0.01, MLT = 1e-5),
  lpa   = c(LPA = 1, HPA = 100),
  dozen = c(DZN = 1, NMB = 1 / 12, PCE = 1 / 12),
  each  = c(NMB = 1, PCE = 1, DZN = 12, CEN = 100, MIL = 1000)
)

#' Unit of a statistical UOM code, for rates printed without one ("1.9 c").
CA_UOM_UNIT <- c(KGM = "kg", TNE = "tonne", LTR = "litre", HLT = "hl", LPA = "lpa",
                 DZN = "dozen", NMB = "each", PCE = "each")

ca_parse_atom <- function(a) {
  a <- trimws(a)
  m <- regmatches(a, regexec("^([0-9]*\\.?[0-9]+) ?%$", a))[[1]]
  if (length(m)) return(list(type = "a", val = as.numeric(m[2]) / 100, unit = NA_character_))
  m <- regmatches(a, regexec(
    "^(\\$)?([0-9]*\\.?[0-9]+) ?(c)? ?(/(kg|tonne|litre of absolute ethyl alcohol|litre|hl|dozen)|each)?$", a))[[1]]
  if (length(m)) {
    if (!nzchar(m[2]) && !nzchar(m[4])) return(NULL)  # a bare number is not a rate
    val <- as.numeric(m[3]) / if (nzchar(m[4])) 100 else 1
    unit <- if (nzchar(m[6])) m[6] else if (nzchar(m[5])) "each" else NA_character_
    if (identical(unit, "litre of absolute ethyl alcohol")) unit <- "lpa"
    return(list(type = "s", val = val, unit = unit))
  }
  NULL
}

ca_parse_one <- function(s) {
  na_atom <- list(type = NA_character_, val = NA_real_, unit = NA_character_)
  res <- list(status = "ok", m = na_atom, f = na_atom, c = na_atom, p = na_atom)
  if (is.na(s)) { res$status <- "blank"; return(res) }
  ## The cent sign arrives as UTF-8 (C2 A2) or Latin-1 (A2) depending on how
  ## the table was exported, and R's regex engine only matches it reliably in
  ## a UTF-8 locale. Replace it byte-wise with an ASCII "c" first.
  s <- gsub("<c2><a2>", " c ", s, fixed = TRUE, useBytes = TRUE)
  s <- gsub("\u00a2", " c ", s, fixed = TRUE, useBytes = TRUE)
  s <- gsub("\xa2", " c ", s, fixed = TRUE, useBytes = TRUE)
  x <- tolower(gsub("\\s+", " ", trimws(s, whitespace = "[ \t\r\n]")))
  x <- gsub(" ?/ ?", "/", x)
  if (!nzchar(x)) { res$status <- "blank"; return(res) }
  if (x == "n/a") { res$status <- "not_available"; return(res) }
  if (grepl("^(see note [0-9]+ )?free$", x)) {
    res$m <- list(type = "a", val = 0, unit = NA_character_)
    if (startsWith(x, "see")) res$status <- "see_note"
    return(res)
  }
  if (grepl("^see note", x)) { res$status <- "see_note_only"; return(res) }
  try_parse <- function(x) {
    pl <- strsplit(x, " plus ", fixed = TRUE)[[1]]
    if (length(pl) > 2) return(NULL)
    fl <- strsplit(pl[1], " but not less than ", fixed = TRUE)[[1]]
    out <- list(m = ca_parse_atom(fl[1]), f = NULL, c = NULL, p = NULL)
    if (is.null(out$m)) return(NULL)
    if (length(fl) == 2) {
      fc <- strsplit(fl[2], " or more than ", fixed = TRUE)[[1]]
      out$f <- ca_parse_atom(fc[1]); if (is.null(out$f)) return(NULL)
      if (length(fc) == 2) {
        ## "... or more than 9.48 c" carries no unit: it shares the floor's
        out$c <- ca_parse_atom(fc[2]); if (is.null(out$c)) return(NULL)
        if (is.na(out$c$unit)) out$c$unit <- out$f$unit
      }
    }
    if (length(pl) == 2) { out$p <- ca_parse_atom(pl[2]); if (is.null(out$p)) return(NULL) }
    out
  }
  got <- try_parse(x)
  if (is.null(got)) {
    ## A handful of strings are cut off in the database ("3.59c/kg p",
    ## "8.47 c/kg plus 8."). Keep the part that parses, and say so.
    y <- sub(" ?(p|pl|plu|plus|plus [0-9.]*|but.*)$", "", x)
    got <- if (!identical(y, x)) try_parse(y)
    if (is.null(got)) { res$status <- "unparsed"; return(res) }
    res$status <- "truncated"
  }
  for (k in c("m", "f", "c", "p")) if (!is.null(got[[k]])) res[[k]] <- got[[k]]
  res
}

#' Parse Canadian rate strings into their parts.
#'
#' Every rate is read as  main [but not less than floor [or more than cap]]
#' [plus extra], where each part is either ad valorem (a fraction) or
#' specific (Canadian dollars per kg, tonne, litre, hl, litre of absolute
#' ethyl alcohol, dozen or each). Unique strings are parsed once.
#' @return data.frame, one row per element of x
ca_parse_rate <- function(x) {
  u <- unique(x)
  p <- lapply(u, ca_parse_one)
  col <- function(k, f) {
    proto <- if (f == "val") NA_real_ else NA_character_
    vapply(p, function(z) z[[k]][[f]] %||% proto, proto)
  }
  tab <- data.frame(raw = u, status = vapply(p, `[[`, character(1), "status"),
                    stringsAsFactors = FALSE)
  for (k in c("m", "f", "c", "p")) {
    tab[[paste0(k, "_type")]] <- col(k, "type")
    tab[[paste0(k, "_val")]]  <- col(k, "val")
    tab[[paste0(k, "_unit")]] <- col(k, "unit")
  }
  tab[match(x, u), , drop = FALSE]
}

#' Ad valorem equivalent of parsed rates.
#'
#' @param pr   ca_parse_rate() rows, aligned with the other arguments
#' @param value, qty, uom  the pair's import value (CAD), quantity and unit
#'             of measure; a specific duty d per unit becomes d * qty' / value
#'             where qty' is the quantity in the duty's unit
#' @param line_uom unit of measure of the tariff item, for unitless rates
#' @return list(ave, flag): flag is "" or why the AVE is a lower bound
ca_ave <- function(pr, value, qty, uom, line_uom = NA_character_) {
  n <- nrow(pr)
  value <- rep_len(value, n); qty <- rep_len(qty, n)
  uom <- rep_len(uom, n); line_uom <- rep_len(line_uom, n)
  flag <- rep("", n)
  atom <- function(k) {
    type <- pr[[paste0(k, "_type")]]
    val <- pr[[paste0(k, "_val")]]
    unit <- pr[[paste0(k, "_unit")]]
    nounit <- type %in% "s" & is.na(unit)
    unit[nounit] <- unname(CA_UOM_UNIT[line_uom[nounit]])
    fac <- rep(NA_real_, n)
    for (u in names(CA_UNIT_FACTORS)) {
      hit <- !is.na(unit) & unit == u
      if (any(hit)) fac[hit] <- unname(CA_UNIT_FACTORS[[u]][uom[hit]])
    }
    out <- ifelse(type %in% "a", val, NA_real_)
    s <- type %in% "s"
    ok <- s & !is.na(fac) & !is.na(qty) & qty > 0 & value > 0
    out[ok] <- val[ok] * qty[ok] * fac[ok] / value[ok]
    list(v = out, unres = s & !ok, present = !is.na(type))
  }
  m <- atom("m"); f <- atom("f"); cc <- atom("c"); p <- atom("p")
  ave <- m$v
  ## floor: the greater of main and floor; if one side cannot be valued the
  ## other is a lower bound on the duty
  hasf <- f$present
  both <- hasf & !is.na(ave) & !is.na(f$v)
  ave[both] <- pmax(ave[both], f$v[both])
  onlyf <- hasf & is.na(ave) & !is.na(f$v)
  ave[onlyf] <- f$v[onlyf]
  flag[hasf & (m$unres | f$unres)] <- "specific_not_valued_lower_bound"
  hasc <- cc$present & !is.na(ave) & !is.na(cc$v)
  ave[hasc] <- pmin(ave[hasc], cc$v[hasc])
  ## a specific main part with no floor that cannot be valued counts as 0 -
  ## the tracker's no-AVE convention, but here only where StatCan has no
  ## usable quantity
  zero <- is.na(ave) & m$unres
  ave[zero] <- 0
  flag[zero] <- "specific_not_valued_zero"
  ## "... plus 4 %": the extra part adds on
  pp <- p$present & !is.na(p$v)
  ave[pp] <- ave[pp] + p$v[pp]
  flag[(zero & pp) | (p$present & p$unres & flag == "")] <- "specific_not_valued_lower_bound"
  flag[pr$status == "truncated" & flag == ""] <- "rate_text_truncated"
  list(ave = ave, flag = flag)
}

## --- 4. Who may claim what --------------------------------------------------

#' Treatments each country may claim on a date.
#'
#' The file lists, per ISO2 country, each treatment it is a designated
#' beneficiary of, with an optional validity window. A country not on the list
#' at all is treated as MFN (and reported); the General Tariff applies to the
#' countries listed with it (North Korea; Russia and Belarus since 2022, whose
#' MFN entitlement Canada withdrew).
ca_eligibility <- function(date, path = ts_path("canada", "country_treatments.csv")) {
  e <- utils::read.csv(path, colClasses = "character", na.strings = "")
  date <- as.Date(date)
  from <- as.Date(e$valid_from); to <- as.Date(e$valid_to)
  e[(is.na(from) | from <= date) & (is.na(to) | date < to), c("iso2", "treatment"), drop = FALSE]
}

## --- 5. Applied rates ---------------------------------------------------------

#' Applied rate on every traded tariff item x country.
#'
#' @param pairs  line (10-digit HS, StatCan), partner (ISO2), value, qty, uom
#' @param sched  ca_schedule() output
#' @param elig   ca_eligibility() output for the date
#' @param pref_utilization share of trade entitled to a preference that
#'               actually claims it (1 = all); a scalar, or a named vector by
#'               treatment
#' @return pairs with rate (fraction), treatment (the one that set the
#'         rate), base_treatment, flag, and the schedule line used
ca_applied_rates <- function(pairs, sched, elig, pref_utilization = 1) {
  tr <- attr(sched, "treatments") %||% intersect(CA_TREATMENTS, names(sched))
  line8 <- substr(pairs$line, 1, 8)
  idx <- match(line8, sched$line)

  ## Tariff items that exist in the trade data but not in this schedule
  ## (renumbered since the weight year) borrow the first schedule item under
  ## the same HS6, else the same HS4.
  proxy <- rep("", nrow(pairs))
  for (k in c(6L, 4L)) {
    miss <- is.na(idx)
    if (!any(miss)) break
    first <- !duplicated(substr(sched$line, 1, k))
    look <- stats::setNames(which(first), substr(sched$line[first], 1, k))
    hit <- unname(look[substr(line8[miss], 1, k)])
    proxy[miss][!is.na(hit)] <- paste0("proxy_hs", k)
    idx[miss] <- hit
  }
  ## Chapters 98-99 (special classification, low-value shipments) are not
  ## ordinary goods and are dropped by ts_rollup(); give them no rate here
  ## rather than inventing one.
  special <- is.na(idx) & substr(line8, 1, 2) %in% c("98", "99")
  if (any(is.na(idx) & !special)) {
    bad <- is.na(idx) & !special
    stop(sum(bad), " traded pairs have no tariff item even at HS4, e.g. ",
         paste(utils::head(unique(line8[bad]), 5), collapse = ", "))
  }
  idx[special] <- NA_integer_
  if (any(nzchar(proxy))) {
    message(sprintf("  %d pairs (%.3g in value) use a proxy tariff item (code not in this schedule)",
                    sum(nzchar(proxy)), sum(pairs$value[nzchar(proxy)])))
  }

  listed <- unique(elig$iso2)
  unlisted <- !(pairs$partner %in% listed)
  if (any(unlisted)) {
    v <- tapply(pairs$value[unlisted], pairs$partner[unlisted], sum)
    message("  Not on the country list, treated as MFN: ",
            paste(sprintf("%s (%.3g)", names(v), v), collapse = ", "))
  }
  ent <- function(t) {
    e <- pairs$partner %in% elig$iso2[elig$treatment == t]
    if (t == "MFN") e <- e | unlisted
    e
  }

  line_uom <- sched$uom[idx]
  aves <- matrix(NA_real_, nrow(pairs), length(tr), dimnames = list(NULL, tr))
  flags <- matrix("", nrow(pairs), length(tr), dimnames = list(NULL, tr))
  for (t in tr) {
    e <- ent(t)
    if (!any(e)) next
    raw <- sched[[t]][idx[e]]
    pr <- ca_parse_rate(raw)
    usable <- pr$status %in% c("ok", "see_note", "truncated")
    a <- ca_ave(pr, pairs$value[e], pairs$qty[e], pairs$uom[e], line_uom[e])
    aves[which(e)[usable], t] <- a$ave[usable]
    flags[which(e)[usable], t] <- a$flag[usable]
  }

  ## The base the preferences are measured against: MFN, or the General
  ## Tariff for countries without MFN entitlement.
  base_t <- ifelse(ent("MFN"), "MFN", "General Tariff")
  base <- ifelse(base_t == "MFN", aves[, "MFN"], aves[, "General Tariff"])
  pref_cols <- setdiff(tr, c("MFN", "General Tariff"))
  pm <- aves[, pref_cols, drop = FALSE]
  pm_inf <- pm; pm_inf[is.na(pm_inf)] <- Inf
  best <- if (length(pref_cols)) max.col(-pm_inf, ties.method = "first") else integer(0)
  pref <- if (length(pref_cols)) pm[cbind(seq_len(nrow(pm)), best)] else rep(NA_real_, nrow(pairs))
  pref_t <- if (length(pref_cols)) pref_cols[best] else rep(NA_character_, nrow(pairs))

  flag <- ifelse(base_t == "MFN", flags[, "MFN"], flags[, "General Tariff"])
  no_base <- is.na(base)
  if (any(no_base & is.na(pref) & !special)) {
    nb <- no_base & is.na(pref) & !special
    message(sprintf("  %d pairs (%.3g in value) have no rate under any treatment they can claim; set to 0",
                    sum(nb), sum(pairs$value[nb])))
  }
  use_pref <- !is.na(pref) & (no_base | pref < base)
  ## a named vector is by treatment (unnamed treatments claim in full); an
  ## unnamed scalar applies to every preference
  u <- if (!is.null(names(pref_utilization))) {
    x <- unname(pref_utilization[pref_t]); x[is.na(x)] <- 1; x
  } else rep(pref_utilization, nrow(pairs))
  u[no_base] <- 1  # nothing to fall back to
  b0 <- base; b0[is.na(b0)] <- 0
  rate <- base
  rate[use_pref] <- b0[use_pref] * (1 - u[use_pref]) + pref[use_pref] * u[use_pref]
  rate[is.na(rate)] <- 0
  flag[use_pref] <- flags[cbind(which(use_pref), match(pref_t[use_pref], tr))]
  flag[no_base & is.na(pref)] <- "no_rate_zero"
  flag[special] <- "special_provision_ch98_99"

  pairs$rate <- rate
  pairs$treatment <- ifelse(use_pref, pref_t, base_t)
  pairs$base_treatment <- base_t
  pairs$sched_line <- sched$line[idx]
  pairs$flag <- ifelse(nzchar(proxy) & flag == "", proxy, ifelse(nzchar(proxy), paste(flag, proxy, sep = ";"), flag))
  pairs
}

## --- Weights: Statistics Canada -----------------------------------------------

#' Annual Canadian imports by HS10 x country from the StatCan CIMT open data.
#'
#' @param path  CIMT-CICM_Imp_<year>.zip as downloaded from
#'              https://www150.statcan.gc.ca/n1/pub/71-607-x/2021004/zip/,
#'              the extracted ODPFN014_*.csv (HS10 detail), or a cache written
#'              by ca_write_weights_cache() (columns line, partner, value,
#'              qty, uom)
#' @return data.frame line, partner, value (CAD), qty, uom
ca_read_cimt <- function(path) {
  stopifnot(file.exists(path))
  if (grepl("[.]zip$", path, ignore.case = TRUE)) {
    inner <- utils::unzip(path, list = TRUE)$Name
    f <- grep("ODPFN014_[0-9]+N?[.]csv$", inner, value = TRUE)
    if (length(f) != 1) stop("No HS10 file (ODPFN014_*.csv) in ", path)
    td <- tempfile("cimt"); dir.create(td)
    on.exit(unlink(td, recursive = TRUE), add = TRUE)
    utils::unzip(path, files = f, exdir = td, junkpaths = TRUE)
    path <- file.path(td, basename(f))
  }
  hdr <- names(utils::read.csv(path, nrows = 1, check.names = FALSE))
  if (all(c("line", "partner", "value", "qty", "uom") %in% hdr)) {
    ## na.strings = "": Namibia's ISO2 code is "NA"
    w <- utils::read.csv(path, colClasses = c(line = "character", partner = "character",
                                              uom = "character", value = "numeric",
                                              qty = "numeric"), na.strings = c("", "NaN"))
    return(w[, c("line", "partner", "value", "qty", "uom")])
  }
  message("  Reading ", basename(path), " (HS10 x country x province x month) ...")
  if (requireNamespace("data.table", quietly = TRUE)) {
    x <- data.table::fread(path, select = c(2, 3, 6, 7, 8), colClasses = "character",
                           col.names = c("line", "partner", "value", "qty", "uom"),
                           na.strings = "", showProgress = FALSE)
    x[, `:=`(value = as.numeric(value), qty = as.numeric(qty))]
    w <- x[, list(value = sum(value), qty = sum(qty), uom = uom[1L]), by = c("line", "partner")]
    w <- as.data.frame(w)
  } else {
    x <- utils::read.csv(path, colClasses = "character", check.names = FALSE, na.strings = "")
    x <- data.frame(line = x[[2]], partner = x[[3]], value = as.numeric(x[[6]]),
                    qty = as.numeric(x[[7]]), uom = x[[8]], stringsAsFactors = FALSE)
    key <- paste(x$line, x$partner)
    first <- !duplicated(key)
    w <- x[first, c("line", "partner", "uom")]
    w$value <- as.vector(tapply(x$value, key, sum)[key[first]])
    w$qty <- as.vector(tapply(x$qty, key, sum)[key[first]])
  }
  w$qty[w$uom %in% c("", "N/A")] <- NA
  w[w$value > 0, c("line", "partner", "value", "qty", "uom")]
}

#' Write the annual HS10 x country aggregate, so later runs skip the 300 MB read.
ca_write_weights_cache <- function(w, file) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  con <- if (grepl("[.]gz$", file)) gzfile(file, "w") else file(file, "w")
  on.exit(close(con))
  utils::write.csv(w, con, row.names = FALSE, na = "")
  invisible(file)
}

## --- One call: a path of schedules -> pairs with a rate per step ---------------

#' Applied rates for each step of a path.
#'
#' @param weights ca_read_cimt() output
#' @param steps   list of steps, each a list with
#'                  label     name of the step, e.g. "2026" (becomes rate_2026)
#'                  schedule  path to the TPHS .accdb/.csv, or a ca_schedule()
#'                  date      date the country list is read for (default: Jan 1
#'                            of the label if it is a year)
#'                  overlays  optional surtax CSVs (see ts_overlay)
#'                  overlay_mode "annual" (time-weighted over the year of the
#'                            label) or "point" (in force on date)
#' @return list(pairs = weights + rate_<label> columns, detail = per-step
#'         treatment and flag summaries)
ca_path_rates <- function(weights, steps, pref_utilization = 1,
                          eligibility_file = ts_path("canada", "country_treatments.csv")) {
  cache <- list()
  detail <- list()
  for (st in steps) {
    lab <- as.character(st$label)
    sch <- st$schedule
    if (is.character(sch)) {
      if (is.null(cache[[sch]])) {
        message("  Schedule ", basename(sch))
        cache[[sch]] <- ca_schedule(ca_read_tphs(sch))
      }
      sch <- cache[[sch]]
    }
    date <- as.Date(st$date %||% if (grepl("^[0-9]{4}$", lab)) paste0(lab, "-01-01") else NA)
    if (is.na(date)) stop("Step ", lab, " needs a date")
    message(sprintf("  Step %s: schedule rates, countries as of %s", lab, date))
    a <- ca_applied_rates(weights, sch, ca_eligibility(date, eligibility_file), pref_utilization)
    rate <- a$rate
    if (length(st$overlays)) {
      year <- if (identical(st$overlay_mode %||% "annual", "annual") && grepl("^[0-9]{4}$", lab)) as.integer(lab)
      ov <- ts_overlay(weights, st$overlays, date = date, year = year)
      rate <- rate + ov
      message(sprintf("  Step %s: surtax overlay adds %.3f pp to the trade-weighted rate", lab,
                      100 * sum(ov * weights$value) / sum(weights$value)))
    }
    weights[[paste0("rate_", lab)]] <- rate
    detail[[lab]] <- list(
      treatment = stats::aggregate(list(value = a$value), list(treatment = a$treatment), sum),
      flags = stats::aggregate(list(value = a$value, pairs = 1), list(flag = a$flag), sum),
      overall = sum(a$rate * a$value) / sum(a$value))
  }
  list(pairs = weights, detail = detail)
}
