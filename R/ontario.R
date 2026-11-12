## ---------------------------------------------------------------------------
##  ontario.R
##
##  Translating national GTAP results for Canada into results for Ontario.
##
##  The method in one paragraph (docs/ONTARIO_CONVERSION.md has the detail):
##  GTAP gives the per-cent change in each Canadian industry's gross value
##  added (GVA) and labour use. Each Ontario industry is assumed to change by
##  the same per cent as its Canadian GTAP sector, so Ontario's dollar change
##  is Ontario's own GDP (or jobs) in that industry, from Statistics Canada,
##  times that per cent. Ontario's total therefore differs from Canada's only
##  because Ontario has a different mix of industries.
##
##    GDP   per cent  = average change in GVA over the window
##                      / average GVA in the reference run           (GTAP)
##          base      = GDP at basic prices, chained 2017 dollars,
##                      table 36-10-0711-01, detailed NAICS industries
##
##    Jobs  per cent  = policy vs reference difference in labour supplied
##                      (qes) at the END of the window, skilled and
##                      unskilled combined                           (GTAP)
##          base      = employees, table 14-10-0202-01, plus
##                      agricultural employees, table 32-10-0216-01
##
##  Every judgement call lives in a CSV in ontario/, not in this file:
##    gtap_activities.csv          the 34 GTAP activities and their names
##    concordance_gdp.csv          NAICS (36-10-0711-01) -> GTAP activity
##    concordance_employment.csv   NAICS (14-10-0202-01, 32-10-0216-01) -> GTAP
##    statcan-cache/               the Statistics Canada extracts, cached
##
##  Depends on har_utils.R, indicators.R, rundynam.R and workbook.R.
## ---------------------------------------------------------------------------

ON_DIR <- Sys.getenv("ONTARIO_DIR", unset = "ontario")
on_path <- function(...) file.path(ON_DIR, ...)

## Activity codes are compared without regard to case: HARr may lower-case set
## elements ("a_agricult") while the CSVs keep GTAP's own spelling.
on_key <- function(x) tolower(trimws(as.character(x)))

## ---------------------------------------------------------------------------
## 1. Reference tables in ontario/
## ---------------------------------------------------------------------------

on_read_csv <- function(file) {
  utils::read.csv(file, colClasses = "character", check.names = FALSE,
                  na.strings = character(0), encoding = "UTF-8")
}

on_activities      <- function() on_read_csv(on_path("gtap_activities.csv"))
on_concordance_gdp <- function() on_read_csv(on_path("concordance_gdp.csv"))
on_concordance_jobs <- function() {
  x <- on_read_csv(on_path("concordance_employment.csv"))
  x$weight <- as.numeric(x$weight)
  x
}

## Readable name for an activity code (or a pooled "a+b+c" group).
on_activity_name <- function(codes) {
  a <- on_activities()
  vapply(as.character(codes), function(cd) {
    parts <- strsplit(cd, "+", fixed = TRUE)[[1]]
    nm <- a$name[match(on_key(parts), on_key(a$gtap_activity))]
    nm[is.na(nm)] <- parts[is.na(nm)]
    if (length(parts) > 1) paste0("Pooled: ", paste(nm, collapse = " + ")) else nm
  }, character(1), USE.NAMES = FALSE)
}

## ---------------------------------------------------------------------------
## 2. Statistics Canada data, through cansim, with a local cache
## ---------------------------------------------------------------------------
##
## Every table is stored in ontario/statcan-cache/ as a small tidy CSV with the
## same columns:  source_table, naics_code, industry, year, ontario, canada
## next to a .txt file saying when it was fetched. The cache is used by
## default, so the code runs offline and gives the same answer twice. Ask for
## refresh = TRUE to download again; if StatCan cannot be reached the cache is
## used instead, with a warning.

on_statcan <- function(table, tidy, refresh = FALSE) {
  stem <- gsub("-", "", table)
  csv  <- on_path("statcan-cache", paste0(stem, ".csv"))
  info <- on_path("statcan-cache", paste0(stem, ".txt"))

  if (!refresh && file.exists(csv)) return(on_read_cache(csv))

  got <- tryCatch({
    if (!requireNamespace("cansim", quietly = TRUE)) {
      stop("the 'cansim' package is not installed: install.packages(\"cansim\")")
    }
    tidy(as.data.frame(cansim::get_cansim(table)), table)
  }, error = function(e) e)

  if (inherits(got, "error")) {
    if (file.exists(csv)) {
      warning(sprintf("Could not download table %s (%s). Using the cached copy from %s.",
                      table, conditionMessage(got), on_cache_date(info)), call. = FALSE)
      return(on_read_cache(csv))
    }
    stop(sprintf("Could not download table %s and there is no cached copy: %s",
                 table, conditionMessage(got)), call. = FALSE)
  }

  dir.create(dirname(csv), showWarnings = FALSE, recursive = TRUE)
  utils::write.csv(got, csv, row.names = FALSE, na = "")
  writeLines(c(
    paste0("table:   ", table),
    paste0("fetched: ", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
    paste0("rows:    ", nrow(got)),
    paste0("years:   ", paste(range(got$year), collapse = "-")),
    paste0("source:  https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=", stem, "01"),
    "licence: Statistics Canada Open Licence"), info)
  got
}

on_read_cache <- function(csv) {
  x <- on_read_csv(csv)
  x$year    <- as.integer(x$year)
  x$ontario <- suppressWarnings(as.numeric(x$ontario))
  x$canada  <- suppressWarnings(as.numeric(x$canada))
  x
}

on_cache_date <- function(info) {
  if (!file.exists(info)) return("an unknown date")
  l <- grep("^fetched:", readLines(info, warn = FALSE), value = TRUE)
  if (length(l)) trimws(sub("^fetched:", "", l[1])) else "an unknown date"
}

## Pull the NAICS code out of "Crop production [111]". Newer cansim versions
## also carry it in a separate "Classification Code for ..." column.
on_naics <- function(x) {
  col <- grep("^North American Industry Classification System", names(x), value = TRUE)[1]
  lab <- as.character(x[[col]])
  has <- grepl("\\[[^]]+\\]\\s*$", lab)
  code <- rep(NA_character_, length(lab))
  code[has] <- sub("^.*\\[([^]]+)\\]\\s*$", "\\1", lab[has])
  cc <- paste("Classification Code for", col)
  if (any(!has) && cc %in% names(x)) code[!has] <- gsub("^\\[|\\]$", "", x[[cc]][!has])
  list(code = code, name = trimws(sub("\\s*\\[[^]]+\\]\\s*$", "", lab)))
}

on_year <- function(x) as.integer(substr(as.character(x$REF_DATE), 1, 4))

## Table 36-10-0711-01: GDP at basic prices by industry, provinces and
## territories. Only chained (2017) dollars are kept: current dollars are
## suppressed for the most recent years. The table has no Canada row, so
## Canada is the sum of the 13 provinces and territories (missing if any one
## of them is missing).
on_tidy_gdp <- function(x, table = "36-10-0711") {
  x <- x[x$Prices == "Chained (2017) dollars" & on_year(x) >= 2017, , drop = FALSE]
  n <- on_naics(x)
  key <- paste(n$code, on_year(x), sep = "|")
  on  <- tapply(ifelse(x$GEO == "Ontario", x$VALUE, 0), key, sum)
  ca  <- tapply(x$VALUE, key, sum)                     # NA if any P/T is NA
  first <- !duplicated(key)
  out <- data.frame(source_table = table, naics_code = n$code[first],
                    industry = n$name[first], year = on_year(x)[first],
                    stringsAsFactors = FALSE)
  k <- key[first]
  out$ontario <- as.numeric(on[k]); out$canada <- as.numeric(ca[k])
  out
}

## Table 14-10-0202-01: employees by industry (SEPH), annual. All employees.
on_tidy_seph <- function(x, table = "14-10-0202") {
  x <- x[x$`Type of employee` == "All employees" & x$GEO %in% c("Ontario", "Canada") &
           on_year(x) >= 2017, , drop = FALSE]
  on_two_geos(x, on_naics(x), table)
}

## Table 32-10-0216-01: employees in the agriculture sector, by province.
on_tidy_ag <- function(x, table = "32-10-0216") {
  x <- x[x$Statistics == "Total number of employees" & x$GEO %in% c("Ontario", "Canada") &
           on_year(x) >= 2017, , drop = FALSE]
  n <- list(code = rep("AG", nrow(x)),
            name = rep("Agriculture: total number of employees", nrow(x)))
  on_two_geos(x, n, table)
}

on_two_geos <- function(x, n, table) {
  key <- paste(n$code, on_year(x), sep = "|")
  first <- !duplicated(key)
  out <- data.frame(source_table = table, naics_code = n$code[first],
                    industry = n$name[first], year = on_year(x)[first],
                    stringsAsFactors = FALSE)
  pick <- function(g) {
    v <- x$VALUE[x$GEO == g]; names(v) <- key[x$GEO == g]
    as.numeric(v[key[first]])
  }
  out$ontario <- pick("Ontario"); out$canada <- pick("Canada")
  out
}

on_gdp_data  <- function(refresh = FALSE) on_statcan("36-10-0711", on_tidy_gdp, refresh)
on_jobs_data <- function(refresh = FALSE) {
  rbind(on_statcan("14-10-0202", on_tidy_seph, refresh),
        on_statcan("32-10-0216", on_tidy_ag, refresh))
}

## Concordance tables refer to sources by their full number (14-10-0202-01);
## the cache uses the short form cansim takes (14-10-0202).
on_short_table <- function(x) sub("-01$", "", x)

## ---------------------------------------------------------------------------
## 3. GTAP: base-year levels and the scenario's per-cent changes, for Canada
## ---------------------------------------------------------------------------

#' Base-year levels by activity, from an updated database (dat-*.har).
#'
#'   output        sum over commodities of MAKB  (output at basic prices)
#'   intermediates sum of VDFP + VMFP             (at purchasers' prices)
#'   gva           output - intermediates        (GVA at basic prices, the
#'                                                same concept as table
#'                                                36-10-0711-01)
#'   labour_*      EVOS for each labour endowment (the base for qes)
#'
#' The region's GDP at market prices (expenditure side) rides along as an
#' attribute, for the memo comparison with qgdp.
on_base_levels <- function(d, region = "Canada") {
  need <- c("makb", "vdfp", "vmfp", "evos")
  if (!has_headers(d, need)) {
    stop("The base-year database needs headers ", paste(toupper(need), collapse = ", "), ".")
  }
  region <- on_region(d, region)
  output <- colSums(sl_last(d$makb, region))
  ints   <- colSums(sl_last(d$vdfp, region)) + colSums(sl_last(d$vmfp, region))
  evos   <- sl_last(d$evos, region)                     # endowment x activity
  lab    <- grep("lab", rownames(evos), ignore.case = TRUE, value = TRUE)
  if (!length(lab)) stop("No labour endowment (a name containing 'lab') in EVOS.")

  acts <- names(output)
  out <- data.frame(gtap_activity = acts, output = as.numeric(output),
                    intermediates = as.numeric(ints[acts]), stringsAsFactors = FALSE)
  out$gva <- out$output - out$intermediates
  for (l in lab) out[[paste0("labour_", l)]] <- as.numeric(evos[l, acts])

  m <- tryCatch(gtap_macro(d, NULL), error = function(e) NULL)
  attr(out, "gdp")    <- if (is.null(m)) NA_real_ else m$GDP[match(on_key(region), on_key(m$Region))]
  attr(out, "labour") <- lab
  attr(out, "region") <- region
  out
}

#' The region's element name as the files spell it ("Canada" -> "canada").
on_region <- function(d, region) {
  reg <- dimnames(d$makb)[[3]]
  hit <- reg[on_key(reg) == on_key(region)]
  if (!length(hit)) stop(sprintf("Region '%s' is not in the database (%s).", region,
                                 paste(reg, collapse = ", ")))
  hit[1]
}

#' Look up rows / columns of a matrix by name, ignoring case.
on_pick <- function(m, rows = NULL, cols = NULL) {
  r <- if (is.null(rows)) seq_len(nrow(m)) else match(on_key(rows), on_key(rownames(m)))
  k <- if (is.null(cols)) seq_len(ncol(m)) else match(on_key(cols), on_key(colnames(m)))
  if (anyNA(r) || anyNA(k)) stop("Element names in the solution do not match the database.")
  m[r, k, drop = FALSE]
}

#' Year-on-year % changes of a variable for one run, as a list of arrays
#' (one per year, already sliced to the region and to the TOTAL column).
on_sol_series <- function(sol, meta, var, case, years, region) {
  m <- meta[meta$Case == case & meta$Year %in% years, , drop = FALSE]
  m <- m[order(m$Year), , drop = FALSE]
  if (!all(years %in% m$Year)) {
    stop(sprintf("Run '%s' has no solution for %s.", case,
                 paste(setdiff(years, m$Year), collapse = ", ")))
  }
  out <- lapply(m$Label, function(l) {
    v <- sol_var(sol[[l]], var, region)
    if (is.null(v)) stop(sprintf("Variable '%s' is not in solution '%s'.", var, l))
    v
  })
  stats::setNames(out, m$Year)
}

#' Average change in GVA by activity over the window, Canada.
#'
#' This is wb_sectoral_gdp() with the conventions fixed: output at basic
#' prices (MAKB) chained with qo, intermediates at purchasers' prices chained
#' with qint. Both the change and the level it is divided by use the SAME
#' definition of GVA, which the prototype workbook did not.
on_gva_change <- function(d_base, sol, meta, region, years, policy, reference) {
  tab <- wb_sectoral_gdp(d_base, sol, meta, region, years,
                         policy_case = policy, reference_case = reference,
                         var_output = "qo", var_int = "qint",
                         output_basis = "makb", int_basis = "purchasers")
  if (is.null(tab)) stop("Could not chain qo and qint: check both are in every solution.")
  body <- tab[tab$Activity != "Total", , drop = FALSE]
  lv <- attr(tab, "levels")
  out <- data.frame(
    gtap_activity = body$Activity,
    gva_ref    = as.numeric(rowMeans(lv$base_gva)[body$Activity]),   # US$ million
    gva_change = body$GVA,
    gva_pct    = body$`GVA (%)`,
    stringsAsFactors = FALSE)
  attr(out, "pct") <- lv$pct          # qo / qint year by year, for the workbook
  out
}

#' Per-cent difference in labour at the end of the window, by activity.
#'
#' For each labour type l the cumulative index over the window is
#'   I_l = product over years of (1 + qes/100)
#' and the labour volume at the end of the window is EVOS_l x I_l. Adding the
#' labour types, the per-cent change is
#'   100 x ( sum_l EVOS_l I_l(policy) / sum_l EVOS_l I_l(reference) - 1 )
#' which is exactly the deck's weighted average of each type's cumulative
#' difference, weighted by the reference run's volume of each type.
#'
#' Alternative measure (workbook: Calc_Jobs, columns N-Q): labour AVERAGED over
#' the window instead of taken at its end, the same averaging used for GDP:
#'   average labour = sum_l EVOS_l x mean over years of I_l(t)
#'   jobs_avg_pct   = 100 x ( average labour, policy / average labour, reference - 1 )
#' It is reported alongside for comparison; the Ontario job figures use the
#' end-of-window measure, as the workbook does.
on_labour_change <- function(base, sol, meta, region, years, policy, reference,
                             var = "qes") {
  lab  <- attr(base, "labour")
  acts <- base$gtap_activity
  index <- function(case) {
    s <- on_sol_series(sol, meta, var, case, years, region)
    mats <- lapply(s, function(m) 1 + on_pick(m, lab, acts) / 100)
    path <- Reduce(`*`, mats, accumulate = TRUE)        # cumulative index, year by year
    list(cum = path[[length(path)]], avg = Reduce(`+`, path) / length(path), yearly = s)
  }
  ir <- index(reference); ip <- index(policy)
  q0 <- t(as.matrix(base[, paste0("labour_", lab), drop = FALSE]))   # lab x act
  q_ref <- colSums(q0 * ir$cum); q_pol <- colSums(q0 * ip$cum)
  out <- data.frame(gtap_activity = acts, labour_base = colSums(q0),
                    labour_ref_end = q_ref, labour_pol_end = q_pol,
                    jobs_pct = ifelse(q_ref > 0, 100 * (q_pol / q_ref - 1), 0),
                    stringsAsFactors = FALSE)
  out$labour_ref_avg <- colSums(q0 * ir$avg)
  out$labour_pol_avg <- colSums(q0 * ip$avg)
  out$jobs_avg_pct   <- ifelse(out$labour_ref_avg > 0,
                               100 * (out$labour_pol_avg / out$labour_ref_avg - 1), 0)
  for (k in seq_along(lab)) {
    out[[paste0("pct_", lab[k])]] <- 100 * (ip$cum[k, ] / ir$cum[k, ] - 1)
  }
  attr(out, "yearly") <- list(ref = ir$yearly, pol = ip$yearly)
  out
}

#' Memo: real GDP at market prices (qgdp) over the same window, Canada.
on_qgdp_change <- function(gdp0, sol, meta, region, years, policy, reference) {
  if (is.null(gdp0) || is.na(gdp0)) stop("No base-year GDP level for the qgdp memo.")
  path <- function(case) {
    q <- unlist(lapply(on_sol_series(sol, meta, "qgdp", case, years, region), as.numeric))
    list(pct = q, level = gdp0 * cumprod(1 + q / 100))
  }
  r <- path(reference); p <- path(policy)
  change <- mean(p$level - r$level)
  list(gdp_base = gdp0, ref_avg = mean(r$level), change = change,
       pct = 100 * change / mean(r$level), qgdp_ref = r$pct, qgdp_pol = p$pct)
}

## ---------------------------------------------------------------------------
## 4. From Canada to Ontario
## ---------------------------------------------------------------------------

#' GDP: every detailed NAICS industry takes its GTAP sector's per cent.
on_gdp_ontario <- function(gva, data, conc, year = NULL, acts = on_activities()) {
  year <- year %||% max(data$year[!is.na(data$ontario)])
  d <- data[data$year == year, , drop = FALSE]
  lines <- conc[nzchar(conc$gtap_activity), c("naics_code", "naics_industry", "gtap_activity")]
  i <- match(lines$naics_code, d$naics_code)
  lines$ontario <- d$ontario[i]
  lines$canada  <- d$canada[i]
  lines$pct     <- gva$gva_pct[match(on_key(lines$gtap_activity), on_key(gva$gtap_activity))]
  lines$ontario_change <- lines$ontario * lines$pct / 100
  lines$canada_change  <- lines$canada  * lines$pct / 100

  sum_by <- function(v) {
    s <- tapply(v, on_key(lines$gtap_activity), sum, na.rm = TRUE)
    as.numeric(s[on_key(acts$gtap_activity)]) %|na|% 0
  }
  sector <- data.frame(
    gtap_activity = acts$gtap_activity, name = acts$name,
    pct = gva$gva_pct[match(on_key(acts$gtap_activity), on_key(gva$gtap_activity))],
    ontario = sum_by(lines$ontario), ontario_change = sum_by(lines$ontario_change),
    canada  = sum_by(lines$canada),  canada_change  = sum_by(lines$canada_change),
    stringsAsFactors = FALSE)
  sector$ontario_share <- 100 * sector$ontario / sector$canada

  total <- data.frame(
    ontario = sum(sector$ontario), ontario_change = sum(sector$ontario_change),
    canada  = sum(sector$canada),  canada_change  = sum(sector$canada_change))
  total$ontario_pct <- 100 * total$ontario_change / total$ontario
  total$canada_pct  <- 100 * total$canada_change  / total$canada

  list(year = year, naics = lines, sector = sector, total = total,
       statcan_total = d[d$naics_code == "T001", c("ontario", "canada")])
}

#' Jobs: every employment line takes its GTAP sector's per cent. A line can
#' point at several activities joined by "+", which pools them: their labour
#' volumes are added before the per cent is taken.
on_jobs_ontario <- function(lab, data, conc, year = NULL, ag_year = NULL) {
  src <- on_short_table(conc$source_table)
  seph <- data[data$source_table == "14-10-0202", , drop = FALSE]
  ag   <- data[data$source_table == "32-10-0216", , drop = FALSE]
  year    <- year    %||% max(seph$year[!is.na(seph$ontario)])
  ag_year <- ag_year %||% max(ag$year[!is.na(ag$ontario) & ag$year <= year])

  yr <- ifelse(src == "32-10-0216", ag_year, year)
  i  <- match(paste(src, conc$naics_code, yr), paste(data$source_table, data$naics_code, data$year))
  lines <- conc[, c("source_table", "naics_code", "industry", "weight", "gtap_activity")]
  lines$year    <- yr
  lines$ontario <- conc$weight * data$ontario[i]
  lines$canada  <- conc$weight * data$canada[i]

  groups <- unique(conc$gtap_activity)
  if (all(on_key(unlist(strsplit(groups, "+", fixed = TRUE))) %in% on_key(on_activities()$gtap_activity))) {
    groups <- on_group_order(groups)
  }
  gpct <- vapply(groups, function(g) {
    m <- match(on_key(strsplit(g, "+", fixed = TRUE)[[1]]), on_key(lab$gtap_activity))
    if (anyNA(m)) return(NA_real_)
    r <- sum(lab$labour_ref_end[m]); p <- sum(lab$labour_pol_end[m])
    if (r > 0) 100 * (p / r - 1) else 0
  }, numeric(1))
  lines$pct <- unname(gpct[lines$gtap_activity])
  lines$ontario_change <- lines$ontario * lines$pct / 100
  lines$canada_change  <- lines$canada  * lines$pct / 100

  sum_by <- function(v) as.numeric(tapply(v, factor(lines$gtap_activity, groups), sum, na.rm = TRUE))
  group <- data.frame(
    gtap_activity = groups, name = on_activity_name(groups), pct = unname(gpct),
    ontario = sum_by(lines$ontario), ontario_change = sum_by(lines$ontario_change),
    canada  = sum_by(lines$canada),  canada_change  = sum_by(lines$canada_change),
    stringsAsFactors = FALSE)
  total <- data.frame(
    ontario = sum(group$ontario), ontario_change = sum(group$ontario_change),
    canada  = sum(group$canada),  canada_change  = sum(group$canada_change))
  total$ontario_pct <- 100 * total$ontario_change / total$ontario
  total$canada_pct  <- 100 * total$canada_change  / total$canada

  list(year = year, ag_year = ag_year, lines = lines, group = group, total = total)
}

`%|na|%` <- function(a, b) { a[is.na(a)] <- b; a }

#' Employment groups in GTAP sector order (a pool sits where its first member does).
on_group_order <- function(groups, acts = on_activities()) {
  first <- vapply(strsplit(groups, "+", fixed = TRUE), `[`, character(1), 1)
  groups[order(match(on_key(first), on_key(acts$gtap_activity)))]
}

## ---------------------------------------------------------------------------
## 5. The whole calculation
## ---------------------------------------------------------------------------

#' Everything, from objects already in memory (used by the Shiny tab).
#'
#' @param d_base  updated database at the end of the year before the window
#' @param sol,meta solutions (named list) and their Label / Case / Year table
#' @param years   reporting window, e.g. 2025:2029
on_compute <- function(d_base, sol, meta, years, policy = "Policy",
                       reference = "Rerun", region = "Canada",
                       gdp_year = NULL, jobs_year = NULL, ag_year = NULL,
                       refresh = FALSE, base_file = NA_character_) {
  years <- sort(as.integer(years))
  ## Every year of the window must be there for both runs: averaging over a
  ## shorter window than asked for would give a different number, not a
  ## rougher one.
  for (cs in c(policy, reference)) {
    miss <- setdiff(years, meta$Year[meta$Case %in% cs])
    if (length(miss)) stop(sprintf("Run '%s' has no solution loaded for %s.", cs,
                                   paste(miss, collapse = ", ")))
  }
  region <- on_region(d_base, region)
  base <- on_base_levels(d_base, region)
  gva  <- on_gva_change(d_base, sol, meta, region, years, policy, reference)
  lab  <- on_labour_change(base, sol, meta, region, years, policy, reference)
  qg   <- tryCatch(on_qgdp_change(attr(base, "gdp"), sol, meta, region, years, policy, reference),
                   error = function(e) NULL)

  gdp  <- on_gdp_ontario(gva, on_gdp_data(refresh), on_concordance_gdp(), gdp_year)
  jobs <- on_jobs_ontario(lab, on_jobs_data(refresh), on_concordance_jobs(), jobs_year, ag_year)

  res <- list(
    settings = data.frame(
      Setting = c("Region", "Reporting window", "Policy run", "Reference run",
                  "Base-year database", "GDP data", "Employment data",
                  "Agricultural employment data", "Prepared"),
      Value = c(pretty_elems(region, "Region"), paste(range(years), collapse = "-"), policy, reference,
                base_file,
                sprintf("36-10-0711-01, %d, chained (2017) dollars", gdp$year),
                sprintf("14-10-0202-01, %d, all employees", jobs$year),
                sprintf("32-10-0216-01, %d, total employees", jobs$ag_year),
                format(Sys.time(), "%Y-%m-%d %H:%M")),
      stringsAsFactors = FALSE),
    years = years, base = base, gva = gva, labour = lab, qgdp = qg,
    gdp = gdp, jobs = jobs)
  res$checks <- on_checks(res)
  res
}

#' Everything, from a RunDynam results folder (used by the script).
#'
#' The base-year database defaults to the reference run's updated database
#' for the year before the window opens (e.g. dat-bs1b-br1r-2024.har for a
#' 2025-2029 window), falling back to the base run's.
on_convert <- function(run_dir, years, policy = "Policy", reference = "Rerun",
                       region = "Canada", base_har = NULL, ...) {
  years <- sort(as.integer(years))
  idx <- rd_index(run_dir)
  if (is.null(idx)) stop("No files found in ", run_dir)

  m <- idx[idx$Kind == "Solution" & idx$Case %in% c(policy, reference) &
             idx$`Year to` %in% years, , drop = FALSE]
  for (cs in c(policy, reference)) {
    miss <- setdiff(years, m$`Year to`[m$Case == cs])
    if (length(miss)) stop(sprintf("No %s solution for %s in %s.", cs,
                                   paste(miss, collapse = ", "), run_dir))
  }
  sol <- list()
  for (i in seq_len(nrow(m))) {
    message("Reading ", m$File[i])
    sol[[m$Label[i]]] <- read_sl4_file(m$path[i])
  }
  meta <- data.frame(Label = m$Label, Case = m$Case, Year = m$`Year to`,
                     stringsAsFactors = FALSE)

  base_har <- base_har %||% on_find_base(idx, min(years) - 1L, reference)
  message("Base-year levels from ", basename(base_har))
  d0 <- read_har_file(base_har)
  on_compute(d0, sol, meta, years, policy, reference, region,
             base_file = basename(base_har), ...)
}

on_find_base <- function(idx, year, reference = "Rerun") {
  db <- idx[idx$Kind == "Updated database" & idx$`Year to` %in% year, , drop = FALSE]
  if (!nrow(db)) stop(sprintf("No updated database (dat-*-%d.har) for %d: give base_har.", year, year))
  pref <- unique(c(reference, "Rerun", "Base", "Policy"))
  db$path[order(match(db$Case, pref))][1]
}

## ---------------------------------------------------------------------------
## 6. Checks
## ---------------------------------------------------------------------------

on_checks <- function(res) {
  out <- list()
  add <- function(check, result, ok, note = "") {
    status <- if (is.na(ok)) "Info" else if (isTRUE(ok)) "OK" else "Review"
    out[[length(out) + 1L]] <<- data.frame(Check = check, Result = result,
                                           Status = status, Note = note,
                                           stringsAsFactors = FALSE)
  }
  acts <- on_activities()
  base <- res$base; gdp <- res$gdp; jobs <- res$jobs

  hit <- on_key(acts$gtap_activity) %in% on_key(base$gtap_activity)
  add("GTAP activities match ontario/gtap_activities.csv",
      sprintf("%d of %d found in the database", sum(hit), nrow(acts)), all(hit),
      "Update gtap_activities.csv and both concordances if the aggregation changes.")

  conc <- on_concordance_gdp()
  unm <- conc$naics_code[conc$type == "detail" & !nzchar(conc$gtap_activity)]
  add("Every detailed NAICS industry is mapped to a GTAP activity",
      if (length(unm)) paste("unmapped:", paste(unm, collapse = ", ")) else "all mapped",
      !length(unm))

  nod <- gdp$naics$naics_code[is.na(gdp$naics$ontario) | is.na(gdp$naics$canada)]
  add(sprintf("Statistics Canada GDP is available for every mapped industry (%d)", gdp$year),
      if (length(nod)) paste("missing:", paste(nod, collapse = ", ")) else "none missing",
      !length(nod), "Missing values count as zero.")

  zero <- gdp$sector$gtap_activity[gdp$sector$ontario <= 0]
  add("Every GTAP activity has some Ontario GDP",
      if (length(zero)) paste(zero, collapse = ", ") else "yes", !length(zero))

  st <- gdp$statcan_total
  if (nrow(st)) {
    add("Sum of detailed industries vs StatCan 'All industries' (Ontario)",
        sprintf("%.1f vs %.1f (%.2f%%)", gdp$total$ontario, st$ontario[1],
                100 * (gdp$total$ontario / st$ontario[1] - 1)), NA,
        "Chained-dollar series are not additive, so a small gap is expected. Shares use the sum of the detailed industries.")
  }

  noj <- with(jobs$lines, paste(source_table, naics_code)[is.na(ontario) | is.na(canada)])
  add(sprintf("Employment data available for every mapped line (%d, agriculture %d)",
              jobs$year, jobs$ag_year),
      if (length(noj)) paste("missing:", paste(noj, collapse = "; ")) else "none missing",
      !length(noj), "SEPH suppresses some cells; change the concordance to a coarser code if this fails.")

  bad <- jobs$group$gtap_activity[is.na(jobs$group$pct)]
  add("Every employment group refers to known GTAP activities",
      if (length(bad)) paste(bad, collapse = ", ") else "yes", !length(bad))

  d1 <- abs(sum(gdp$sector$ontario_change) - sum(gdp$naics$ontario_change, na.rm = TRUE))
  add("Ontario GDP change: sum over sectors = sum over NAICS industries",
      sprintf("difference %.2e", d1), d1 < 1e-6)

  if (!is.null(res$qgdp)) {
    sec <- 100 * sum(res$gva$gva_change) / sum(res$gva$gva_ref)
    add("Canada, GTAP: real GDP at market prices (qgdp) vs sum of industry GVA",
        sprintf("%.3f%% vs %.3f%% (gap %.3f pp)", res$qgdp$pct, sec, res$qgdp$pct - sec), NA,
        "Expected to differ: qgdp also counts net taxes on products. See docs/GDP_TOTALS.md.")
  }
  add("Conventions", "GVA = MAKB output - intermediates at purchasers' prices; jobs = qes at end of window",
      NA, "Ontario totals are GDP at basic prices, the same concept as table 36-10-0711-01.")
  do.call(rbind, out)
}

## ---------------------------------------------------------------------------
## 7. Output
## ---------------------------------------------------------------------------

#' Tidy result tables with plain column names, ready to print or export.
on_tables <- function(res) {
  g <- res$gdp; j <- res$jobs
  money <- "C$ million, chained 2017"
  gdp_sector <- with(g$sector, data.frame(
    `GTAP activity` = gtap_activity, Sector = name, `Change (%)` = pct,
    `Ontario base GDP` = ontario, `Ontario change` = ontario_change,
    `Canada base GDP` = canada, `Canada change` = canada_change,
    `Ontario share of Canada (%)` = ontario_share, check.names = FALSE))
  gdp_sector <- rbind(gdp_sector, data.frame(
    `GTAP activity` = "Total", Sector = "Total, all industries (GDP at basic prices)",
    `Change (%)` = NA, `Ontario base GDP` = g$total$ontario,
    `Ontario change` = g$total$ontario_change, `Canada base GDP` = g$total$canada,
    `Canada change` = g$total$canada_change,
    `Ontario share of Canada (%)` = 100 * g$total$ontario / g$total$canada, check.names = FALSE))

  jobs_group <- with(j$group, data.frame(
    `GTAP activity` = gtap_activity, Sector = name, `Change (%)` = pct,
    `Ontario jobs` = ontario, `Ontario change` = ontario_change,
    `Canada jobs` = canada, `Canada change` = canada_change, check.names = FALSE))
  jobs_group <- rbind(jobs_group, data.frame(
    `GTAP activity` = "Total", Sector = "Total, all mapped industries", `Change (%)` = NA,
    `Ontario jobs` = j$total$ontario, `Ontario change` = j$total$ontario_change,
    `Canada jobs` = j$total$canada, `Canada change` = j$total$canada_change, check.names = FALSE))

  summary <- data.frame(
    Measure = c("GDP at basic prices: change", "GDP at basic prices: change (%)",
                "GDP at basic prices: base level", "Employment: change (jobs)",
                "Employment: change (%)", "Employment: base level"),
    Units = c(money, "%", money, "jobs", "%", "jobs"),
    Ontario = c(g$total$ontario_change, g$total$ontario_pct, g$total$ontario,
                j$total$ontario_change, j$total$ontario_pct, j$total$ontario),
    Canada = c(g$total$canada_change, g$total$canada_pct, g$total$canada,
               j$total$canada_change, j$total$canada_pct, j$total$canada),
    stringsAsFactors = FALSE)

  li <- match(on_key(res$gva$gtap_activity), on_key(res$labour$gtap_activity))
  canada_gtap <- data.frame(
    `GTAP activity` = res$gva$gtap_activity,
    Sector = on_activity_name(res$gva$gtap_activity),
    `Average GVA, reference (US$ million)` = res$gva$gva_ref,
    `Average change in GVA (US$ million)` = res$gva$gva_change,
    `GVA change (%)` = res$gva$gva_pct,
    `Labour change at end of window (%)` = res$labour$jobs_pct[li],
    `Labour change, average over window (%)` = res$labour$jobs_avg_pct[li],
    check.names = FALSE)
  ## total row, as on the workbook's Calc_GDP and Calc_Jobs sheets (row 39)
  L <- res$labour
  canada_gtap <- rbind(canada_gtap, data.frame(
    `GTAP activity` = "Total", Sector = "Total, all activities",
    `Average GVA, reference (US$ million)` = sum(res$gva$gva_ref),
    `Average change in GVA (US$ million)` = sum(res$gva$gva_change),
    `GVA change (%)` = 100 * sum(res$gva$gva_change) / sum(res$gva$gva_ref),
    `Labour change at end of window (%)` = 100 * (sum(L$labour_pol_end) / sum(L$labour_ref_end) - 1),
    `Labour change, average over window (%)` = 100 * (sum(L$labour_pol_avg) / sum(L$labour_ref_avg) - 1),
    check.names = FALSE))
  memo <- NULL
  if (!is.null(res$qgdp)) {
    sec <- 100 * sum(res$gva$gva_change) / sum(res$gva$gva_ref)
    memo <- data.frame(
      Item = c("Real GDP at market prices, qgdp (GTAP, Canada)",
               "Sum of industry GVA (GTAP, Canada)",
               "Gap: net taxes on products and items not attributed to industries"),
      `Average change (%)` = c(res$qgdp$pct, sec, res$qgdp$pct - sec),
      check.names = FALSE)
  }
  list(summary = summary, gdp_sector = gdp_sector, gdp_naics = g$naics,
       jobs_group = jobs_group, jobs_lines = j$lines, canada_gtap = canada_gtap,
       memo = memo, checks = res$checks, settings = res$settings)
}

#' Write the results to an .xlsx file (plain tables, one per sheet).
on_write_results <- function(res, file) {
  tb <- on_tables(res)
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#DCE6F1",
                              wrapText = TRUE, valign = "top")
  put <- function(sheet, x, title) {
    if (is.null(x)) return(invisible())
    openxlsx::addWorksheet(wb, sheet)
    openxlsx::writeData(wb, sheet, title, startRow = 1)
    openxlsx::addStyle(wb, sheet, openxlsx::createStyle(textDecoration = "bold", fontSize = 13), 1, 1)
    openxlsx::writeData(wb, sheet, x, startRow = 3, headerStyle = hs)
    num <- which(vapply(x, is.numeric, logical(1)))
    if (length(num)) openxlsx::addStyle(wb, sheet, openxlsx::createStyle(numFmt = "#,##0.00"),
                                        rows = 4:(nrow(x) + 3), cols = num, gridExpand = TRUE)
    openxlsx::setColWidths(wb, sheet, seq_along(x), "auto")
    openxlsx::freezePane(wb, sheet, firstActiveRow = 4)
  }
  put("Summary", tb$summary, "Ontario and Canada: headline results")
  put("GDP by sector", tb$gdp_sector, "GDP at basic prices by GTAP sector (C$ million, chained 2017)")
  put("GDP by NAICS", tb$gdp_naics, "GDP by detailed NAICS industry (C$ million, chained 2017)")
  put("Jobs by sector", tb$jobs_group, "Employment by GTAP sector")
  put("Jobs by NAICS", tb$jobs_lines, "Employment by NAICS line")
  put("Canada (GTAP)", tb$canada_gtap, "GTAP results for Canada that drive the conversion")
  put("GDP FYI", tb$memo, "FYI: why the national GDP change differs from the sum of industries")
  put("Checks", tb$checks, "Checks")
  put("Settings", tb$settings, "Settings")
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  on_xlsx_tidy(file)
}

## ---------------------------------------------------------------------------
## 8. Filling the stand-alone Excel workbook
## ---------------------------------------------------------------------------
##
## The template (ontario/Ontario_Conversion_Template.xlsx) marks every input
## block with a named range, so this only needs the names, not cell addresses:
##   base_source, base_gdp, base_codes, base_output, base_int, base_lab1, base_lab2
##   FirstYear, NYears, RefRun, ScenarioName
##   in_qo_ref, in_qo_pol, in_qint_ref, in_qint_pol,
##   in_qes1_ref, in_qes1_pol, in_qes2_ref, in_qes2_pol, in_qgdp

#' Remove references to parts that do not exist from a saved .xlsx.
#'
#' openxlsx (4.2.x) links every sheet to a drawing part it never writes. Excel
#' tolerates that, but stricter readers (and Excel's repair check, on some
#' versions) do not, so every workbook written here goes through this.
on_xlsx_tidy <- function(file) {
  file <- normalizePath(file)          # zip() below works from another folder
  tmp <- tempfile("xlsx_"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  zip::unzip(file, exdir = tmp)
  rel_dir <- file.path(tmp, "xl", "worksheets", "_rels")
  for (r in list.files(rel_dir, full.names = TRUE)) {
    x <- paste(readLines(r, warn = FALSE, encoding = "UTF-8"), collapse = "")
    rels <- regmatches(x, gregexpr("<Relationship [^>]*/>", x))[[1]]
    target <- sub('.*Target="([^"]*)".*', "\\1", rels)
    gone <- !grepl("^https?:", target) &
      !file.exists(file.path(dirname(dirname(r)), target))
    for (g in rels[gone]) x <- sub(g, "", x, fixed = TRUE)
    writeLines(x, r, useBytes = TRUE)
  }
  parts <- list.files(tmp, recursive = TRUE, all.files = TRUE)
  parts <- c("[Content_Types].xml", setdiff(parts, "[Content_Types].xml"))
  unlink(file)
  zip::zip(file, parts, root = tmp, mode = "mirror")
  invisible(file)
}

on_named <- function(wb) {
  nm <- openxlsx::getNamedRegions(wb)
  data.frame(name = as.character(nm), sheet = attr(nm, "sheet"),
             pos = attr(nm, "position"), stringsAsFactors = FALSE)
}

## Write a value or matrix at the top-left of a named range.
on_put <- function(wb, regions, name, x) {
  r <- regions[regions$name == name, , drop = FALSE]
  if (!nrow(r)) stop("The template has no named range '", name, "'.")
  tl <- sub(":.*$", "", gsub("\\$", "", r$pos[1]))
  col <- openxlsx::convertFromExcelRef(gsub("[0-9]", "", tl))
  row <- as.integer(gsub("[^0-9]", "", tl))
  if (is.matrix(x)) x <- as.data.frame(x)
  openxlsx::writeData(wb, r$sheet[1], x, startCol = col, startRow = row,
                      colNames = FALSE, rowNames = FALSE)
}

#' Fill the template with base-year data and, optionally, a scenario.
#'
#' @param base     on_base_levels() output
#' @param res      on_compute() output, or NULL to fill the base data only
on_fill_workbook <- function(template, file, base, res = NULL,
                             base_file = "", scenario = "") {
  wb <- openxlsx::loadWorkbook(template)
  rg <- on_named(wb)
  codes <- openxlsx::read.xlsx(template, namedRegion = "base_codes", colNames = FALSE)[[1]]
  i <- match(on_key(codes), on_key(base$gtap_activity))
  if (anyNA(i)) stop("The template's activities do not match the database: ",
                     paste(codes[is.na(i)], collapse = ", "))
  lab <- attr(base, "labour")
  if (length(lab) != 2L) stop("The workbook holds exactly two labour types; the database has ",
                              length(lab), ". Use the R results instead.")
  on_put(wb, rg, "base_source", base_file)
  on_put(wb, rg, "base_gdp", attr(base, "gdp"))
  on_put(wb, rg, "base_output", base$output[i])
  on_put(wb, rg, "base_int", base$intermediates[i])
  on_put(wb, rg, "base_lab1", base[[paste0("labour_", lab[1])]][i])
  on_put(wb, rg, "base_lab2", base[[paste0("labour_", lab[2])]][i])

  if (!is.null(res)) {
    yrs <- res$years
    if (length(yrs) > 15) stop("The workbook holds at most 15 years.")
    on_put(wb, rg, "FirstYear", min(yrs))
    on_put(wb, rg, "NYears", length(yrs))
    on_put(wb, rg, "RefRun", res$settings$Value[res$settings$Setting == "Reference run"])
    if (nzchar(scenario)) on_put(wb, rg, "ScenarioName", scenario)
    grid <- function(m) {                     # items x years, in template order
      m <- m[match(on_key(codes), on_key(rownames(m))), as.character(yrs), drop = FALSE]
      unname(m)
    }
    p <- attr(res$gva, "pct")
    on_put(wb, rg, "in_qo_ref",   grid(p$out_ref)); on_put(wb, rg, "in_qo_pol",   grid(p$out_pol))
    on_put(wb, rg, "in_qint_ref", grid(p$int_ref)); on_put(wb, rg, "in_qint_pol", grid(p$int_pol))
    yl <- attr(res$labour, "yearly")
    qes_grid <- function(s, l) {
      m <- sapply(s, function(a) on_pick(a, lab[l], codes)[1, ])
      matrix(m, nrow = length(codes))
    }
    on_put(wb, rg, "in_qes1_ref", qes_grid(yl$ref, 1)); on_put(wb, rg, "in_qes1_pol", qes_grid(yl$pol, 1))
    on_put(wb, rg, "in_qes2_ref", qes_grid(yl$ref, 2)); on_put(wb, rg, "in_qes2_pol", qes_grid(yl$pol, 2))
    if (!is.null(res$qgdp)) {
      on_put(wb, rg, "in_qgdp", rbind(res$qgdp$qgdp_ref, res$qgdp$qgdp_pol))
    }
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  on_xlsx_tidy(file)
}
