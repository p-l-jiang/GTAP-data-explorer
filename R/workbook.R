## ---------------------------------------------------------------------------
##  workbook.R
##
##  The calculations the Excel workbook performs by hand, done in code.
##
##  The pattern throughout the workbook is the same one:
##
##    1. Take a level for every item in the base year (2024) out of the
##       updated database.
##    2. Chain it forward with each run's year-on-year percentage changes:
##         L(t) = L(t-1) * (1 + pct(t)/100)
##    3. Difference the two runs year by year.
##    4. Average the differences over the reporting window.
##
##  Checked against the results workbook, sheet "2025-2040 Sectoral GDP",
##  block N198:Q233: wb_sectoral_gdp() reproduces the average level changes and
##  their percentage equivalents to every digit the spreadsheet carries. See
##  scripts/verify_sectoral.R.
## ---------------------------------------------------------------------------

## --- Pulling one variable out of a solution --------------------------------

#' Extract a variable from a solution, collapsing the subtotal dimension to
#' TOTAL and optionally slicing to one region.
#'
#' Returns a named numeric vector indexed by whatever dimension is left, or a
#' single number if nothing is left.
sol_var <- function(sol, var, region = NULL) {
  if (is.null(sol) || is.null(sol[[var]])) return(NULL)
  x <- sol[[var]]
  if (is.null(dim(x))) return(x)
  dn <- dimnames(x)
  if (is.null(dn)) return(as.vector(x))

  ## subtotal dimension -> TOTAL (last element if not labelled)
  k <- which(tolower(names(dn) %||% "") == "subtotal")
  if (length(k)) {
    els <- dn[[k[1]]]
    pick <- which(tolower(els) == "total")
    if (!length(pick)) pick <- length(els)
    x <- wb_slice(x, k[1], pick)
    dn <- dimnames(x)
  }

  ## region dimension -> the requested region
  if (!is.null(region) && !is.null(dn)) {
    hit <- which(vapply(dn, function(e) region %in% e, logical(1)))
    if (length(hit)) {
      j <- hit[length(hit)]           # the last matching dim is the region
      x <- wb_slice(x, j, match(region, dn[[j]]))
    }
  }
  d <- dim(x)
  if (is.null(d) || length(d) == 0L) return(as.vector(x))
  if (length(d) == 1L) return(stats::setNames(as.vector(x), dimnames(x)[[1]]))
  ## more than one dimension left: return as-is for the caller to handle
  x
}

## Drop dimension k of an array by taking index i.
wb_slice <- function(x, k, i) {
  idx <- lapply(dim(x), seq_len)
  idx[[k]] <- i
  y <- do.call(`[`, c(list(x), idx, list(drop = FALSE)))
  keep <- seq_along(dim(y))[-k]
  if (!length(keep)) return(as.vector(y))
  array(as.vector(y), dim = dim(y)[keep], dimnames = dimnames(y)[keep])
}

#' Year-on-year percentage changes for one variable, as items x years.
#'
#' `sol` is the named list of loaded solutions; `meta` maps each name to a Case
#' and a Year. Returns a matrix with items in rows and years in columns.
wb_pct_matrix <- function(sol, meta, var, case, years, region = NULL) {
  m <- meta[meta$Case == case & meta$Year %in% years, , drop = FALSE]
  if (!nrow(m)) return(NULL)
  m <- m[order(m$Year), , drop = FALSE]
  cols <- list()
  items <- NULL
  for (i in seq_len(nrow(m))) {
    v <- sol_var(sol[[m$Label[i]]], var, region)
    if (is.null(v) || !is.null(dim(v))) return(NULL)
    if (is.null(items)) items <- names(v) %||% as.character(seq_along(v))
    cols[[as.character(m$Year[i])]] <- as.numeric(v[items])
  }
  if (!length(cols)) return(NULL)
  out <- do.call(cbind, cols)
  rownames(out) <- items
  out
}

#' Chain a base-year level forward with year-on-year percentage changes.
wb_chain <- function(base_levels, pct) {
  items <- intersect(names(base_levels), rownames(pct))
  if (!length(items)) return(NULL)
  L <- as.numeric(base_levels[items])
  out <- matrix(NA_real_, length(items), ncol(pct),
                dimnames = list(items, colnames(pct)))
  for (j in seq_len(ncol(pct))) {
    L <- L * (1 + as.numeric(pct[items, j]) / 100)
    out[, j] <- L
  }
  out
}

## --- Base-year levels from an updated database -----------------------------

#' Output, intermediate inputs and value added by activity, one region.
#'
#' The workbook labels its base-year output column `MAKEBACT`: the MAKE matrix
#' at BASIC prices, summed over commodities to give a total by activity. That
#' is the default here. The alternatives are exposed because the choice moves
#' every number downstream and is worth being deliberate about:
#'
#'   makb  sum over c of MAKB(c,a,r) -- output at basic prices, i.e. including
#'         the net output tax. GVA then = factor cost + net output tax.
#'   maks  sum over c of MAKS(c,a,r) -- output at supply prices, which is
#'         identically total production cost, so GVA = factor cost exactly
#'         (this is the EVFP column sum, to the last decimal).
#'   vosb  VOSB(c,r) -- output by COMMODITY rather than activity. Only
#'         comparable when the make matrix is diagonal.
#'
#' Intermediates default to purchasers' prices (VDFP + VMFP), matching `qf`,
#' which is the variable the workbook chains them with.
wb_base_activity <- function(d, region,
                             output_basis = c("makb", "maks", "vosb"),
                             int_basis = c("purchasers", "basic")) {
  output_basis <- match.arg(output_basis)
  int_basis <- match.arg(int_basis)
  if (!has_headers(d, c("vdfp", "vmfp"))) return(NULL)

  out <- switch(
    output_basis,
    makb = if (has_headers(d, "makb")) colSums(sl_last(d$makb, region)) else NULL,
    maks = if (has_headers(d, "maks")) colSums(sl_last(d$maks, region)) else NULL,
    vosb = if (has_headers(d, "vosb")) sl_col(d$vosb, region) else NULL)
  if (is.null(out)) return(NULL)

  int <- if (identical(int_basis, "basic")) {
    if (!has_headers(d, c("vdfb", "vmfb"))) return(NULL)
    colSums(sl_last(d$vdfb, region)) + colSums(sl_last(d$vmfb, region))
  } else {
    colSums(sl_last(d$vdfp, region)) + colSums(sl_last(d$vmfp, region))
  }

  items <- intersect(names(out), names(int))
  if (!length(items)) {
    ## VOSB is indexed by commodity; line it up positionally as a last resort
    if (length(out) == length(int)) {
      names(out) <- names(int)
      items <- names(int)
    } else {
      return(NULL)
    }
  }
  out <- out[items]; int <- int[items]
  list(output = out, intermediates = int, gva = out - int,
       basis = c(output = output_basis, intermediates = int_basis))
}

#' Every candidate base-year definition side by side.
#'
#' Compare these against the workbook's column L to confirm which convention
#' the spreadsheet was built on before trusting anything downstream.
wb_base_candidates <- function(d, region) {
  if (is.null(d)) return(NULL)
  g <- function(f) tryCatch(f(), error = function(e) NULL)
  makb <- g(function() colSums(sl_last(d$makb, region)))
  maks <- g(function() colSums(sl_last(d$maks, region)))
  vosb <- g(function() sl_col(d$vosb, region))
  intp <- g(function() colSums(sl_last(d$vdfp, region)) + colSums(sl_last(d$vmfp, region)))
  intb <- g(function() colSums(sl_last(d$vdfb, region)) + colSums(sl_last(d$vmfb, region)))
  evfp <- g(function() colSums(sl_last(d$evfp, region)))
  items <- names(makb %||% maks %||% intp)
  if (is.null(items)) return(NULL)
  pick <- function(v) if (is.null(v)) rep(NA_real_, length(items)) else as.numeric(v[items])
  df <- data.frame(
    Activity = items,
    `Activity name` = pretty_elems(items, "Activity"),
    `Output: MAKB (basic prices)` = pick(makb),
    `Output: MAKS (supply prices)` = pick(maks),
    `Output: VOSB (by commodity)` = pick(vosb),
    `Intermediates: purchasers' prices` = pick(intp),
    `Intermediates: basic prices` = pick(intb),
    `Factor cost: EVFP` = pick(evfp),
    check.names = FALSE, stringsAsFactors = FALSE)
  tot <- df[1, , drop = FALSE]
  tot$Activity <- "Total"; tot$`Activity name` <- "Total, all activities"
  for (n in names(df)[-(1:2)]) tot[[n]] <- sum(df[[n]], na.rm = TRUE)
  rbind(df, tot)
}

#' Regional GDP levels, for the macro forecast sheets.
wb_base_gdp <- function(d, sets = NULL) {
  m <- gtap_macro(d, sets)
  if (is.null(m)) return(NULL)
  stats::setNames(m$GDP, m$Region)
}

## --- The headline table ----------------------------------------------------

#' Sectoral output, intermediates and GVA: average level change over a window.
#'
#' This is the "2025-2040 Sectoral GDP" block at N198:Q233 in the workbook, and
#' the figures the analysis is actually built on.
#'
#' @param d_base updated database for the base year (levels come from here)
#' @param sol,meta loaded solutions and their Case/Year lookup
#' @param region region code, e.g. "Canada"
#' @param years reporting window, e.g. 2025:2029
#' @param policy_case,reference_case which runs to difference
wb_sectoral_gdp <- function(d_base, sol, meta, region, years,
                            policy_case = "Policy", reference_case = "Base",
                            var_output = "qo", var_int = "qint",
                            output_basis = "makb", int_basis = "purchasers") {
  bl <- wb_base_activity(d_base, region, output_basis, int_basis)
  if (is.null(bl)) return(NULL)

  ## Only years for which BOTH runs have a solution can be chained. Silently
  ## averaging over a year that one run is missing would be a wrong number,
  ## not a smaller one, so the usable set is computed explicitly.
  have <- function(cs) sort(meta$Year[meta$Case == cs & !is.na(meta$Year)])
  yrs <- sort(intersect(intersect(years, have(policy_case)), have(reference_case)))
  if (!length(yrs)) return(NULL)

  po_r <- wb_pct_matrix(sol, meta, var_output, reference_case, yrs, region)
  po_p <- wb_pct_matrix(sol, meta, var_output, policy_case,    yrs, region)
  pi_r <- wb_pct_matrix(sol, meta, var_int,    reference_case, yrs, region)
  pi_p <- wb_pct_matrix(sol, meta, var_int,    policy_case,    yrs, region)
  if (is.null(po_r) || is.null(po_p) || is.null(pi_r) || is.null(pi_p)) return(NULL)

  ob <- wb_chain(bl$output, po_r); op <- wb_chain(bl$output, po_p)
  ib <- wb_chain(bl$intermediates, pi_r); ip <- wb_chain(bl$intermediates, pi_p)
  if (is.null(ob) || is.null(op) || is.null(ib) || is.null(ip)) return(NULL)
  items <- Reduce(intersect, list(rownames(ob), rownames(op),
                                  rownames(ib), rownames(ip)))
  if (!length(items)) return(NULL)
  ob <- ob[items, , drop = FALSE]; op <- op[items, , drop = FALSE]
  ib <- ib[items, , drop = FALSE]; ip <- ip[items, , drop = FALSE]
  gb <- ob - ib; gp <- op - ip

  d_out <- rowMeans(op - ob); d_int <- rowMeans(ip - ib); d_gva <- rowMeans(gp - gb)
  b_out <- rowMeans(ob);      b_int <- rowMeans(ib);      b_gva <- rowMeans(gb)

  tab <- data.frame(
    Activity = items,
    `Activity name` = pretty_elems(items, "Activity"),
    Output = as.numeric(d_out),
    Intermediates = as.numeric(d_int),
    GVA = as.numeric(d_gva),
    `Output (%)` = zdiv(as.numeric(d_out), as.numeric(b_out), 100),
    `Intermediates (%)` = zdiv(as.numeric(d_int), as.numeric(b_int), 100),
    `GVA (%)` = zdiv(as.numeric(d_gva), as.numeric(b_gva), 100),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  ## Total row: levels sum; percentages are the ratio of the summed averages,
  ## exactly as the workbook computes them on its "Act Total" line.
  tot <- data.frame(
    Activity = "Total",
    `Activity name` = "Total, all activities",
    Output = sum(d_out), Intermediates = sum(d_int), GVA = sum(d_gva),
    `Output (%)` = zdiv(sum(d_out), sum(b_out), 100),
    `Intermediates (%)` = zdiv(sum(d_int), sum(b_int), 100),
    `GVA (%)` = zdiv(sum(d_gva), sum(b_gva), 100),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  out <- rbind(tab, tot)
  attr(out, "levels") <- list(
    base_output = ob, policy_output = op,
    base_int = ib, policy_int = ip,
    base_gva = gb, policy_gva = gp,
    base_year_levels = bl,
    pct = list(out_ref = po_r, out_pol = po_p, int_ref = pi_r, int_pol = pi_p)
  )
  attr(out, "years") <- yrs
  attr(out, "requested_years") <- years
  attr(out, "basis") <- bl$basis
  attr(out, "cases") <- c(policy = policy_case, reference = reference_case)
  out
}

#' The year-by-year detail behind one activity, for auditing a single row.
wb_sectoral_detail <- function(tab, activity) {
  lv <- attr(tab, "levels")
  if (is.null(lv) || !activity %in% rownames(lv$base_output)) return(NULL)
  yrs <- colnames(lv$base_output)
  g <- function(m) as.numeric(m[activity, ])
  data.frame(
    Year = as.integer(yrs),
    `Output: reference` = g(lv$base_output),
    `Output: policy` = g(lv$policy_output),
    `Output: change` = g(lv$policy_output) - g(lv$base_output),
    `Intermediates: reference` = g(lv$base_int),
    `Intermediates: policy` = g(lv$policy_int),
    `Intermediates: change` = g(lv$policy_int) - g(lv$base_int),
    `GVA: reference` = g(lv$base_gva),
    `GVA: policy` = g(lv$policy_gva),
    `GVA: change` = g(lv$policy_gva) - g(lv$base_gva),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

## --- Generic level forecasts for the macro sheets --------------------------

#' Chain any region-indexed variable into a level path, all runs at once.
#'
#' Covers the "2025-2040 Forecasts" and "GDP 2025-2040" sheets: pick qgdp and
#' the GDP base levels and you have the level forecast by scenario.
wb_level_forecast <- function(base_levels, sol, meta, var, years,
                              cases = c("Base", "Rerun", "Policy"), region = NULL) {
  rows <- list()
  for (cs in cases) {
    pct <- wb_pct_matrix(sol, meta, var, cs, years, region)
    if (is.null(pct)) next
    lv <- wb_chain(base_levels, pct)
    if (is.null(lv)) next
    rows[[cs]] <- data.frame(
      Case = cs,
      Item = rep(rownames(lv), times = ncol(lv)),
      `Item name` = rep(pretty_elems(rownames(lv)), times = ncol(lv)),
      Year = rep(as.integer(colnames(lv)), each = nrow(lv)),
      Level = as.vector(lv),
      `Per cent change` = as.vector(pct[rownames(lv), , drop = FALSE]),
      check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  out$Case <- factor(out$Case, levels = cases)
  out[order(out$Item, out$Case, out$Year), , drop = FALSE]
}

#' Deviation of one run from another on a level forecast.
wb_forecast_deviation <- function(fc, policy = "Policy", reference = "Base") {
  if (is.null(fc)) return(NULL)
  a <- fc[fc$Case == policy, c("Item", "Item name", "Year", "Level")]
  b <- fc[fc$Case == reference, c("Item", "Year", "Level")]
  if (!nrow(a) || !nrow(b)) return(NULL)
  names(a)[4] <- "Policy"; names(b)[3] <- "Reference"
  m <- merge(a, b, by = c("Item", "Year"))
  if (!nrow(m)) return(NULL)
  m$Difference <- m$Policy - m$Reference
  m$`Per cent difference` <- zdiv(m$Difference, m$Reference, 100)
  m[order(m$Item, m$Year), , drop = FALSE]
}

## --- Simple per-year variable tables (the many "effect" sheets) ------------

#' One variable, every run, every year, as a tidy table.
#'
#' This is the shape most of the workbook's smaller sheets are in: a variable
#' down the rows, years across the columns, one block per run.
wb_variable_panel <- function(sol, meta, var, region = NULL,
                              cases = c("Base", "Rerun", "Policy")) {
  rows <- list()
  for (i in seq_len(nrow(meta))) {
    if (!meta$Case[i] %in% cases) next
    v <- sol_var(sol[[meta$Label[i]]], var, region)
    if (is.null(v) || !is.null(dim(v))) next
    items <- names(v) %||% as.character(seq_along(v))
    rows[[length(rows) + 1L]] <- data.frame(
      Case = meta$Case[i], Year = meta$Year[i],
      Item = items, `Item name` = pretty_elems(items),
      Value = as.numeric(v),
      check.names = FALSE, stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  out$Case <- factor(out$Case, levels = cases)
  out[order(out$Item, out$Case, out$Year), , drop = FALSE]
}

#' Cumulative compounding of year-on-year percentage changes.
#'
#' The workbook's "(Cumulative)" columns. Year-on-year percentage changes do
#' not add; they compound.
wb_cumulate <- function(panel) {
  if (is.null(panel)) return(NULL)
  key <- paste(panel$Case, panel$Item, sep = "\r")
  panel <- panel[order(key, panel$Year), , drop = FALSE]
  key <- paste(panel$Case, panel$Item, sep = "\r")
  panel$Cumulative <- unlist(lapply(split(panel$Value, key), function(v) {
    100 * (cumprod(1 + v / 100) - 1)
  }), use.names = FALSE)
  panel
}

## --- Verification ----------------------------------------------------------

#' Checks on a sectoral GDP table.
#'
#' Every row is an independent recomputation of something the table asserts.
#' Run these before quoting a figure. Values are US$ million unless noted.
wb_sectoral_checks <- function(tab, d_base = NULL, region = NULL) {
  if (is.null(tab)) return(NULL)
  lv <- attr(tab, "levels"); yrs <- attr(tab, "years")
  req_yrs <- attr(tab, "requested_years"); bas <- attr(tab, "basis")
  cs <- attr(tab, "cases")
  body <- tab[tab$Activity != "Total", , drop = FALSE]
  tot  <- tab[tab$Activity == "Total", , drop = FALSE]
  res <- list()
  add <- function(check, value, status, note = "") {
    res[[length(res) + 1L]] <<- data.frame(
      Check = check, Result = value, Status = status, Note = note,
      stringsAsFactors = FALSE)
  }
  fm <- function(x, d = 6) formatC(x, format = "g", digits = d)
  ok <- function(t) if (isTRUE(t)) "OK" else "Review"

  ## 1. Value added is output less intermediates, row by row.
  r1 <- max(abs(body$Output - body$Intermediates - body$GVA))
  add("GVA equals output less intermediates, every activity",
      paste("largest residual", fm(r1)), ok(r1 < 1e-6),
      "Holds by construction; a non-zero value means the chains fell out of alignment.")

  ## 2. The total row is the sum of the activity rows.
  r2 <- max(abs(c(sum(body$Output) - tot$Output,
                  sum(body$Intermediates) - tot$Intermediates,
                  sum(body$GVA) - tot$GVA)))
  add("Total row equals the sum of the activities",
      paste("largest residual", fm(r2)), ok(r2 < 1e-6))

  ## 3. Percentages recomputed independently from the level paths.
  b_out <- rowMeans(lv$base_output); b_gva <- rowMeans(lv$base_gva)
  p_out <- 100 * rowMeans(lv$policy_output - lv$base_output) / b_out
  p_gva <- 100 * rowMeans(lv$policy_gva - lv$base_gva) / b_gva
  r3 <- max(abs(c(p_out - body$`Output (%)`, p_gva - body$`GVA (%)`)), na.rm = TRUE)
  add("Percentages equal mean change over mean reference level",
      paste("largest residual", fm(r3), "pp"), ok(r3 < 1e-9),
      "The workbook stores this as a fraction and formats it as a percentage.")

  ## 4. First-year chained level reproduced directly from the base year.
  bl <- lv$base_year_levels
  first <- lv$base_output[, 1]
  direct <- bl$output[names(first)] * (1 + lv$pct$out_ref[names(first), 1] / 100)
  r4 <- max(abs(first - direct))
  add("First chained year reproduces L x (1 + pct/100)",
      paste("largest residual", fm(r4)), ok(r4 < 1e-8),
      "Confirms the chain starts from the base-year database, not from an index.")

  ## 5. Every requested year was actually available for both runs.
  missing <- setdiff(req_yrs, yrs)
  add("Every requested year has a solution in both runs",
      if (length(missing)) paste(length(missing), "missing:",
                                 paste(missing, collapse = ", "))
      else paste(length(yrs), "years used:", paste(range(yrs), collapse = "-")),
      ok(!length(missing)),
      "Years without a solution in both runs are excluded rather than averaged over.")

  ## 6. No activity silently dropped between the database and the solutions.
  n_db <- length(bl$output); n_used <- nrow(body)
  add("Activity coverage",
      sprintf("%d in the base database, %d carried through", n_db, n_used),
      ok(n_db == n_used),
      "A gap means an activity is missing from the qo or qint arrays.")

  ## 7. Percentage changes look like percentages, not fractions.
  mx <- max(abs(c(lv$pct$out_ref, lv$pct$out_pol)), na.rm = TRUE)
  add("Percentage changes are on a percentage scale",
      paste("largest absolute change", fm(mx), "%"), ok(mx > 1e-4 && mx < 500),
      "A value near zero would suggest fractions were read as percentages.")

  ## 8. Which conventions produced these numbers.
  add("Base-year conventions",
      sprintf("output = %s, intermediates = %s", toupper(bas[["output"]]),
              bas[["intermediates"]]), "Info",
      "The workbook labels its base-year output column MAKEBACT.")
  add("Runs differenced",
      sprintf("%s less %s", cs[["policy"]], cs[["reference"]]), "Info",
      "The workbook differences against the base run; RunDynam's own convention is the rerun.")

  ## 9. The base-year database satisfies the accounting identities.
  if (!is.null(d_base)) {
    ck <- tryCatch(gtap_checks(d_base), error = function(e) NULL)
    if (!is.null(ck)) {
      bad <- sum(ck$Status != "OK")
      add("Base-year database passes the accounting identities",
          sprintf("%d of %d identities OK", nrow(ck) - bad, nrow(ck)), ok(bad == 0),
          "Full detail on the Data checks tab.")
    }
  }
  do.call(rbind, res)
}

## --- Value added versus GDP -------------------------------------------------

#' Tax-revenue variables present in a solution file.
#'
#' GDP at market prices is value added plus net taxes on products, so the sum
#' of sectoral GVA changes will not equal the national GDP change. Which
#' variables carry the tax side depends on the TABLO in use, so rather than
#' assume names, this reports what the loaded solution actually contains.
sol_tax_variables <- function(sol) {
  if (is.null(sol) || !length(sol)) return(NULL)
  v <- names(sol)
  pat <- "tax|taxr|tarrev|duty|tariff|indtax|revenue"
  hit <- sort(v[grepl(pat, v, ignore.case = TRUE)])
  if (!length(hit)) return(NULL)
  data.frame(
    Variable = hit,
    Description = var_label(hit, with_code = FALSE),
    Units = var_units(hit),
    Dimensions = vapply(hit, function(z) {
      x <- sol[[z]]
      if (is.null(dim(x))) "scalar" else paste(names(dimnames(x)) %||% dim(x), collapse = " x ")
    }, character(1)),
    check.names = FALSE, stringsAsFactors = FALSE)
}

#' Bridge from gross value added to GDP, in levels, from the updated databases.
#'
#' This avoids guessing at variable names entirely. For each year it reads the
#' updated database for each run and decomposes GDP into value added plus every
#' category of net product tax, then differences the runs. What is left over
#' after value added is precisely the tax wedge.
#'
#' Note that these are nominal levels from the databases, whereas the sectoral
#' tables chain quantity indices. The two answer slightly different questions:
#' this bridge explains the composition of the gap, not the last decimal of it.
wb_gdp_bridge <- function(idx, region, years,
                          policy_case = "Policy", reference_case = "Base",
                          tick = NULL) {
  if (is.null(idx)) return(NULL)
  files <- idx[idx$Kind == "Updated database" &
                 idx$Case %in% c(policy_case, reference_case) &
                 idx$`Year to` %in% years, , drop = FALSE]
  if (!nrow(files)) return(NULL)
  files <- files[order(files$`Year to`, match(files$Case, RD_ROLES)), , drop = FALSE]

  rows <- list()
  for (i in seq_len(nrow(files))) {
    if (is.function(tick)) tick(i, nrow(files), files$File[i])
    d <- tryCatch(HARr::read_har(files$path[i], toLowerCase = TRUE),
                  error = function(e) NULL)
    if (is.null(d)) next
    rec <- tryCatch(gtap_gdp_reconciliation(d, NULL), error = function(e) NULL)
    rm(d); gc(verbose = FALSE)
    if (is.null(rec)) next
    r <- rec[rec$Region == region, , drop = FALSE]
    if (!nrow(r)) next
    r$Case <- files$Case[i]; r$Year <- files$`Year to`[i]
    rows[[length(rows) + 1L]] <- r
  }
  if (!length(rows)) return(NULL)
  p <- do.call(rbind, rows)

  comps <- c("Gross value added", "Output taxes", "Intermediate input taxes",
             "Investment input taxes", "Household consumption taxes",
             "Government consumption taxes", "Import duties", "Export taxes",
             "GDP (expenditure)")
  comps <- intersect(comps, names(p))
  a <- p[p$Case == policy_case, c("Year", comps), drop = FALSE]
  b <- p[p$Case == reference_case, c("Year", comps), drop = FALSE]
  yrs <- intersect(a$Year, b$Year)
  if (!length(yrs)) return(NULL)
  a <- a[match(yrs, a$Year), , drop = FALSE]
  b <- b[match(yrs, b$Year), , drop = FALSE]

  out <- data.frame(Component = comps, stringsAsFactors = FALSE, check.names = FALSE)
  out$`Reference level` <- vapply(comps, function(k) mean(b[[k]]), numeric(1))
  out$`Policy level`    <- vapply(comps, function(k) mean(a[[k]]), numeric(1))
  out$Change <- out$`Policy level` - out$`Reference level`
  gdp <- out$Change[out$Component == "GDP (expenditure)"]
  out$`Share of the GDP change (%)` <- if (length(gdp) && abs(gdp) > 1e-9)
    100 * out$Change / gdp else NA_real_
  tax <- out$Component != "Gross value added" & out$Component != "GDP (expenditure)"
  extra <- data.frame(
    Component = "Net taxes on products, all heads",
    `Reference level` = sum(out$`Reference level`[tax]),
    `Policy level` = sum(out$`Policy level`[tax]),
    Change = sum(out$Change[tax]),
    `Share of the GDP change (%)` = if (length(gdp) && abs(gdp) > 1e-9)
      100 * sum(out$Change[tax]) / gdp else NA_real_,
    check.names = FALSE, stringsAsFactors = FALSE)
  out <- rbind(out[out$Component != "GDP (expenditure)", , drop = FALSE], extra,
               out[out$Component == "GDP (expenditure)", , drop = FALSE])
  attr(out, "years") <- yrs
  attr(out, "cases") <- c(policy = policy_case, reference = reference_case)
  out
}
