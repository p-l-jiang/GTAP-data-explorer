## ---------------------------------------------------------------------------
##  indicators.R
##
##  Economically meaningful tables built from the raw GTAP v7-structure
##  headers: gross output, gross value added, GDP from both sides of the
##  accounts, effective tariff rates, trade intensities, and a set of
##  integrity checks.
##
##  All the identities implemented here were verified numerically against the
##  supplied basedata.har before being coded (see README, "Accounting
##  identities"). Values are in the database's own units: US$ million.
## ---------------------------------------------------------------------------

## --- Array slicing helpers (robust to singleton dimensions) ----------------

## x[, , r] for a 3-d array, always returning a matrix
sl_last <- function(x, r) {
  y <- x[, , r, drop = FALSE]
  array(as.vector(y), dim = dim(y)[1:2], dimnames = dimnames(y)[1:2])
}
## x[, r, ] for a 3-d array, always returning a matrix
sl_mid <- function(x, r) {
  y <- x[, r, , drop = FALSE]
  array(as.vector(y), dim = dim(y)[c(1, 3)], dimnames = dimnames(y)[c(1, 3)])
}
## x[, r] for a matrix, always returning a named vector
sl_col <- function(x, r) {
  stats::setNames(as.vector(x[, r, drop = TRUE]), rownames(x))
}

zdiv <- function(a, b, mult = 1) {
  out <- rep(NA_real_, length(a))
  ok <- is.finite(b) & abs(b) > 1e-9
  out[ok] <- mult * a[ok] / b[ok]
  out
}

## --- 1. Macro table by region ----------------------------------------------

gtap_macro <- function(d, sets = NULL) {
  reg <- set_elements(d, sets, "reg")
  if (!length(reg)) return(NULL)
  g <- function(code) gh(d, code)

  cs <- function(code) {
    x <- g(code); if (is.null(x)) return(stats::setNames(rep(0, length(reg)), reg))
    v <- colSums(x); v[reg]
  }
  hh  <- cs("vdpp") + cs("vmpp")
  gov <- cs("vdgp") + cs("vmgp")
  inv <- cs("vdip") + cs("vmip")

  exp_fob <- if (!is.null(g("vfob"))) apply(g("vfob"), 2, sum)[reg] else rep(0, length(reg))
  vst_r   <- if (!is.null(g("vst")))  colSums(g("vst"))[reg] else rep(0, length(reg))
  exp_tot <- exp_fob + ifelse(is.na(vst_r), 0, vst_r)
  imp_cif <- if (!is.null(g("vcif"))) apply(g("vcif"), 3, sum)[reg] else rep(0, length(reg))

  gdp <- hh + gov + inv + exp_tot - imp_cif

  gross_output <- if (!is.null(g("maks"))) apply(g("maks"), 3, sum)[reg] else
    if (!is.null(g("vosb"))) colSums(g("vosb"))[reg] else rep(NA_real_, length(reg))
  gva <- if (!is.null(g("evfp"))) apply(g("evfp"), 3, sum)[reg] else rep(NA_real_, length(reg))
  fac_income <- if (!is.null(g("evos"))) apply(g("evos"), 3, sum)[reg] else rep(NA_real_, length(reg))

  ## Labour and capital income, if the sub-sets are available
  endw <- set_elements(d, sets, "endw")
  lab_set <- if (!is.null(sets) && !is.null(sets$endl)) as.character(sets$endl) else
    endw[grepl("lab", endw)]
  cap_set <- if (!is.null(sets) && !is.null(sets$endc)) as.character(sets$endc) else
    endw[grepl("cap", endw)]
  fac_sum <- function(which) {
    x <- g("evfb"); if (is.null(x) || !length(which)) return(rep(NA_real_, length(reg)))
    which <- intersect(which, dimnames(x)[[1]])
    if (!length(which)) return(rep(NA_real_, length(reg)))
    apply(x[which, , , drop = FALSE], 3, sum)[reg]
  }

  ## one-dimensional headers indexed by region
  vec1 <- function(code) {
    p <- g(code)
    if (is.null(p)) return(rep(NA_real_, length(reg)))
    v <- as.vector(p)
    names(v) <- dimnames(p)[[1]] %||% reg
    as.numeric(v[reg])
  }
  pop  <- vec1("pop")
  vkb  <- vec1("vkb")
  vdep <- vec1("vdep")
  sav  <- vec1("save")

  out <- data.frame(
    Region = reg,
    `Region name` = pretty_elems(reg, "Region"),
    `Population (m)` = as.numeric(pop),
    `GDP` = as.numeric(gdp),
    `GDP per capita (US$)` = zdiv(as.numeric(gdp), as.numeric(pop)),
    `Share of world GDP (%)` = 100 * gdp / sum(gdp, na.rm = TRUE),
    `Household consumption` = as.numeric(hh),
    `Government consumption` = as.numeric(gov),
    `Investment` = as.numeric(inv),
    `Exports (FOB, incl. margins)` = as.numeric(exp_tot),
    `Imports (CIF)` = as.numeric(imp_cif),
    `Trade balance` = as.numeric(exp_tot - imp_cif),
    `Trade balance (% of GDP)` = zdiv(as.numeric(exp_tot - imp_cif), as.numeric(gdp), 100),
    `Openness ((X+M)/GDP, %)` = zdiv(as.numeric(exp_tot + imp_cif), as.numeric(gdp), 100),
    `Gross output (all activities)` = as.numeric(gross_output),
    `Gross value added (producers' prices)` = as.numeric(gva),
    `Net taxes on products` = as.numeric(gdp - gva),
    `Factor income to households` = as.numeric(fac_income),
    `Labour income` = as.numeric(fac_sum(lab_set)),
    `Capital income` = as.numeric(fac_sum(cap_set)),
    `Capital stock` = as.numeric(vkb),
    `Depreciation` = as.numeric(vdep),
    `Net saving` = as.numeric(sav),
    `Saving rate (% of GDP)` = zdiv(as.numeric(sav), as.numeric(gdp), 100),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  out[order(-out$GDP), , drop = FALSE]
}

## --- 2. GDP reconciliation: expenditure side versus value added + taxes -----

gtap_gdp_reconciliation <- function(d, sets = NULL) {
  reg <- set_elements(d, sets, "reg")
  if (!length(reg) || !has_headers(d, c("evfp", "vdpp", "vdpb"))) return(NULL)
  g <- function(code) gh(d, code)
  cs <- function(code) { x <- g(code); if (is.null(x)) rep(0, length(reg)) else colSums(x)[reg] }

  hh  <- cs("vdpp") + cs("vmpp")
  gov <- cs("vdgp") + cs("vmgp")
  inv <- cs("vdip") + cs("vmip")
  exp_tot <- apply(g("vfob"), 2, sum)[reg] + colSums(g("vst"))[reg]
  imp_cif <- apply(g("vcif"), 3, sum)[reg]
  gdp_exp <- hh + gov + inv + exp_tot - imp_cif

  gva     <- apply(g("evfp"), 3, sum)[reg]
  t_out   <- cs("osep")
  t_int   <- if (!is.null(g("csep"))) apply(g("csep"), 3, sum)[reg] else rep(0, length(reg))
  t_inv   <- if (!is.null(g("isep"))) apply(g("isep"), 2, sum)[reg] else rep(0, length(reg))
  t_hh    <- (cs("vdpp") - cs("vdpb")) + (cs("vmpp") - cs("vmpb"))
  t_gov   <- (cs("vdgp") - cs("vdgb")) + (cs("vmgp") - cs("vmgb"))
  t_imp   <- apply(g("tfrv"), 3, sum)[reg]
  t_exp   <- apply(g("xtrv"), 2, sum)[reg]
  gdp_inc <- gva + t_out + t_int + t_inv + t_hh + t_gov + t_imp + t_exp

  data.frame(
    Region = reg,
    `Region name` = pretty_elems(reg, "Region"),
    `Household consumption` = as.numeric(hh),
    `Government consumption` = as.numeric(gov),
    `Investment` = as.numeric(inv),
    `Exports` = as.numeric(exp_tot),
    `less Imports` = as.numeric(-imp_cif),
    `GDP (expenditure)` = as.numeric(gdp_exp),
    `Gross value added` = as.numeric(gva),
    `Output taxes` = as.numeric(t_out),
    `Intermediate input taxes` = as.numeric(t_int),
    `Investment input taxes` = as.numeric(t_inv),
    `Household consumption taxes` = as.numeric(t_hh),
    `Government consumption taxes` = as.numeric(t_gov),
    `Import duties` = as.numeric(t_imp),
    `Export taxes` = as.numeric(t_exp),
    `GDP (value added plus product taxes)` = as.numeric(gdp_inc),
    `Discrepancy` = as.numeric(gdp_exp - gdp_inc),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

## --- 3. Activity (industry) table for one region ---------------------------

gtap_activity_table <- function(d, r, sets = NULL) {
  if (!has_headers(d, c("maks", "evfp"))) return(NULL)
  maks <- sl_last(d$maks, r)
  makb <- if (!is.null(gh(d, "makb"))) sl_last(d$makb, r) else maks
  evfp <- sl_last(d$evfp, r)
  vdfp <- if (!is.null(gh(d, "vdfp"))) sl_last(d$vdfp, r) else evfp * 0
  vmfp <- if (!is.null(gh(d, "vmfp"))) sl_last(d$vmfp, r) else vdfp * 0

  acts <- colnames(maks)
  out_supply <- colSums(maks)
  out_basic  <- colSums(makb)
  int_dom <- colSums(vdfp)[acts]
  int_imp <- colSums(vmfp)[acts]
  gva     <- colSums(evfp)[acts]

  df <- data.frame(
    Activity = acts,
    `Activity name` = pretty_elems(acts, "Activity"),
    `Gross output (supply prices)` = as.numeric(out_supply),
    `Gross output (basic prices)` = as.numeric(out_basic),
    `Intermediate inputs, domestic` = as.numeric(int_dom),
    `Intermediate inputs, imported` = as.numeric(int_imp),
    `Intermediate inputs, total` = as.numeric(int_dom + int_imp),
    `Gross value added` = as.numeric(gva),
    `GVA share of national total (%)` = 100 * gva / sum(gva),
    `GVA share of output (%)` = zdiv(as.numeric(gva), as.numeric(out_supply), 100),
    `Imported share of intermediates (%)` = zdiv(as.numeric(int_imp),
                                                 as.numeric(int_dom + int_imp), 100),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  ## one column per primary factor
  for (f in rownames(evfp)) {
    df[[paste0("Factor cost: ", pretty_elems(f, "Endowment"))]] <- as.numeric(evfp[f, acts])
  }
  df[order(-df$`Gross value added`), , drop = FALSE]
}

## --- 4. Commodity table for one region -------------------------------------

gtap_commodity_table <- function(d, r, sets = NULL) {
  if (!has_headers(d, c("vosb", "vdfb", "vxsb", "vcif"))) return(NULL)
  comm <- rownames(d$vosb)
  out_basic <- sl_col(d$vosb, r)

  int_dom <- rowSums(sl_last(d$vdfb, r))[comm]
  hh_dom  <- if (!is.null(gh(d, "vdpb"))) sl_col(d$vdpb, r)[comm] else 0 * out_basic
  gov_dom <- if (!is.null(gh(d, "vdgb"))) sl_col(d$vdgb, r)[comm] else 0 * out_basic
  inv_dom <- if (!is.null(gh(d, "vdib"))) sl_col(d$vdib, r)[comm] else 0 * out_basic
  dom_use <- int_dom + hh_dom + gov_dom + inv_dom

  exp_bas <- rowSums(sl_mid(d$vxsb, r))[comm]
  exp_fob <- if (!is.null(gh(d, "vfob"))) rowSums(sl_mid(d$vfob, r))[comm] else exp_bas
  imp_cif <- rowSums(sl_last(d$vcif, r))[comm]
  imp_mkt <- if (!is.null(gh(d, "vmsb"))) rowSums(sl_last(d$vmsb, r))[comm] else imp_cif
  duty    <- if (!is.null(gh(d, "tfrv"))) rowSums(sl_last(d$tfrv, r))[comm] else imp_cif * 0
  xtax    <- if (!is.null(gh(d, "xtrv"))) rowSums(sl_mid(d$xtrv, r))[comm] else exp_bas * 0

  ## margin exports sit outside the bilateral matrices
  marg_exp <- stats::setNames(rep(0, length(comm)), comm)
  if (!is.null(gh(d, "vst"))) {
    v <- sl_col(d$vst, r)
    hit <- intersect(names(v), comm)
    marg_exp[hit] <- v[hit]
  }

  data.frame(
    Commodity = comm,
    `Commodity name` = pretty_elems(comm, "Commodity"),
    `Output (basic prices)` = as.numeric(out_basic),
    `Domestic intermediate use` = as.numeric(int_dom),
    `Household use (domestic)` = as.numeric(hh_dom),
    `Government use (domestic)` = as.numeric(gov_dom),
    `Investment use (domestic)` = as.numeric(inv_dom),
    `Exports (basic prices)` = as.numeric(exp_bas),
    `Exports (FOB)` = as.numeric(exp_fob),
    `Margin service exports` = as.numeric(marg_exp),
    `Export intensity (% of output)` = zdiv(as.numeric(exp_bas + marg_exp),
                                            as.numeric(out_basic), 100),
    `Imports (CIF)` = as.numeric(imp_cif),
    `Imports (at domestic prices)` = as.numeric(imp_mkt),
    `Net trade (FOB less CIF)` = as.numeric(exp_fob - imp_cif),
    `Import penetration (%)` = zdiv(as.numeric(imp_mkt),
                                    as.numeric(dom_use + imp_mkt), 100),
    `Import duty collected` = as.numeric(duty),
    `Applied tariff rate (%)` = zdiv(as.numeric(duty), as.numeric(imp_cif), 100),
    `Export tax collected` = as.numeric(xtax),
    `Export tax rate (%)` = zdiv(as.numeric(xtax), as.numeric(exp_bas), 100),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

## --- 5. Primary factor table for one region --------------------------------

gtap_factor_table <- function(d, r) {
  if (!has_headers(d, c("evfp", "evfb", "evos"))) return(NULL)
  evfp <- rowSums(sl_last(d$evfp, r))
  evfb <- rowSums(sl_last(d$evfb, r))
  evos <- rowSums(sl_last(d$evos, r))
  f <- names(evfp)
  data.frame(
    Endowment = f,
    `Endowment name` = pretty_elems(f, "Endowment"),
    `Cost to firms (agents' prices)` = as.numeric(evfp),
    `Payments at basic prices` = as.numeric(evfb[f]),
    `Income to households (after direct tax)` = as.numeric(evos[f]),
    `Factor-use tax` = as.numeric(evfp - evfb[f]),
    `Direct tax on factor income` = as.numeric(evfb[f] - evos[f]),
    `Share of gross value added (%)` = 100 * evfp / sum(evfp),
    `Effective factor-use tax rate (%)` = zdiv(as.numeric(evfp - evfb[f]),
                                               as.numeric(evfb[f]), 100),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

## --- 6. Bilateral trade ----------------------------------------------------

ALL_COMM <- "__all__"

#' Bilateral matrix (rows = exporter, columns = importer) for one commodity or
#' for all commodities combined.
gtap_trade_matrix <- function(d, code = "vfob", comm = ALL_COMM) {
  x <- gh(d, code)
  if (is.null(x) || length(dim(x)) != 3L) return(NULL)
  if (identical(comm, ALL_COMM)) {
    apply(x, c(2, 3), sum)
  } else {
    y <- x[comm, , , drop = FALSE]
    array(as.vector(y), dim = dim(y)[2:3], dimnames = dimnames(y)[2:3])
  }
}

#' Applied bilateral tariff rate, in per cent of the CIF import value.
gtap_tariff_matrix <- function(d, comm = ALL_COMM) {
  duty <- gtap_trade_matrix(d, "tfrv", comm)
  cif  <- gtap_trade_matrix(d, "vcif", comm)
  if (is.null(duty) || is.null(cif)) return(NULL)
  out <- matrix(NA_real_, nrow(cif), ncol(cif), dimnames = dimnames(cif))
  ok <- cif > 1e-6
  out[ok] <- 100 * duty[ok] / cif[ok]
  out
}

#' Export tax (or subsidy, if negative) rate on bilateral flows.
gtap_exptax_matrix <- function(d, comm = ALL_COMM) {
  tax <- gtap_trade_matrix(d, "xtrv", comm)
  bas <- gtap_trade_matrix(d, "vxsb", comm)
  if (is.null(tax) || is.null(bas)) return(NULL)
  out <- matrix(NA_real_, nrow(bas), ncol(bas), dimnames = dimnames(bas))
  ok <- bas > 1e-6
  out[ok] <- 100 * tax[ok] / bas[ok]
  out
}

#' International freight margin as a percentage of the FOB value.
gtap_margin_matrix <- function(d, comm = ALL_COMM) {
  fob <- gtap_trade_matrix(d, "vfob", comm)
  cif <- gtap_trade_matrix(d, "vcif", comm)
  if (is.null(fob) || is.null(cif)) return(NULL)
  out <- matrix(NA_real_, nrow(fob), ncol(fob), dimnames = dimnames(fob))
  ok <- fob > 1e-6
  out[ok] <- 100 * (cif[ok] - fob[ok]) / fob[ok]
  out
}

#' Trade profile for one region: partners and products, both directions.
gtap_trade_profile <- function(d, r) {
  if (!has_headers(d, c("vfob", "vcif"))) return(NULL)
  ex_p <- colSums(sl_mid(d$vfob, r))    # by destination
  im_p <- colSums(sl_last(d$vcif, r))   # by source
  ex_c <- rowSums(sl_mid(d$vfob, r))    # by commodity
  im_c <- rowSums(sl_last(d$vcif, r))
  duty <- if (!is.null(gh(d, "tfrv"))) colSums(sl_last(d$tfrv, r)) else NULL

  partners <- data.frame(
    Partner = names(ex_p),
    `Partner name` = pretty_elems(names(ex_p), "Region"),
    `Exports to (FOB)` = as.numeric(ex_p),
    `Imports from (CIF)` = as.numeric(im_p[names(ex_p)]),
    `Bilateral balance` = as.numeric(ex_p - im_p[names(ex_p)]),
    `Share of exports (%)` = 100 * ex_p / sum(ex_p),
    `Share of imports (%)` = 100 * im_p[names(ex_p)] / sum(im_p),
    `Average duty on imports (%)` = if (is.null(duty)) NA_real_ else
      zdiv(as.numeric(duty[names(ex_p)]), as.numeric(im_p[names(ex_p)]), 100),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  products <- data.frame(
    Commodity = names(ex_c),
    `Commodity name` = pretty_elems(names(ex_c), "Commodity"),
    `Exports (FOB)` = as.numeric(ex_c),
    `Imports (CIF)` = as.numeric(im_c[names(ex_c)]),
    `Net trade` = as.numeric(ex_c - im_c[names(ex_c)]),
    `Share of exports (%)` = 100 * ex_c / sum(ex_c),
    `Share of imports (%)` = 100 * im_c[names(ex_c)] / sum(im_c),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  list(partners = partners[order(-partners$`Exports to (FOB)`), , drop = FALSE],
       products = products[order(-products$`Exports (FOB)`), , drop = FALSE])
}

## --- 7. Integrity checks ---------------------------------------------------

#' Check the accounting identities that the database is supposed to satisfy.
#'
#' Useful on the base data, and much more useful on a database that RunDynam
#' has updated: if an identity breaks after a simulation, something in the
#' closure or the shock file needs attention.
gtap_checks <- function(d) {
  res <- list()
  add <- function(name, a, b, note = "") {
    if (is.null(a) || is.null(b)) return(invisible(NULL))
    diff <- abs(as.vector(a) - as.vector(b))
    scale <- max(abs(as.vector(b)), 1)
    res[[length(res) + 1L]] <<- data.frame(
      Check = name,
      `Largest absolute gap (US$m)` = max(diff, na.rm = TRUE),
      `Relative to largest value` = max(diff, na.rm = TRUE) / scale,
      Status = if (max(diff, na.rm = TRUE) / scale < 1e-4) "OK" else "Review",
      Note = note, check.names = FALSE, stringsAsFactors = FALSE)
  }

  if (has_headers(d, c("maks", "vdfp", "vmfp", "evfp"))) {
    add("Activity cost equals output at supply prices",
        apply(d$maks, c(2, 3), sum),
        apply(d$vdfp, c(2, 3), sum) + apply(d$vmfp, c(2, 3), sum) +
          apply(d$evfp, c(2, 3), sum),
        "Sum over commodities of MAKS = intermediates plus factor cost.")
  }
  if (has_headers(d, c("vosb", "makb"))) {
    add("Commodity output equals the MAKE matrix",
        d$vosb, apply(d$makb, c(1, 3), sum),
        "VOSB = sum over activities of MAKB.")
  }
  if (has_headers(d, c("makb", "maks", "osep"))) {
    add("Output tax equals MAKB less MAKS",
        apply(d$makb, c(1, 3), sum) - apply(d$maks, c(1, 3), sum), d$osep,
        "Net output tax or subsidy by commodity.")
  }
  if (has_headers(d, c("vosb", "vdfb", "vdpb", "vdgb", "vdib", "vxsb"))) {
    dom <- apply(d$vdfb, c(1, 3), sum) + d$vdpb + d$vdgb + d$vdib
    exp_b <- apply(d$vxsb, c(1, 2), sum)
    tot <- dom + exp_b
    if (!is.null(gh(d, "vst"))) {
      for (m in rownames(d$vst)) if (m %in% rownames(tot)) tot[m, ] <- tot[m, ] + d$vst[m, ]
    }
    add("Commodity market clears", d$vosb, tot,
        "Output = domestic use plus exports plus margin service exports.")
  }
  if (has_headers(d, c("vmsb", "vmfb", "vmpb", "vmgb", "vmib"))) {
    add("Import market clears",
        apply(d$vmsb, c(1, 3), sum),
        apply(d$vmfb, c(1, 3), sum) + d$vmpb + d$vmgb + d$vmib,
        "Imports at domestic prices = imported intermediate and final use.")
  }
  if (has_headers(d, c("vcif", "vfob", "vtwr"))) {
    add("Freight margins reconcile", d$vcif - d$vfob, apply(d$vtwr, 2:4, sum),
        "CIF less FOB = sum of transport margins by mode.")
  }
  if (has_headers(d, c("vst", "vtwr"))) {
    add("Global margin supply equals demand", sum(d$vst), sum(d$vtwr),
        "VST supplied into the margin pool = VTWR consumed on trade flows.")
  }
  if (has_headers(d, c("vfob", "vxsb", "xtrv"))) {
    add("Export taxes reconcile", d$vfob - d$vxsb, d$xtrv, "FOB less basic value = export tax.")
  }
  if (has_headers(d, c("vmsb", "vcif", "tfrv"))) {
    add("Import duties reconcile", d$vmsb - d$vcif, d$tfrv, "Domestic value less CIF = duty paid.")
  }
  if (has_headers(d, c("vmrt", "tfrv"))) {
    add("Duty split by tariff type", apply(d$vmrt, 2:4, sum), d$tfrv,
        "Ad valorem plus specific components = total duty.")
  }
  if (has_headers(d, c("evfp", "evfb", "ftrv", "fbep"))) {
    add("Factor-use taxes reconcile", d$evfp - d$evfb, d$ftrv + d$fbep,
        "Gross tax plus subsidies = the wedge between agents' and basic prices.")
  }
  if (has_headers(d, c("vdfp", "vdfb", "csep")) && length(dim(d$csep)) == 4L) {
    add("Intermediate input taxes reconcile (domestic)",
        d$vdfp - d$vdfb, d$csep[, , , 1], "CSEP, domestic sourcing.")
  }
  rec <- gtap_gdp_reconciliation(d)
  if (!is.null(rec)) {
    add("GDP: expenditure equals value added plus product taxes",
        rec$`GDP (expenditure)`, rec$`GDP (value added plus product taxes)`,
        "The two sides of the regional accounts.")
  }
  if (!length(res)) return(NULL)
  do.call(rbind, res)
}

## --- 8. Parameter summary --------------------------------------------------

gtap_parameter_summary <- function(prm) {
  if (is.null(prm)) return(NULL)
  codes <- names(prm)
  rows <- lapply(codes, function(cd) {
    x <- prm[[cd]]
    if (is.character(x) || is.null(x)) return(NULL)
    v <- as.vector(x)
    v <- v[is.finite(v)]
    if (!length(v)) return(NULL)
    h <- header_info(cd)
    data.frame(Header = toupper(cd), Coefficient = h$coef, Parameter = h$label,
               `Indexed over` = paste(h$dims, collapse = " x "),
               Values = length(v), Minimum = min(v), Median = stats::median(v),
               Mean = mean(v), Maximum = max(v),
               `Varies across cells` = if (diff(range(v)) > 1e-9) "Yes" else "No",
               Note = h$note,
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}
