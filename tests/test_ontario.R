## ---------------------------------------------------------------------------
##  test_ontario.R -- checks R/ontario.R against answers worked out by hand
##
##  Run from the repository root:   Rscript tests/test_ontario.R
##
##  Needs no GTAP data and no internet: it builds a tiny two-industry economy
##  in memory. The first two tests are the worked examples in the
##  "Technical Explainer Deck for Producing Subnational GTAP Results for
##  Ontario" (August 2026), slides 3 and 5, so the code is checked against the
##  method exactly as it was presented.
## ---------------------------------------------------------------------------

for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f)

near <- function(a, b, tol = 1e-6) isTRUE(all(abs(a - b) < tol))
ok <- function(what, cond) {
  cat(sprintf("%-70s %s\n", what, if (isTRUE(cond)) "OK" else "FAILED"))
  if (!isTRUE(cond)) quit(status = 1)
}

## A tiny world: two activities (ic, im), two labour types, one region.
acts <- c("a_ic", "a_im")
mk <- function(vals, d1, n1) {
  array(vals, dim = c(length(d1), 2, 1),
        dimnames = stats::setNames(list(d1, acts, "canada"), c(n1, "acts", "reg")))
}
## One-year "solution" in the shape HARr::read_SL4 returns: set dimensions
## followed by a 'subtotal' dimension whose first element is TOTAL.
sol1 <- function(qo, qint, qes) {
  list(
    qo   = array(qo,   c(2, 1, 1), list(ACTS = acts, REG = "canada", subtotal = "TOTAL")),
    qint = array(qint, c(2, 1, 1), list(ACTS = acts, REG = "canada", subtotal = "TOTAL")),
    qes  = array(qes,  c(2, 2, 1, 1), list(ENDW = c("unsklab", "sklab"), ACTS = acts,
                                           REG = "canada", subtotal = "TOTAL")))
}
acts_tbl <- data.frame(gtap_activity = acts, name = c("Industry c", "Industry M"))

## --- 1. Deck slide 3: GDP ---------------------------------------------------
## Canada: ic and iM each have GDP 1000; Ontario: 100 and 500. The model says
## -10% for ic and -5% for iM. Ontario becomes 90 and 475: -5.8% overall,
## against -7.5% for Canada.
gva <- data.frame(gtap_activity = acts, gva_pct = c(-10, -5))
stat <- data.frame(source_table = "x", naics_code = c("C", "M"), industry = "",
                   year = 2025, ontario = c(100, 500), canada = c(1000, 1000))
conc <- data.frame(naics_code = c("C", "M"), naics_industry = "", gtap_activity = acts)
g <- on_gdp_ontario(gva, stat, conc, acts = acts_tbl)
ok("Deck GDP example: Ontario industry changes are -10 and -25",
   near(g$sector$ontario_change, c(-10, -25)))
ok("Deck GDP example: Ontario total -5.8%", near(round(g$total$ontario_pct, 1), -5.8))
ok("Deck GDP example: Canada total -7.5%", near(g$total$canada_pct, -7.5))

## --- 2. Deck slide 5: employment ---------------------------------------------
## Base quantities ic: 1000 unskilled, 1000 skilled; iM: 500 and 1000. After
## five years the base run is +5% everywhere; the policy run is ic -5% / -10%,
## iM +10% / -20%. Expected: ic -11.9%, iM -14.3%; with 2000 and 1500 Ontario
## jobs that is -238 and -215, -453 in all (-12.9%).
##
## NOTE: the slide prints -25% for iM's skilled labour, but every number
## derived from it on the same slide (-23.8%, -14.3%, -215, -453, -12.9%)
## follows from -20%: 0.80 / 1.05 - 1 = -23.8%, whereas 0.75 / 1.05 - 1 =
## -28.6%. The -25% is a typo on the slide, so -20% is used here.
base <- data.frame(gtap_activity = acts, output = 0, intermediates = 0, gva = 0,
                   labour_unsklab = c(1000, 500), labour_sklab = c(1000, 1000))
attr(base, "labour") <- c("unsklab", "sklab")
s_ref <- sol1(0, 0, c(5, 5, 5, 5))              # ENDW varies fastest: ic(U,S), im(U,S)
s_pol <- sol1(0, 0, c(-5, -10, 10, -20))
sol  <- list(r = s_ref, p = s_pol)
meta <- data.frame(Label = c("r", "p"), Case = c("Rerun", "Policy"), Year = 2030L)
lab <- on_labour_change(base, sol, meta, "canada", 2030L, "Policy", "Rerun")
ok("Deck jobs example: unskilled cumulative differences -9.5% and +4.8%",
   near(round(lab$pct_unsklab, 1), c(-9.5, 4.8)))
ok("Deck jobs example: skilled cumulative differences -14.3% and -23.8%",
   near(round(lab$pct_sklab, 1), c(-14.3, -23.8)))
ok("Deck jobs example: industry changes -11.9% and -14.3%",
   near(round(lab$jobs_pct, 1), c(-11.9, -14.3)))
jstat <- data.frame(source_table = "14-10-0202", naics_code = c("C", "M"), industry = "",
                    year = 2025, ontario = c(2000, 1500), canada = c(2000, 1500))
jconc <- data.frame(source_table = "14-10-0202-01", naics_code = c("C", "M"), industry = "",
                    weight = 1, gtap_activity = acts)
j <- on_jobs_ontario(lab, jstat, jconc, year = 2025, ag_year = 2025)
## The slide multiplies the rounded percentages (-14.3% x 1500 = -215); the
## exact figures are -238.1 and -214.3, so allow one job either way.
ok("Deck jobs example: Ontario changes -238 and -215 (to within a job)",
   near(j$group$ontario_change, c(-238, -215), tol = 1))
ok("Deck jobs example: Ontario total -453 jobs (to within a job), -12.9%",
   near(j$total$ontario_change, -453, tol = 1) && near(round(j$total$ontario_pct, 1), -12.9))

## --- 2b. Jobs averaged over the window (workbook: Calc_Jobs, columns N-Q) -----
## One activity, base EVOS 100 unskilled and 300 skilled, two years.
##   reference: unskilled +2%, +2%  -> index 1.02, 1.0404 (average 1.0302)
##              skilled   +1%, +1%  -> index 1.01, 1.0201 (average 1.01505)
##   policy:    unskilled  0%,  0%  -> index 1, 1         (average 1)
##              skilled   +1%, +1%  -> as reference
## Average labour: reference 100 x 1.0302 + 300 x 1.01505 = 407.535
##                 policy    100 x 1      + 300 x 1.01505 = 404.515
## End of window:  reference 100 x 1.0404 + 300 x 1.0201  = 410.07
##                 policy    100 x 1      + 300 x 1.0201  = 406.03
base2 <- data.frame(gtap_activity = acts, output = 0, intermediates = 0, gva = 0,
                    labour_unsklab = c(100, 100), labour_sklab = c(300, 300))
attr(base2, "labour") <- c("unsklab", "sklab")
sol  <- list(r1 = sol1(0, 0, c(2, 1, 2, 1)), r2 = sol1(0, 0, c(2, 1, 2, 1)),
             p1 = sol1(0, 0, c(0, 1, 0, 1)), p2 = sol1(0, 0, c(0, 1, 0, 1)))
meta <- data.frame(Label = names(sol), Case = rep(c("Rerun", "Policy"), each = 2),
                   Year = rep(2026:2027, 2))
lab2 <- on_labour_change(base2, sol, meta, "canada", 2026:2027, "Policy", "Rerun")
ok("Average labour over the window: 407.535 (reference) and 404.515 (policy)",
   near(lab2$labour_ref_avg[1], 407.535) && near(lab2$labour_pol_avg[1], 404.515))
ok("Average employment change: 100 x (404.515 / 407.535 - 1)",
   near(lab2$jobs_avg_pct[1], 100 * (404.515 / 407.535 - 1)))
ok("End-of-window measure unchanged: 100 x (406.03 / 410.07 - 1)",
   near(lab2$jobs_pct[1], 100 * (406.03 / 410.07 - 1)))
ok("With a one-year window the two measures coincide",
   near(lab$jobs_avg_pct, lab$jobs_pct))

## --- 3. Pooling and weights in the employment concordance -------------------
## Pooling adds labour volumes before taking the per cent; a weight of -1
## subtracts a line (here: "both" less "C" leaves M).
jconc2 <- data.frame(source_table = "14-10-0202-01", naics_code = c("B", "C"),
                     industry = "", weight = c(1, -1),
                     gtap_activity = "a_ic+a_im")
jstat2 <- rbind(jstat, data.frame(source_table = "14-10-0202", naics_code = "B",
                                  industry = "", year = 2025, ontario = 3500, canada = 3500))
j2 <- on_jobs_ontario(lab, jstat2, jconc2, year = 2025, ag_year = 2025)
pooled <- 100 * (sum(lab$labour_pol_end) / sum(lab$labour_ref_end) - 1)
ok("Pooled group uses combined labour volumes", near(j2$group$pct, pooled))
ok("Weight -1 subtracts a line (3500 - 2000 = 1500 jobs)", near(j2$total$ontario, 1500))

## --- 4. The GVA chain, worked by hand ---------------------------------------
## Output 100, intermediates 40 in the base year. Two years:
##   reference: qo = +2, +2   qint = +2, +2
##   policy:    qo = +1, +1   qint = +3, +3
## Reference GVA: 102 - 40.8 = 61.2, then 104.04 - 41.616 = 62.424 (avg 61.812)
## Policy GVA:    101 - 41.2 = 59.8, then 102.01 - 42.436 = 59.574 (avg 59.687)
## Average change -2.125, i.e. -3.4378% of the reference average.
d <- list(makb = mk(c(100, 0, 0, 100), c("c_ic", "c_im"), "comm"),
          vdfp = mk(c(40, 0, 0, 40),   c("c_ic", "c_im"), "comm"),
          vmfp = mk(c(0, 0, 0, 0),     c("c_ic", "c_im"), "comm"),
          evos = mk(c(30, 30, 30, 30), c("unsklab", "sklab"), "endw"))
s <- function(qo, qi) sol1(qo, qi, 0)
sol  <- list(r1 = s(2, 2), r2 = s(2, 2), p1 = s(1, 3), p2 = s(1, 3))
meta <- data.frame(Label = names(sol), Case = rep(c("Rerun", "Policy"), each = 2),
                   Year = rep(2026:2027, 2))
gv <- on_gva_change(d, sol, meta, "canada", 2026:2027, "Policy", "Rerun")
ok("GVA chain: average change -2.125", near(gv$gva_change[1], -2.125))
ok("GVA chain: -3.4378% of the average reference level",
   near(gv$gva_pct[1], 100 * -2.125 / 61.812))
bl <- on_base_levels(d, "Canada")
ok("Base levels: GVA = MAKB output less intermediates at purchasers' prices",
   near(bl$gva, c(60, 60)))
ok("Region names match regardless of case", identical(on_region(d, "CANADA"), "canada"))

## --- 5. Reference tables are internally consistent --------------------------
conc <- on_concordance_gdp()
a <- on_activities()
ok("GDP concordance: every detailed industry is mapped",
   all(nzchar(conc$gtap_activity[conc$type == "detail"])))
ok("GDP concordance: nothing but detailed industries is mapped",
   !any(nzchar(conc$gtap_activity[conc$type != "detail"])))
ok("GDP concordance: only known GTAP activities",
   all(on_key(conc$gtap_activity[nzchar(conc$gtap_activity)]) %in% on_key(a$gtap_activity)))
jc <- on_concordance_jobs()
parts <- unlist(strsplit(jc$gtap_activity, "+", fixed = TRUE))
ok("Employment concordance: only known GTAP activities", all(on_key(parts) %in% on_key(a$gtap_activity)))

cat("\nAll tests passed.\n")
