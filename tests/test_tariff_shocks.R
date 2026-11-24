## ---------------------------------------------------------------------------
##  test_tariff_shocks.R -- checks R/tariff_*.R against answers worked by hand
##
##  Run from the repository root:   Rscript tests/test_tariff_shocks.R
##
##  Needs no GTAP data, no tariff database and no internet: every schedule,
##  weight and set below is built in memory.
## ---------------------------------------------------------------------------

for (f in list.files("R", pattern = "^(dictionary|tariff_.*)[.]R$", full.names = TRUE)) source(f)

near <- function(a, b, tol = 1e-9) isTRUE(all(abs(a - b) < tol))
ok <- function(what, cond) {
  cat(sprintf("%-74s %s\n", what, if (isTRUE(cond)) "OK" else "FAILED"))
  if (!isTRUE(cond)) quit(status = 1)
}
cent <- "¢"

## --- 1. Parsing Canadian rate strings ------------------------------------------
p <- ca_parse_rate(c("Free", "6.5 %", "35%", paste0("2.45", cent, "/kg"), "N/A",
                     paste0("5.42 ", cent, "/kg plus 4 %"), "245.5 % but not less than $4.52/kg",
                     paste0("5 % but not less than 4.74 ", cent, "/kg or more than 9.48 ", cent),
                     paste0("0.86 ", cent, "each"), paste0("3.59", cent, "/kg p"), "See Note 1 Free"))
ok("Free, 6.5 % and 35% parse as ad valorem 0, 0.065, 0.35",
   near(p$m_val[1:3], c(0, 0.065, 0.35)) && all(p$m_type[1:3] == "a"))
ok("2.45 cents/kg is a specific duty of $0.0245 per kg",
   p$m_type[4] == "s" && near(p$m_val[4], 0.0245) && p$m_unit[4] == "kg")
ok("N/A means the treatment is not available on the line", p$status[5] == "not_available")
ok("'plus' adds an ad valorem part to a specific one",
   p$p_type[6] == "a" && near(p$p_val[6], 0.04))
ok("'but not less than' gives a specific floor under an ad valorem rate",
   p$m_type[7] == "a" && p$f_type[7] == "s" && near(p$f_val[7], 4.52))
ok("the cap of 'or more than 9.48 c' inherits the floor's unit (kg)",
   near(p$c_val[8], 0.0948) && p$c_unit[8] == "kg")
ok("'0.86 c each' is per unit", p$m_unit[9] == "each")
ok("a cut-off string keeps the part that parses and is marked truncated",
   p$status[10] == "truncated" && near(p$m_val[10], 0.0359))
ok("'See Note 1 Free' is free, flagged", p$status[11] == "see_note" && near(p$m_val[11], 0))

## --- 2. Ad valorem equivalents ------------------------------------------------------
## 100 kg worth $1,000 and worth $100: 245.5% vs $4.52/kg -> the greater
pr <- ca_parse_rate(rep("245.5 % but not less than $4.52/kg", 2))
a <- ca_ave(pr, value = c(1000, 100), qty = c(100, 100), uom = "KGM")
ok("supply-managed floor: 245.5% binds at $10/kg, $4.52/kg binds at $1/kg",
   near(a$ave, c(2.455, 4.52)))
## 5% but not less than 4.74c/kg or more than 9.48c/kg on 100 kg
pr <- ca_parse_rate(rep(paste0("5 % but not less than 4.74 ", cent, "/kg or more than 9.48 ", cent, "/kg"), 3))
a <- ca_ave(pr, value = c(100, 50, 1000), qty = 100, uom = "KGM")
ok("range rate: 5% inside the band, floor 9.48% below it, cap 0.948% above",
   near(a$ave, c(0.05, 0.0948, 0.00948)))
pr <- ca_parse_rate(paste0("5.42 ", cent, "/kg plus 4 %"))
ok("compound: 5.42c/kg on 1,000 kg worth $100 is 54.2% plus 4%",
   near(ca_ave(pr, 100, 1000, "KGM")$ave, 0.582))
pr <- ca_parse_rate("$22.05/tonne")
ok("quantities convert: 2,000 kg at $441 under $22.05/tonne is 10%",
   near(ca_ave(pr, 441, 2000, "KGM")$ave, 0.1))
pr <- ca_parse_rate(paste0("1.9 ", cent))
ok("a rate printed without a unit borrows the tariff item's (NMB -> each)",
   near(ca_ave(pr, 19, 100, "NMB", line_uom = "NMB")$ave, 0.1))
pr <- ca_parse_rate(rep(paste0("2.45", cent, "/kg"), 1))
a <- ca_ave(pr, 100, NA, "N/A")
ok("a specific duty with no usable quantity counts as 0, and says so",
   near(a$ave, 0) && a$flag == "specific_not_valued_zero")

## --- 3. Which treatment applies ---------------------------------------------------------
sched <- data.frame(line = c("87032300", "04059020"), eff_date = as.Date("2025-01-01"),
                    uom = c("NMB", "KGM"), DESC1 = "", MFN = c("6.1 %", "298.5 % but not less than $4.00/kg"),
                    `General Tariff` = c("35%", "35%"), UST = c("Free", ""), CPTPT = c("5 %", "Free"),
                    GPT = c("4 %", ""), LDCT = c("", ""), check.names = FALSE, stringsAsFactors = FALSE)
attr(sched, "treatments") <- c("MFN", "General Tariff", "UST", "CPTPT", "GPT", "LDCT")
elig <- data.frame(iso2 = c("US", "US", "JP", "JP", "BD", "BD", "BD", "RU", "DE"),
                   treatment = c("MFN", "UST", "MFN", "CPTPT", "MFN", "GPT", "LDCT", "General Tariff", "MFN"))
pairs <- data.frame(line = paste0("87032300", "00"), partner = c("US", "JP", "BD", "RU", "DE", "ZZ"),
                    value = 100, qty = 1, uom = "NMB", stringsAsFactors = FALSE)
r <- ca_applied_rates(pairs, sched, elig)
ok("cars: US free (UST), JP 5% (CPTPP), BD 4% (GPT), RU 35% (General Tariff)",
   near(r$rate[1:4], c(0, 0.05, 0.04, 0.35)))
ok("cars: DE pays MFN 6.1%; a country not on the list is MFN too",
   near(r$rate[5:6], c(0.061, 0.061)) && r$treatment[6] == "MFN")
ok("treatment recorded: UST, CPTPT, GPT, General Tariff, MFN",
   identical(r$treatment[1:5], c("UST", "CPTPT", "GPT", "General Tariff", "MFN")))
r <- ca_applied_rates(pairs, sched, elig, pref_utilization = 0.5)
ok("half the eligible trade claiming CPTPP: JP pays 6.1 - (6.1 - 5)/2 = 5.55%",
   near(r$rate[2], 0.0555))
r <- ca_applied_rates(pairs, sched, elig, pref_utilization = c(CPTPT = 0, UST = 1))
ok("utilisation by treatment: CPTPP unclaimed (JP at MFN), UST claimed (US free)",
   near(r$rate[1:2], c(0, 0.061)))
r <- ca_applied_rates(pairs, sched, elig, pref_utilization = c(CPTPT = 0))
ok("... a one-treatment vector leaves the other preferences fully claimed",
   near(r$rate[1:3], c(0, 0.061, 0.04)))
butter <- data.frame(line = "0405902000", partner = c("US", "JP"), value = c(1000, 1000),
                     qty = c(100, 1000), uom = "KGM", stringsAsFactors = FALSE)
r <- ca_applied_rates(butter, sched, elig)
ok("over-access butter: US has no UST rate so pays MFN, 298.5% at $10/kg",
   near(r$rate[1], 2.985) && r$treatment[1] == "MFN")
ok("... JP claims CPTPP Free", near(r$rate[2], 0) && r$treatment[2] == "CPTPT")
renum <- data.frame(line = "8703239999", partner = "DE", value = 1, qty = 1, uom = "NMB")
r <- ca_applied_rates(renum, sched, elig)
ok("a tariff item missing from the schedule borrows one under the same HS6",
   r$sched_line == "87032300" && grepl("proxy_hs6", r$flag))

## --- 4. Rolling up -------------------------------------------------------------------
pairs <- data.frame(line = c("8703230000", "8708990000", "0405902000", "8703230000", "9801000000"),
                    partner = c("US", "US", "US", "CA", "US"), value = c(100, 300, 50, 70, 999),
                    rate_a = c(0.10, 0.30, 1.00, 0.10, 0.5), rate_b = c(0.20, 0.30, 1.00, 0.10, 0.5),
                    stringsAsFactors = FALSE)
roll <- ts_rollup(pairs, importer = "can", importer_iso2 = "CA")
mvh <- roll$rates[roll$rates$comm == "mvh", ]
ok("weights 100 and 300 at 10% and 30% roll up to 25% (mvh from usa)",
   nrow(mvh) == 1 && mvh$src == "usa" && near(mvh$rate_a, 0.25) && mvh$weight == 400)
ok("... and to 27.5% after the first line moves to 20%", near(mvh$rate_b, 0.275))
ok("chapter 98 and Canada's own goods are dropped, and accounted for",
   near(sum(roll$coverage$value[roll$coverage$step != "kept"]), 999 + 70))

## the model's own aggregation, as sets.har gives it
sets <- list(dreg = c("can", "usa", "mex", "chn"), mreg = c("NAmerica", "NAmerica", "LatAm", "China"),
             dcom = c("mvh", "mil", "ofd"), mcom = c("c_Autos", "c_Food", "c_Food"))
maps <- ts_model_maps(sets)
pairs2 <- data.frame(line = c("8703230000", "0405902000", "8703230000", "8703230000"),
                     partner = c("MX", "MX", "CN", "VN"), value = c(10, 30, 50, 5),
                     rate_a = c(0.1, 0.5, 0.2, 0.0), rate_b = c(0.1, 0.5, 0.3, 0.0))
roll2 <- ts_rollup(pairs2, importer = "NAmerica", importer_iso2 = "CA", maps = maps)
ok("sets.har mapping: MEX -> latam, CHN -> china, model commodity names",
   setequal(paste(roll2$rates$comm, roll2$rates$src), c("c_autos latam", "c_food latam", "c_autos china")))
ok("a partner whose GTAP region is not in DREG is reported and dropped (VN)",
   any(grepl("no GTAP region", roll2$coverage$step) & roll2$coverage$value == 5))

## --- 5. Shocks and the .PSH -------------------------------------------------------------
ok("power of the tariff: 5% -> 30% is a tms shock of 100 * (1.30/1.05 - 1) = 23.8095",
   near(ts_tms_shock(0.05, 0.30), 100 * (1.30 / 1.05 - 1)))
ok("Budget Lab convention (pp): 5% -> 30% is 25", near(ts_tms_shock(0.05, 0.30, "pp"), 25))
sh <- ts_path_shocks(roll$rates)
f <- tempfile(fileext = ".psh")
ts_write_psh(sh, f, header = "test")
txt <- readLines(f)
ok("PSH: comment header, then 'ashock tms(\"comm\",\"src\",\"dst\") = x;'",
   txt[1] == "! test" && 'ashock tms("mvh","usa","can") = 2.0000;' %in% txt)
ok("PSH: unchanged cells (mil from usa) are left out",
   !any(grepl('"mil"', txt)))
st <- ts_path_shocks(data.frame(comm = "x", src = "y", dst = "z", weight = 1,
                                rate_2024 = 0, rate_2025 = 0.25, rate_2026 = 0.10))
ok("a path gives year-on-year shocks that compound to the end level",
   near(prod(1 + st$shock / 100), 1.10) && near(st$shock[2], 100 * (1.10 / 1.25 - 1)))

## --- 6. Surtax overlays ---------------------------------------------------------------
ovf <- tempfile(fileext = ".csv")
writeLines(c("# test overlay",
             "measure,line_prefix,partner,surtax_pct,valid_from,valid_to,note",
             "us_counter,8703,US,25,2025-03-04,2025-09-01,cars",
             "us_counter,87,US,10,2025-03-04,2025-09-01,broader list (lower; max applies)",
             "china_ev,870380,CN,100,2024-10-01,,EV surtax",
             "steel,,CN US,25,2025-01-01,2026-01-01,all lines"), ovf)
op <- data.frame(line = c("8703230000", "8703800000", "0405902000"), partner = c("US", "CN", "US"))
o <- ts_overlay(op, ovf, date = "2025-06-01")
ok("overlay on a date: highest row within a measure, measures add up",
   near(o, c(0.25 + 0.25, 1.00 + 0.25, 0.25)))
o <- ts_overlay(op, ovf, year = 2025)
d <- as.numeric(as.Date("2025-09-01") - as.Date("2025-03-04")) / 365
ok("overlay over a year: each row counts by the share of the year in force",
   near(o[1], 0.25 * d + 0.25) && near(o[2], 1 + 0.25))

## --- 7. U.S. adapter ---------------------------------------------------------------------
w <- data.frame(line = c("8703230190", "8703230190", "8708991234"), cty_code = c("1220", "5700", "5700"),
                value = c(100, 200, 50))
ref <- data.frame(line = c("8703230190", "8703230190", "8708990000"), cty_code = c("1220", "5700", "5700"),
                  rate = c(0.025, 0.275, 0.25))
pol <- transform(ref, rate = rate + c(0.25, 0.10, 0.10))
pu <- us_path_rates(w, list(list(label = "2025", schedule = ref), list(label = "2026", schedule = pol)))
ok("U.S.: Census 1220/5700 become CA/CN; exact HTS10 rates attach",
   identical(pu$partner, c("CA", "CN", "CN")) && near(pu$rate_2026[1:2], c(0.275, 0.375)))
ok("U.S.: an HTS10 missing from the panel takes the partner's HTS8/HTS6 mean",
   near(pu$rate_2025[3], 0.25) && near(pu$rate_2026[3], 0.35))
ru <- ts_rollup(pu[, c("line", "partner", "value", "rate_2025", "rate_2026")],
                importer = "usa", importer_iso2 = "US")
ok("U.S.: rolled up to mvh x {can, chn} with the import-weighted mean",
   near(ru$rates$rate_2026[ru$rates$src == "chn"], (200 * 0.375 + 50 * 0.35) / 250))

cat("\nAll tariff shock tests passed.\n")
