## ---------------------------------------------------------------------------
##  make_tariff_shocks.R -- tariff schedule(s) -> RunDynam policy shock files
##
##  Canada (CBSA Customs Tariff + Statistics Canada import weights):
##
##      Rscript scripts/make_tariff_shocks.R --spec tariffs/examples/canada_2025_2026.yaml
##
##  or, for two schedules and no spec file:
##
##      Rscript scripts/make_tariff_shocks.R --country canada \
##          --weights CIMT-CICM_Imp_2024.zip \
##          --from 01-99-2025-0-eng.accdb --from-date 2025-01-01 \
##          --to   01-99-2026-2-eng.accdb --to-date 2026-09-01 --label 2026 \
##          --sets data/sets.har --out shocks/ca_2026
##
##  United States (a Budget Lab tariff-rate-tracker snapshot, or any table of
##  HTS10 x Census country x rate):
##
##      Rscript scripts/make_tariff_shocks.R --country us \
##          --weights <vintage>/weights/import_weights_hs10_country.parquet \
##          --from <vintage>/actual/snapshots/valid_from=2025-01-01/rates.parquet \
##          --to   <vintage>/actual/snapshots/valid_from=2026-11-10/rates.parquet \
##          --label 2026 --sets data/sets.har --out shocks/us_2026
##
##  Writes into --out:
##      <prefix>_<step>.psh      one RunDynam policy shock file per step
##      <prefix>_shocks.csv      every shock with its from/to rates and weight
##      <prefix>_rates_pct.csv   the trade-weighted rate at every step, per cent
##      <prefix>_coverage.csv    import value kept and dropped, and why
##
##  Options (all optional with --spec, which holds the same keys)
##      --country canada|us
##      --weights FILE      import weights (see docs/TARIFF_SHOCKS.md)
##      --from FILE --to FILE   the schedule before and after
##      --from-date, --to-date  dates the country list / snapshot is read for
##      --from-overlay CSV, --to-overlay CSV  surtaxes layered on top
##      --label 2026        name of the policy step (the PSH's year)
##      --sets FILE         sets.har of the model's aggregation (strongly
##                          recommended: element names then match the model)
##      --regions CSV, --commodities CSV   aggregation overrides, no sets.har
##      --gtap-version 11   regional concordance: 10 or 11
##      --importer can      the importing region's name in the model
##      --method power|pp   tms change in the power of the tariff (exact,
##                          default) or in percentage points (Budget Lab)
##      --statement ashock|shock|tshock
##      --pref-utilization 1  share of preference-eligible trade that claims it
##      --prefix NAME       output file stem
##      --out DIR
##
##  Run from the repository root. Keep --out outside the repository or in a
##  git-ignored folder if the shocks describe internal scenarios.
## ---------------------------------------------------------------------------

for (f in list.files("R", pattern = "^(dictionary|har_utils|tariff_.*)[.]R$", full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) return(default)
  if (i == length(args) || startsWith(args[i + 1], "--")) return(TRUE)
  args[i + 1]
}

spec <- list()
if (!is.null(opt("spec"))) {
  if (!requireNamespace("yaml", quietly = TRUE)) stop("--spec needs the yaml package")
  spec <- yaml::read_yaml(opt("spec"))
}
cfg <- function(key, default = NULL) opt(gsub("_", "-", key), spec[[key]] %||% default)

country  <- tolower(cfg("country", "canada"))
out_dir  <- cfg("out", "tariff_shocks")
method   <- cfg("method", "power")
stmt     <- cfg("statement", "ashock")
version  <- as.character(cfg("gtap_version", "11"))
prefix   <- cfg("prefix", paste0(if (country == "us") "us" else "ca", "_tariffs"))
pref_u   <- as.numeric(cfg("pref_utilization", 1))
importer_iso2 <- if (country == "us") "US" else "CA"

steps <- spec$path
if (is.null(steps)) {
  if (is.null(opt("from")) || is.null(opt("to"))) stop("Give --spec, or --from and --to. See the header of this script.")
  ov <- function(x) if (is.null(x)) NULL else strsplit(x, ",", fixed = TRUE)[[1]]
  steps <- list(
    list(label = "base", schedule = opt("from"), date = opt("from-date"), overlays = ov(opt("from-overlay"))),
    list(label = cfg("label", "policy"), schedule = opt("to"), date = opt("to-date"),
         overlays = ov(opt("to-overlay"))))
}
weights_file <- cfg("weights")
if (is.null(weights_file)) stop("--weights is required")

## --- the model's aggregation ---------------------------------------------------
sets_file <- cfg("sets")
sets <- NULL
if (!is.null(sets_file)) {
  if (!requireNamespace("HARr", quietly = TRUE)) stop("--sets needs the HARr package")
  sets <- read_har_file(sets_file)
}
maps <- ts_model_maps(sets, cfg("regions"), cfg("commodities"))
default_importer <- if (country == "us") "usa" else "can"
importer <- cfg("importer", if (!is.null(maps$reg)) unname(maps$reg[default_importer]) else default_importer)
if (is.na(importer)) stop("Cannot find ", default_importer, " in the model's regions; give --importer")
message(sprintf("Importer: %s | regions: %s | commodities: %s", importer,
                if (is.null(maps$reg)) paste("GTAP", version, "as published") else paste(length(unique(maps$reg)), "aggregate"),
                if (is.null(maps$comm)) "GTAP 65" else paste(length(unique(maps$comm)), "aggregate")))

## --- line-level rates ----------------------------------------------------------
if (country == "canada") {
  w <- ca_read_cimt(weights_file)
  pr <- ca_path_rates(w, steps, pref_utilization = pref_u)
  pairs <- pr$pairs
  for (lab in names(pr$detail)) {
    message(sprintf("  Step %s: trade-weighted applied rate %.3f%% (all partners, all lines)",
                    lab, 100 * pr$detail[[lab]]$overall))
  }
} else if (country == "us") {
  pairs <- us_path_rates(us_read_weights(weights_file), steps)
} else {
  stop("Unknown --country ", country, " (canada or us)")
}

## --- roll up, shock, write -------------------------------------------------------
roll <- ts_rollup(pairs[, c("line", "partner", "value", grep("^rate_", names(pairs), value = TRUE))],
                  importer = importer, importer_iso2 = importer_iso2, maps = maps, version = version)
print(roll$coverage, row.names = FALSE)

info <- list(
  Country = country, Weights = basename(weights_file),
  Schedules = vapply(steps, function(s) sprintf("%s = %s%s", s$label,
                     if (is.character(s$schedule)) basename(s$schedule) else "(object)",
                     if (length(s$overlays)) paste0(" + ", paste(basename(s$overlays), collapse = " + ")) else ""),
                     character(1)),
  Aggregation = if (!is.null(sets_file)) basename(sets_file) else sprintf("GTAP %s regions, 65 commodities", version),
  `Kept trade` = sprintf("%.2f%% of weight-year import value", roll$coverage$share_pct[roll$coverage$step == "kept"]))
files <- ts_write_outputs(roll, out_dir, prefix, method = method, statement = stmt, info = info,
                          title = sprintf("%s tariff shocks", if (country == "us") "U.S." else "Canada"))
message("Done:\n  ", paste(files, collapse = "\n  "))
