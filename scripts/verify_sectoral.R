## ---------------------------------------------------------------------------
##  verify_sectoral.R
##
##  Confirms that wb_sectoral_gdp() reproduces the workbook's headline block,
##  sheet "2025-2040 Sectoral GDP", range N198:Q233.
##
##  Run it against the real run folder:
##      Rscript scripts/verify_sectoral.R "path/to/run-folder" Canada 2025 2029
##
##  Reference figures to compare against are read from
##  scripts/reference_values.local.R, which is deliberately NOT tracked by git:
##  scenario results are internal work product and stay off the repository.
##  That file defines a data.frame called `reference` with columns Activity,
##  Output, GVA and `Output (%)`, copied from the results workbook.
## ---------------------------------------------------------------------------

suppressPackageStartupMessages(library(HARr))
for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

args    <- commandArgs(trailingOnly = TRUE)
run_dir <- if (length(args) >= 1) args[1] else "."
region  <- if (length(args) >= 2) args[2] else "Canada"
y0      <- if (length(args) >= 3) as.integer(args[3]) else 2025L
y1      <- if (length(args) >= 4) as.integer(args[4]) else 2029L
years   <- y0:y1

idx <- rd_index(run_dir)
stopifnot(!is.null(idx))

## Load every solution in the window, for every run.
sol <- list()
meta <- idx[idx$Kind == "Solution" & idx$`Year to` %in% years & !is.na(idx$Case), ]
meta <- meta[order(match(meta$Case, RD_ROLES), meta$`Year to`), ]
for (i in seq_len(nrow(meta))) {
  message("Reading ", meta$File[i])
  sol[[meta$Label[i]]] <- read_sl4_file(meta$path[i])
}
sol_meta <- data.frame(Label = meta$Label, Case = meta$Case,
                       Year = meta$`Year to`, stringsAsFactors = FALSE)

## Base-year levels, for eyeballing against column L of the workbook.
## Compare the output column against column L of the results workbook.

## The chain starts from the updated database for the year before the window.
db <- idx[idx$Kind == "Updated database" & idx$`Year to` == (y0 - 1L), ]
db <- db[order(match(db$Case, RD_ROLES)), ]
stopifnot(nrow(db) > 0)
message("Base levels from ", db$File[1])
d0 <- read_har(db$path[1], toLowerCase = TRUE)

## The workbook differences the policy run against the BASE run.
tab <- wb_sectoral_gdp(d0, sol, sol_meta, region, years,
                       policy_case = "Policy", reference_case = "Base",
                       output_basis = "makb", int_basis = "purchasers")
stopifnot(!is.null(tab))

cat("\n", region, " average change ", y0, "-", y1, " (US$ million)\n", sep = "")
print(utils::head(tab[, c("Activity", "Output", "Intermediates", "GVA",
                          "Output (%)", "GVA (%)")], 12), row.names = FALSE)
cat("\nTotal row:\n")
print(tab[tab$Activity == "Total", ], row.names = FALSE)

cat("\nBase-year levels, every candidate definition (compare with column L):\n")
print(utils::head(wb_base_candidates(d0, region), 6), row.names = FALSE)

cat("\nChecks:\n")
print(wb_sectoral_checks(tab, d0, region), row.names = FALSE)

## --- Compare against the workbook -----------------------------------------
## Fill in as many reference rows as you want to check. Activity codes must
## match the set element names in your aggregation.
ref_file <- file.path("scripts", "reference_values.local.R")
if (!file.exists(ref_file)) {
  cat("\nNo ", ref_file, " found, so there is nothing to compare against.\n",
      "Create it with a data.frame called `reference` (Activity, Output, GVA,\n",
      "`Output (%)`) copied from the results workbook. It is git-ignored.\n", sep = "")
  quit(save = "no", status = 0)
}
source(ref_file)
stopifnot(exists("reference"), is.data.frame(reference))

cmp <- merge(reference, tab, by = "Activity", suffixes = c(".xlsx", ".app"))
if (nrow(cmp)) {
  cmp$`Output gap` <- cmp$Output.app - cmp$Output.xlsx
  cmp$`GVA gap`    <- cmp$GVA.app - cmp$GVA.xlsx
  cmp$`Output % gap` <- cmp$`Output (%).app` - cmp$`Output (%).xlsx`
  cat("\nAgreement with the workbook:\n")
  print(cmp[, c("Activity", "Output.xlsx", "Output.app", "Output gap",
                "GVA.xlsx", "GVA.app", "GVA gap")], row.names = FALSE)
  worst <- max(abs(c(cmp$`Output gap`, cmp$`GVA gap`)), na.rm = TRUE)
  cat(sprintf("\nLargest absolute gap: %.10g US$ million\n", worst))
  cat(if (worst < 1e-6) "MATCH: the app reproduces the workbook.\n" else
        "DIFFERENT: check the run, the window, and which run is the reference.\n")
} else {
  cat("\nNo activity codes in common with the reference block.\n",
      "Edit `reference` in this script to use your aggregation's codes.\n", sep = "")
}
