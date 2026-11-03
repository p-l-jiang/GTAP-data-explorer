## ---------------------------------------------------------------------------
##  ontario_conversion.R -- GTAP results for Canada -> Ontario, in one command
##
##  From a RunDynam results folder:
##
##      Rscript scripts/ontario_conversion.R --run "C:/gtap-rd_db12/results" \
##              --years 2026-2030 --out results/ontario
##
##  writes into the --out folder
##      ontario_results.xlsx     the R results: summary, sector and industry
##                               tables, the GTAP figures behind them, checks
##      Ontario_Conversion.xlsx  the stand-alone Excel workbook, filled with
##                               this run, so the numbers can be followed (and
##                               recalculated) in Excel without R
##
##  Just the base-year data, no scenario (to prepare the workbook for a new
##  database before any results exist):
##
##      Rscript scripts/ontario_conversion.R --base dat-bs1b-br1r-2025.har --out .
##
##  Options
##      --run DIR          RunDynam results folder (.sl4 and dat-*.har files)
##      --years 2026-2030  reporting window (default 2026-2030)
##      --reference Rerun  run the policy is compared with: Rerun or Base
##      --policy Policy    the policy run
##      --base FILE        base-year database; default: the reference run's
##                         dat-*-<first year - 1>.har in the run folder
##      --region Canada    GTAP region the results are for
##      --scenario NAME    label shown on the workbook's Results sheet
##      --out DIR          where to write (default: current folder)
##      --refresh          download Statistics Canada data again (otherwise the
##                         cache in ontario/statcan-cache/ is used)
##
##  Run from the repository root. GTAP data and results are licensed or
##  internal: keep --out outside the repository, or in a git-ignored folder.
## ---------------------------------------------------------------------------

suppressPackageStartupMessages({ library(HARr); library(openxlsx) })
for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) return(default)
  if (i == length(args) || startsWith(args[i + 1], "--")) return(TRUE)
  args[i + 1]
}
run_dir  <- opt("run")
base_har <- opt("base")
out_dir  <- opt("out", ".")
yrs      <- as.integer(strsplit(opt("years", "2026-2030"), "[-:]")[[1]])
years    <- if (length(yrs) == 2) yrs[1]:yrs[2] else yrs
template <- on_path("Ontario_Conversion_Template.xlsx")
if (is.null(run_dir) && is.null(base_har)) {
  stop("Give --run (a RunDynam results folder) and/or --base (a dat-*.har file). See the header of this script.")
}
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
wb_out  <- file.path(out_dir, "Ontario_Conversion.xlsx")

if (is.null(run_dir)) {
  ## Base-year data only: fill the workbook's GTAP_Base sheet and stop.
  d0 <- read_har_file(base_har)
  base <- on_base_levels(d0, opt("region", "Canada"))
  on_fill_workbook(template, wb_out, base, base_file = basename(base_har))
  message("Wrote ", wb_out, " (base-year data only; paste or add GTAP results).")
  quit(save = "no", status = 0)
}

res <- on_convert(run_dir, years,
                  policy = opt("policy", "Policy"), reference = opt("reference", "Rerun"),
                  region = opt("region", "Canada"), base_har = base_har,
                  refresh = isTRUE(opt("refresh", FALSE)))

tb <- on_tables(res)
cat("\n"); print(res$settings, row.names = FALSE, right = FALSE)
cat("\nHeadline results\n"); print(tb$summary, row.names = FALSE, digits = 6)
if (!is.null(tb$memo)) { cat("\nGDP memo (Canada, GTAP)\n"); print(tb$memo, row.names = FALSE, digits = 4) }
cat("\nChecks\n"); print(tb$checks[, c("Check", "Result", "Status")], row.names = FALSE, right = FALSE)

xl_out <- file.path(out_dir, "ontario_results.xlsx")
on_write_results(res, xl_out)
on_fill_workbook(template, wb_out, res$base, res,
                 base_file = res$settings$Value[res$settings$Setting == "Base-year database"],
                 scenario = opt("scenario", basename(normalizePath(run_dir))))
message("\nWrote ", xl_out, "\nWrote ", wb_out)
if (any(res$checks$Status == "Review")) message("Some checks say Review: read them before quoting results.")
