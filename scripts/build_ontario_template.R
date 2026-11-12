## ---------------------------------------------------------------------------
##  build_ontario_template.R -- builds the stand-alone Excel workbook
##
##      Rscript scripts/build_ontario_template.R [output.xlsx]
##
##  Writes ontario/Ontario_Conversion_Template.xlsx (or the file given): a
##  workbook that does the whole Canada -> Ontario conversion with ordinary
##  Excel formulas, so it can be used, checked and handed on without R.
##
##  It contains the public Statistics Canada data (from the cache in
##  ontario/statcan-cache/) and the concordances (from ontario/*.csv), but NO
##  GTAP data: the GTAP_Base and GTAP_Results sheets are left blank. Fill them
##  by pasting, or with scripts/ontario_conversion.R.
##
##  Re-run this script after changing a concordance or refreshing the
##  Statistics Canada cache. Every input block is a named range, which is how
##  the filling script finds it, so the layout can change without breaking it.
## ---------------------------------------------------------------------------

suppressPackageStartupMessages(library(openxlsx))
for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
out_file <- if (length(args)) args[1] else on_path("Ontario_Conversion_Template.xlsx")

acts  <- on_activities()
cgdp  <- on_concordance_gdp()
cjobs <- on_concordance_jobs()
gdp_data  <- on_gdp_data()
jobs_data <- on_jobs_data()

NA_  <- nrow(acts)      # number of GTAP activities (34)
NY   <- 15L             # year columns available in every grid
YC   <- 3L              # first year column (C)
yc   <- function(t) int2col(YC + t - 1L)            # column letter of year t
YEARS_GDP  <- sort(unique(gdp_data$year))
YEARS_JOBS <- sort(unique(jobs_data$year))

## --- Styles -----------------------------------------------------------------
st <- list(
  title = createStyle(fontSize = 14, textDecoration = "bold", fontColour = "#1F3864"),
  sub   = createStyle(fontSize = 11, textDecoration = "bold", fontColour = "#1F3864"),
  head  = createStyle(textDecoration = "bold", fgFill = "#DCE6F1", wrapText = TRUE,
                      valign = "top", border = "Bottom"),
  input = createStyle(fontColour = "#0000FF", fgFill = "#FFF2CC", border = "TopBottomLeftRight",
                      borderColour = "#BFBFBF"),
  note  = createStyle(fontColour = "#595959", textDecoration = "italic", wrapText = TRUE,
                      valign = "top"),
  wrap  = createStyle(wrapText = TRUE, valign = "top"),
  total = createStyle(textDecoration = "bold", border = "Top"),
  num0  = createStyle(numFmt = "#,##0"),
  num1  = createStyle(numFmt = "#,##0.0"),
  pct   = createStyle(numFmt = "0.000"),
  pct1  = createStyle(numFmt = "0.0%"),
  acct  = createStyle(numFmt = "_-* #,##0.00_-;\\-* #,##0.00_-;_-* \"-\"??_-;_-@_-"),
  idx   = createStyle(numFmt = "0.00000", fontColour = "#595959"),
  ok    = createStyle(fontColour = "#006100", fgFill = "#C6EFCE"),
  bad   = createStyle(fontColour = "#9C0006", fgFill = "#FFC7CE"),
  grey  = createStyle(fontColour = "#A6A6A6", fgFill = "#F2F2F2"))

wb <- createWorkbook(creator = "GTAP-data-explorer")
modifyBaseFont(wb, fontSize = 10, fontName = "Calibri")
sheet <- function(name, tab) addWorksheet(wb, name, gridLines = FALSE, tabColour = tab)
TAB <- c(read = "#1F3864", input = "#FFC000", result = "#00B050", calc = "#A6A6A6", data = "#ED7D31")

put   <- function(s, x, col, row, style = NULL, ...) {
  writeData(wb, s, x, startCol = col, startRow = row, colNames = FALSE, ...)
  if (!is.null(style)) addStyle(wb, s, style, rows = row, cols = col, stack = TRUE)
}
## formulas go down a column: one string per row, without the leading "="
fml   <- function(s, f, col, row) writeFormula(wb, s, f, startCol = col, startRow = row)
style <- function(s, sty, rows, cols) addStyle(wb, s, sty, rows = rows, cols = cols,
                                               gridExpand = TRUE, stack = TRUE)
name  <- function(s, nm, rows, cols) createNamedRegion(wb, s, cols = cols, rows = rows, name = nm)
paras <- function(s, lines, row = 3, width = 120) {
  for (i in seq_along(lines)) {
    l <- lines[i]
    put(s, sub("^#+ ", "", l), 1, row + i - 1,
        if (grepl("^## ", l)) st$sub else if (grepl("^# ", l)) st$title else st$wrap)
    ## wrapped text needs an explicit height: about 130 characters per line
    n <- max(1, ceiling(nchar(l) / 130))
    if (n > 1) setRowHeights(wb, s, row + i - 1, 13.5 * n)
  }
  setColWidths(wb, s, 1, width)
}
## an explanatory note under a sheet title, spread across the table's width
note <- function(s, text, row, ncol, lines = 3) {
  put(s, text, 1, row, st$note)
  mergeCells(wb, s, cols = 1:ncol, rows = row)
  setRowHeights(wb, s, row, 13.5 * lines)
}

## ===========================================================================
## README
## ===========================================================================
sheet("README", TAB[["read"]])
paras("README", row = 1, lines = c(
  "# Ontario conversion of GTAP results for Canada (GTAP Data Base 12)",
  "Translates national GTAP-RD results for Canada into GDP and employment impacts for Ontario.",
  "",
  "## How to use it",
  "1.  GTAP_Base: base-year levels for Canada from the updated database at the END of the year before the reporting window (for a 2025-2029 window: dat-bs1b-br1r-2024.har). Paste, or fill with scripts/ontario_conversion.R. Only needed once.",
  "2.  Inputs: scenario name, first year and length of the reporting window, which run is the reference, and the Statistics Canada years to use.",
  "3.  GTAP_Results: paste the year-on-year % changes for Canada, one block per variable and run: qo and qint (for GDP), qes for unskilled and skilled labour (for jobs), and qgdp (FYI only). ",
  "4.  Results: Ontario and Canada impacts. Check the status line at the top and the Checks sheet before using anything.",
  "",
  "## Colours",
  "Blue text on a yellow background = an input you may change. Everything else is a formula or published data. Tab colours: yellow = inputs, green = results, grey = calculations, orange = Statistics Canada data and GTAP parameters.",
  "",
  "## Overview of method",
  "GDP. GTAP gives each Canadian industry's change in gross value added (GVA = output at basic prices less intermediate inputs at purchasers' prices), averaged over the window, as a per cent of its average level in the reference run (Calc_GDP). Every detailed NAICS industry in Statistics Canada table 36-10-0711-01 takes the per cent of the GTAP sector it maps to (GDP_by_NAICS), so Ontario's change = Ontario's GDP in that industry * that per cent. Ontario's total differs from Canada's through its unique industrial composition.",
  "Jobs. For each labour type GTAP gives the policy-versus-reference difference in labour supplied (qes) at the END of the window. Skilled and unskilled are combined using the reference run's volumes of each (Calc_Jobs). Each industry's employees (table 14-10-0202-01, plus agricultural employees from 32-10-0216-01) take that per cent (Jobs_by_NAICS).",
  "Totals. The Ontario and Canada GDP totals are the sum of the industries: GDP at basic prices, the same concept as table 36-10-0711-01. GTAP's own national real GDP (qgdp) is at market prices and is shown as a FYI. They differ because GDP at market prices also counts taxes on products, which belong to no industry: see About_GDP_Totals.",
  "",
  "## Sources",
  "Statistics Canada. Table 36-10-0711-01 Gross domestic product (GDP) at basic prices, by industry, provinces and territories (x 1,000,000). Chained (2017) dollars; current dollars are not published for the latest years. Canada = sum of the 13 provinces and territories.",
  "Statistics Canada. Table 14-10-0202-01 Employment by industry, annual (Survey of Employment, Payrolls and Hours, all employees). Excludes agriculture, fishing, private households, religious organisations and military personnel.",
  "Statistics Canada. Table 32-10-0216-01 Employees in the agriculture sector, by province (total number of employees).",
  "",
  "## Assumptions and Limitations",
  "Every Ontario industry is assumed to move by the same per cent as its Canadian GTAP sector. Ontario's mix of industries is captured; differences within an industry (product mix, export exposure, trading partners) are not.",
  "Jobs apply a future per-cent change to the latest employment levels. Chained-dollar GDP is not additive, so the sum of the detailed industries differs slightly from StatCan's 'All industries' total (see Checks).",
  "Some employment cells are suppressed by Statistics Canada, so a few concordance lines use a coarser industry, a subtraction (weight -1), or a pool of GTAP sectors (e.g. all transport). See the notes in Jobs_by_NAICS.",
  ""))

## ===========================================================================
## Inputs
## ===========================================================================
sheet("Inputs", TAB[["input"]])
put("Inputs", "Inputs and settings", 1, 1, st$title)
inp <- data.frame(
  label = c("Scenario name", "First year of the reporting window",
            "Number of years in the window (1 to 15)", "Last year of the window",
            "Reference run (what the policy is compared with)",
            "Statistics Canada GDP year (table 36-10-0711-01)",
            "Employment year (table 14-10-0202-01)",
            "Agricultural employees year (table 32-10-0216-01)"),
  name = c("ScenarioName", "FirstYear", "NYears", "LastYear", "RefRun", "GDPYear",
           "EmpYear", "AgYear"),
  note = c("Shown on the Results sheet.",
           "The first year with a policy shock. The base-year levels on GTAP_Base come from the end of the year before.",
           "The deck uses five years. GDP impacts are averaged over the window; job impacts are measured at its end.",
           "Calculated.",
           "Rerun is the standard comparison base for RunDynam.",
           "Latest available by default. Only chained (2017) dollars are published for recent years.",
           "Latest available by default.",
           "Latest available by default."),
  stringsAsFactors = FALSE)
writeData(wb, "Inputs", t(c("Setting", "Value", "Notes")), startRow = 3, colNames = FALSE)
style("Inputs", st$head, 3, 1:3)
writeData(wb, "Inputs", inp$label, startCol = 1, startRow = 4)
writeData(wb, "Inputs", inp$note, startCol = 3, startRow = 4)
put("Inputs", "Scenario name", 2, 4)
put("Inputs", 2026, 2, 5); put("Inputs", 5, 2, 6)
fml("Inputs", "FirstYear+NYears-1", 2, 7)
put("Inputs", "Rerun", 2, 8)
put("Inputs", max(YEARS_GDP), 2, 9)
put("Inputs", max(YEARS_JOBS[YEARS_JOBS %in% jobs_data$year[jobs_data$source_table == "14-10-0202"]]), 2, 10)
put("Inputs", max(jobs_data$year[jobs_data$source_table == "32-10-0216" & !is.na(jobs_data$ontario)]), 2, 11)
for (i in seq_len(nrow(inp))) name("Inputs", inp$name[i], 3 + i, 2)
style("Inputs", st$input, c(4:6, 8:11), 2)
style("Inputs", st$note, 4:11, 3)
setColWidths(wb, "Inputs", 1:3, c(48, 16, 90))
## drop-down lists live on a hidden sheet
sheet("Lists", TAB[["calc"]])
writeData(wb, "Lists", data.frame(Ref = c("Rerun", "Base")), startCol = 1)
writeData(wb, "Lists", data.frame(GDPYears = YEARS_GDP), startCol = 2)
writeData(wb, "Lists", data.frame(JobYears = YEARS_JOBS), startCol = 3)
dataValidation(wb, "Inputs", cols = 2, rows = 8, type = "list", value = "Lists!$A$2:$A$3")
dataValidation(wb, "Inputs", cols = 2, rows = 9, type = "list",
               value = sprintf("Lists!$B$2:$B$%d", length(YEARS_GDP) + 1))
dataValidation(wb, "Inputs", cols = 2, rows = 10:11, type = "list",
               value = sprintf("Lists!$C$2:$C$%d", length(YEARS_JOBS) + 1))
dataValidation(wb, "Inputs", cols = 2, rows = 6, type = "whole", operator = "between",
               value = c(1, NY))
sheetVisibility(wb)[which(names(wb) == "Lists")] <- "hidden"

## ===========================================================================
## Results and Checks (written later, once the rows they point at are known)
## ===========================================================================
sheet("Results", TAB[["result"]])
sheet("Checks", TAB[["result"]])

## ===========================================================================
## GTAP_Results: the paste area
## ===========================================================================
RS <- "GTAP_Results"
sheet(RS, TAB[["input"]])
put(RS, "GTAP results for Canada: year-on-year percentage changes", 1, 1, st$title)
note(RS, paste("Paste each block as GEMPACK reports it (1.25 means +1.25%), activities down, years across,",
               "region Canada, TOTAL column. Only the first 'Number of years' columns are used; greyed",
               "columns are outside the window. Blank cells count as zero."), 2, YC + NY - 1, 2)
blocks <- data.frame(
  name  = c("in_qo_ref", "in_qo_pol", "in_qint_ref", "in_qint_pol",
            "in_qes1_ref", "in_qes1_pol", "in_qes2_ref", "in_qes2_pol"),
  title = c("qo: output of each activity -- REFERENCE run",
            "qo: output of each activity -- POLICY run",
            "qint: composite intermediate inputs of each activity -- REFERENCE run",
            "qint: composite intermediate inputs of each activity -- POLICY run",
            "qes(UnSkLab): unskilled labour supplied to each activity -- REFERENCE run",
            "qes(UnSkLab): unskilled labour supplied to each activity -- POLICY run",
            "qes(SkLab): skilled labour supplied to each activity -- REFERENCE run",
            "qes(SkLab): skilled labour supplied to each activity -- POLICY run"),
  stringsAsFactors = FALSE)
blocks$start <- 5L + (seq_len(nrow(blocks)) - 1L) * (NA_ + 4L)
blocks$data  <- blocks$start + 2L            # first data row
year_head <- function(s, row) {
  put(s, "GTAP activity", 1, row); put(s, "Name", 2, row)
  for (t in seq_len(NY)) fml(s, sprintf("FirstYear+%d", t - 1), YC + t - 1, row)
  style(s, st$head, row, 1:(YC + NY - 1))
}
grey_out <- function(s, rows, head_row) {
  conditionalFormatting(wb, s, cols = YC:(YC + NY - 1), rows = rows, type = "expression",
                        rule = sprintf("%s$%d>LastYear", yc(1), head_row), style = st$grey)
}
for (b in seq_len(nrow(blocks))) {
  s0 <- blocks$start[b]; d0 <- blocks$data[b]; rows <- d0:(d0 + NA_ - 1)
  put(RS, sprintf("Block %d. %s", b, blocks$title[b]), 1, s0, st$sub)
  year_head(RS, s0 + 1)
  writeData(wb, RS, acts$gtap_activity, startCol = 1, startRow = d0)
  writeData(wb, RS, acts$name, startCol = 2, startRow = d0)
  style(RS, st$input, rows, YC:(YC + NY - 1)); style(RS, st$pct, rows, YC:(YC + NY - 1))
  grey_out(RS, rows, s0 + 1)
  name(RS, blocks$name[b], rows, YC:(YC + NY - 1))
}
QG <- max(blocks$start) + NA_ + 4L            # qgdp block
put(RS, "Block 9. qgdp: real GDP of Canada (FYI only: used to explain the GDP total)", 1, QG, st$sub)
year_head(RS, QG + 1)
writeData(wb, RS, c("Reference run", "Policy run"), startCol = 1, startRow = QG + 2)
writeData(wb, RS, c("qgdp, Canada", "qgdp, Canada"), startCol = 2, startRow = QG + 2)
style(RS, st$input, QG + 2:3, YC:(YC + NY - 1)); style(RS, st$pct, QG + 2:3, YC:(YC + NY - 1))
grey_out(RS, QG + 2:3, QG + 1)
name(RS, "in_qgdp", QG + 2:3, YC:(YC + NY - 1))
setColWidths(wb, RS, 1:(YC + NY - 1), c(16, 44, rep(9, NY)))
freezePane(wb, RS, firstActiveCol = YC)

## ===========================================================================
## GTAP_Base: base-year levels
## ===========================================================================
BS <- "GTAP_Base"
sheet(BS, TAB[["input"]])
put(BS, "GTAP base-year levels for Canada (US$ million)", 1, 1, st$title)
note(BS, paste("From the updated database at the END of the year before the window opens, region Canada.",
               "Output = sum over commodities of MAKB; intermediates = sum over commodities of VDFP + VMFP;",
               "labour = EVOS for each labour type (the values qes is a percentage change of)."), 2, 8, 3)
put(BS, "Source database file", 1, 4); put(BS, "", 2, 4, st$input); name(BS, "base_source", 4, 2)
put(BS, "Canada GDP at market prices, expenditure side (US$ million)", 1, 5)
put(BS, NA, 2, 5, st$input); name(BS, "base_gdp", 5, 2); style(BS, st$num1, 5, 2)
BH <- 7L; BR <- (BH + 1L):(BH + NA_); BT <- BH + NA_ + 1L
writeData(wb, BS, t(c("GTAP activity", "Name",
                      "Output at basic prices (MAKB)",
                      "Intermediate inputs at purchasers' prices (VDFP + VMFP)",
                      "GVA at basic prices (= output - intermediates)",
                      "Unskilled labour, EVOS(UnSkLab)", "Skilled labour, EVOS(SkLab)",
                      "Share of total GVA (%)")), startRow = BH, colNames = FALSE)
style(BS, st$head, BH, 1:8)
writeData(wb, BS, acts$gtap_activity, startCol = 1, startRow = min(BR))
writeData(wb, BS, acts$name, startCol = 2, startRow = min(BR))
fml(BS, sprintf("C%d-D%d", BR, BR), 5, min(BR))
fml(BS, sprintf("IF($E$%d<>0,100*E%d/$E$%d,0)", BT, BR, BT), 8, min(BR))
style(BS, st$input, BR, c(3, 4, 6, 7))
put(BS, "Total", 1, BT)
for (k in c(3:7)) fml(BS, sprintf("SUM(%s%d:%s%d)", int2col(k), min(BR), int2col(k), max(BR)), k, BT)
fml(BS, sprintf("SUM(H%d:H%d)", min(BR), max(BR)), 8, BT)
style(BS, st$total, BT, 1:8); style(BS, st$num1, BR, 3:7); style(BS, st$num1, BT, 3:7)
style(BS, st$pct, c(BR, BT), 8)
name(BS, "base_codes", BR, 1); name(BS, "base_output", BR, 3); name(BS, "base_int", BR, 4)
name(BS, "base_lab1", BR, 6); name(BS, "base_lab2", BR, 7)
setColWidths(wb, BS, 1:8, c(56.6, 44, 16, 18, 16, 16, 16, 12))   # A fits the GDP label
freezePane(wb, BS, firstActiveRow = BH + 1)

## ===========================================================================
## Calc_GDP: chained levels and average GVA change, Canada (GTAP)
## ===========================================================================
CG <- "Calc_GDP"
sheet(CG, TAB[["calc"]])
put(CG, "GTAP, Canada: average change in gross value added over the window", 1, 1, st$title)
note(CG, paste("Each level is chained from the base year: L(t) = L(base) x index(t), index(t) = index(t-1) x (1 + % change(t)/100).",
               "GVA = output - intermediates. The per cent is the average change over the average reference level: the same",
               "definition of GVA on top and bottom. Indexes are below the table."), 2, 13, 2)
GH <- 4L; GR <- (GH + 1L):(GH + NA_); GT <- GH + NA_ + 1L
writeData(wb, CG, t(c("GTAP activity", "Name", "Base output", "Base intermediates", "Base GVA",
                      "Average output, reference", "Average output, policy",
                      "Average intermediates, reference", "Average intermediates, policy",
                      "Average GVA, reference", "Average GVA, policy",
                      "Change in GVA (US$ million)", "Change in GVA (%)")),
          startRow = GH, colNames = FALSE)
style(CG, st$head, GH, 1:13)
## index grids, below the table
grid_start <- function(g, first) first + (g - 1L) * (NA_ + 3L)
G1 <- GT + 12L
grids_gdp <- data.frame(src = c("in_qo_ref", "in_qo_pol", "in_qint_ref", "in_qint_pol"),
                        title = c("Output index, reference run", "Output index, policy run",
                                  "Intermediates index, reference run", "Intermediates index, policy run"),
                        stringsAsFactors = FALSE)
grids_gdp$start <- grid_start(seq_len(nrow(grids_gdp)), G1)
grids_gdp$data  <- grids_gdp$start + 2L
## one cumulative-index grid: rows follow a source block row for row
index_grid <- function(s, title, start, src_sheet, src_first, nrows, labels = NULL) {
  put(s, title, 1, start, st$sub)
  year_head(s, start + 1)
  rows <- (start + 2):(start + 1 + nrows); srows <- src_first:(src_first + nrows - 1)
  if (is.null(labels)) {
    fml(s, sprintf("%s!A%d", src_sheet, srows), 1, min(rows))
    fml(s, sprintf("%s!B%d", src_sheet, srows), 2, min(rows))
  } else writeData(wb, s, labels, startCol = 1, startRow = min(rows))
  for (t in seq_len(NY)) {
    src <- sprintf("%s!%s%d", src_sheet, yc(t), srows)
    f <- if (t == 1) sprintf("IF(1<=NYears,1+%s/100,\"\")", src)
         else sprintf("IF(%d<=NYears,%s%d*(1+%s/100),\"\")", t, yc(t - 1), rows, src)
    fml(s, f, YC + t - 1, min(rows))
  }
  style(s, st$idx, rows, YC:(YC + NY - 1))
  rows
}
gdp_rows <- list()
for (g in seq_len(nrow(grids_gdp))) {
  src_first <- blocks$data[blocks$name == grids_gdp$src[g]]
  gdp_rows[[g]] <- index_grid(CG, grids_gdp$title[g], grids_gdp$start[g], RS, src_first, NA_)
}
rng <- function(rows_g, i) sprintf("$%s$%d:$%s$%d", yc(1), rows_g[i], yc(NY), rows_g[i])
i <- seq_len(NA_); r <- GR
fml(CG, sprintf("GTAP_Base!A%d", BR), 1, min(r))
fml(CG, sprintf("GTAP_Base!B%d", BR), 2, min(r))
fml(CG, sprintf("GTAP_Base!C%d", BR), 3, min(r))
fml(CG, sprintf("GTAP_Base!D%d", BR), 4, min(r))
fml(CG, sprintf("C%d-D%d", r, r), 5, min(r))
fml(CG, sprintf("C%d*SUM(%s)/NYears", r, rng(gdp_rows[[1]], i)), 6, min(r))
fml(CG, sprintf("C%d*SUM(%s)/NYears", r, rng(gdp_rows[[2]], i)), 7, min(r))
fml(CG, sprintf("D%d*SUM(%s)/NYears", r, rng(gdp_rows[[3]], i)), 8, min(r))
fml(CG, sprintf("D%d*SUM(%s)/NYears", r, rng(gdp_rows[[4]], i)), 9, min(r))
fml(CG, sprintf("F%d-H%d", r, r), 10, min(r))
fml(CG, sprintf("G%d-I%d", r, r), 11, min(r))
fml(CG, sprintf("K%d-J%d", r, r), 12, min(r))
fml(CG, sprintf("IF(J%d<>0,100*L%d/J%d,0)", r, r, r), 13, min(r))
put(CG, "Total", 1, GT)
for (k in 3:12) fml(CG, sprintf("SUM(%s%d:%s%d)", int2col(k), min(r), int2col(k), max(r)), k, GT)
fml(CG, sprintf("IF(J%d<>0,100*L%d/J%d,0)", GT, GT, GT), 13, GT)
style(CG, st$total, GT, 1:13); style(CG, st$num1, c(r, GT), 3:12); style(CG, st$pct, c(r, GT), 13)
## memo: qgdp
M0 <- GT + 2L
put(CG, "FYI: real GDP at market prices (qgdp), Canada", 1, M0, st$sub)
memo_lab <- c("Base-year GDP at market prices (US$ million)", "Average GDP, reference run",
              "Average GDP, policy run", "Change in real GDP at market prices (%)",
              "Sum of industry GVA: change (%)",
              "Gap (percentage points): net taxes on products and items no industry owns")
writeData(wb, CG, memo_lab, startCol = 1, startRow = M0 + 1)
QGI <- grid_start(nrow(grids_gdp) + 1L, G1)
qrows <- index_grid(CG, "Real GDP index (qgdp)", QGI, RS, QG + 2, 2,
                    labels = c("Reference run", "Policy run"))
fml(CG, "base_gdp", 3, M0 + 1)
fml(CG, sprintf("C%d*SUM(%s)/NYears", M0 + 1, rng(qrows, 1)), 3, M0 + 2)
fml(CG, sprintf("C%d*SUM(%s)/NYears", M0 + 1, rng(qrows, 2)), 3, M0 + 3)
fml(CG, sprintf("IF(C%d<>0,100*(C%d-C%d)/C%d,0)", M0 + 2, M0 + 3, M0 + 2, M0 + 2), 3, M0 + 4)
fml(CG, sprintf("M%d", GT), 3, M0 + 5)
fml(CG, sprintf("C%d-C%d", M0 + 4, M0 + 5), 3, M0 + 6)
style(CG, st$num1, M0 + 1:3, 3); style(CG, st$pct, M0 + 4:6, 3)
setColWidths(wb, CG, 1:17, c(16, 40, 13, 13, 13, 13.15, 11, 19, 17, rep(13, 8)))
freezePane(wb, CG, firstActiveRow = GH + 1, firstActiveCol = 3)
MEMO <- list(qgdp = sprintf("Calc_GDP!$C$%d", M0 + 4), gva = sprintf("Calc_GDP!$C$%d", M0 + 5),
             gap = sprintf("Calc_GDP!$C$%d", M0 + 6))

## ===========================================================================
## Calc_Jobs: labour at the end of the window (and averaged over it), Canada (GTAP)
## ===========================================================================
CJ <- "Calc_Jobs"
sheet(CJ, TAB[["calc"]])
put(CJ, "GTAP, Canada: labour supplied at the end of the window, policy against reference", 1, 1, st$title)
note(CJ, paste("Cumulative index over the window for each labour type and run (grids below). Labour at the end of the",
               "window = base EVOS x index. The per cent combines both types using the reference run's volumes,",
               "which is the deck's weighted average of each type's cumulative difference."), 2, 13, 2)
JH <- 4L; JR <- (JH + 1L):(JH + NA_); JT <- JH + NA_ + 1L
writeData(wb, CJ, t(c("GTAP activity", "Name", "Base unskilled (EVOS)", "Base skilled (EVOS)",
                      "Unskilled index at end, reference", "Unskilled index at end, policy",
                      "Skilled index at end, reference", "Skilled index at end, policy",
                      "Unskilled: cumulative difference (%)", "Skilled: cumulative difference (%)",
                      "Labour at end of window, reference", "Labour at end of window, policy",
                      "Employment change (%)",
                      ## alternative measure: labour averaged over the window, as for GDP
                      "Average labour, reference", "Average labour, policy",
                      "Average employment change", "Average employment change (%)")),
          startRow = JH, colNames = FALSE)
style(CJ, st$head, JH, 1:17)
J1 <- JT + 3L
grids_jobs <- data.frame(src = c("in_qes1_ref", "in_qes1_pol", "in_qes2_ref", "in_qes2_pol"),
                         title = c("Unskilled labour index, reference run", "Unskilled labour index, policy run",
                                   "Skilled labour index, reference run", "Skilled labour index, policy run"),
                         stringsAsFactors = FALSE)
grids_jobs$start <- grid_start(seq_len(nrow(grids_jobs)), J1)
job_rows <- list()
for (g in seq_len(nrow(grids_jobs))) {
  src_first <- blocks$data[blocks$name == grids_jobs$src[g]]
  job_rows[[g]] <- index_grid(CJ, grids_jobs$title[g], grids_jobs$start[g], RS, src_first, NA_)
}
endv <- function(rows_g) sprintf("INDEX(%s,1,NYears)", rng(rows_g, i))
r <- JR
fml(CJ, sprintf("GTAP_Base!A%d", BR), 1, min(r))
fml(CJ, sprintf("GTAP_Base!B%d", BR), 2, min(r))
fml(CJ, sprintf("GTAP_Base!F%d", BR), 3, min(r))
fml(CJ, sprintf("GTAP_Base!G%d", BR), 4, min(r))
for (g in 1:4) fml(CJ, endv(job_rows[[g]]), 4 + g, min(r))
fml(CJ, sprintf("IF(E%d>0,100*(F%d/E%d-1),0)", r, r, r), 9, min(r))
fml(CJ, sprintf("IF(G%d>0,100*(H%d/G%d-1),0)", r, r, r), 10, min(r))
fml(CJ, sprintf("C%d*E%d+D%d*G%d", r, r, r, r), 11, min(r))
fml(CJ, sprintf("C%d*F%d+D%d*H%d", r, r, r, r), 12, min(r))
fml(CJ, sprintf("IF(K%d>0,100*(L%d/K%d-1),0)/100", r, r, r), 13, min(r))   # shown as a percentage
## Alternative measure (N-Q): labour averaged over the window rather than at its
## end, i.e. the same averaging as GDP. Average labour = base EVOS x the average
## of the cumulative index over the window, for each labour type.
avg_sum <- function(rows_g) sprintf("SUM($%s%d:$%s%d)", yc(1), rows_g[i], yc(NY), rows_g[i])
fml(CJ, sprintf("(C%d*%s/NYears)+(D%d*%s/NYears)", r, avg_sum(job_rows[[1]]), r, avg_sum(job_rows[[3]])), 14, min(r))
fml(CJ, sprintf("(C%d*%s/NYears)+(D%d*%s/NYears)", r, avg_sum(job_rows[[2]]), r, avg_sum(job_rows[[4]])), 15, min(r))
fml(CJ, sprintf("O%d-N%d", r, r), 16, min(r))
fml(CJ, sprintf("IF(N%d>0,P%d/N%d,0)", r, r, r), 17, min(r))
put(CJ, "Total", 1, JT)
for (k in c(3, 4, 11, 12, 14, 15)) fml(CJ, sprintf("SUM(%s%d:%s%d)", int2col(k), min(r), int2col(k), max(r)), k, JT)
fml(CJ, sprintf("IF(K%d>0,100*(L%d/K%d-1),0)/100", JT, JT, JT), 13, JT)
fml(CJ, sprintf("O%d-N%d", JT, JT), 16, JT)
fml(CJ, sprintf("IF(N%d>0,P%d/N%d,0)", JT, JT, JT), 17, JT)
style(CJ, st$total, JT, 1:17); style(CJ, st$num1, c(r, JT), c(3, 4, 11, 12, 14, 15))
style(CJ, st$idx, r, 5:8); style(CJ, st$pct, c(r, JT), c(9, 10))
style(CJ, st$pct1, c(r, JT), c(13, 17)); style(CJ, st$acct, c(r, JT), 16)
setColWidths(wb, CJ, 1:17, c(16, 40, rep(13, 11), 14.58, 13, 16.58, 17.58))
freezePane(wb, CJ, firstActiveRow = JH + 1, firstActiveCol = 3)
JOBS_ACT <- sprintf("Calc_Jobs!$A$%d:$A$%d", min(JR), max(JR))
JOBS_REF <- sprintf("Calc_Jobs!$K$%d:$K$%d", min(JR), max(JR))
JOBS_POL <- sprintf("Calc_Jobs!$L$%d:$L$%d", min(JR), max(JR))
## per cent for a GTAP code or a pool "a+b+c": labour volumes are added first
pool_pct <- function(cell) {
  hit <- sprintf("ISNUMBER(SEARCH(\",\"&%s&\",\",\",\"&SUBSTITUTE(%s,\"+\",\",\")&\",\"))", JOBS_ACT, cell)
  sprintf("IFERROR(100*(SUMPRODUCT(%s*%s)/SUMPRODUCT(%s*%s)-1),\"\")", hit, JOBS_POL, hit, JOBS_REF)
}

## ===========================================================================
## Data_GDP and Data_Jobs: Statistics Canada extracts
## ===========================================================================
## One row per table + code (industry names can change wording between years,
## so they are not part of the key), one column per year.
wide <- function(d, years) {
  did <- paste(d$source_table, d$naics_code, sep = "|")
  id  <- unique(did)                                   # StatCan's own order
  latest <- d[order(-d$year), , drop = FALSE]          # latest wording of each name
  k <- latest[match(id, paste(latest$source_table, latest$naics_code, sep = "|")),
              c("source_table", "naics_code", "industry")]
  on <- sapply(years, function(y) d$ontario[d$year == y][match(id, did[d$year == y])])
  ca <- sapply(years, function(y) d$canada[d$year == y][match(id, did[d$year == y])])
  list(keys = k, on = matrix(on, length(id)), ca = matrix(ca, length(id)))
}
DG <- "Data_GDP"
sheet(DG, TAB[["data"]])
put(DG, "Statistics Canada, table 36-10-0711-01: GDP at basic prices by industry, C$ million, chained (2017) dollars", 1, 1, st$title)
note(DG, paste("Canada = sum of the 13 provinces and territories (the table has no Canada row). Blank = not published.",
               "To update: paste a newer extract in the same layout, or rerun scripts/build_ontario_template.R",
               "after refreshing the cache with on_gdp_data(refresh = TRUE)."), 2, 12, 2)
wg <- wide(gdp_data, YEARS_GDP)
ord <- match(cgdp$naics_code, wg$keys$naics_code)        # concordance order = StatCan order
ny <- length(YEARS_GDP); DH <- 4L; DR <- (DH + 1L):(DH + nrow(cgdp))
put(DG, "Ontario", 3, 3, st$sub); put(DG, "Canada (provinces and territories)", 3 + ny, 3, st$sub)
writeData(wb, DG, t(c("NAICS code", "Industry")), startRow = DH, colNames = FALSE)
writeData(wb, DG, t(c(YEARS_GDP, YEARS_GDP)), startCol = 3, startRow = DH, colNames = FALSE)  # numbers, not text
style(DG, st$head, DH, 1:(2 + 2 * ny))
writeData(wb, DG, cgdp$naics_code, startCol = 1, startRow = min(DR))
writeData(wb, DG, cgdp$naics_industry, startCol = 2, startRow = min(DR))
writeData(wb, DG, as.data.frame(wg$on[ord, , drop = FALSE]), startCol = 3, startRow = min(DR), colNames = FALSE)
writeData(wb, DG, as.data.frame(wg$ca[ord, , drop = FALSE]), startCol = 3 + ny, startRow = min(DR), colNames = FALSE)
style(DG, st$num1, DR, 3:(2 + 2 * ny))
setColWidths(wb, DG, 1:(2 + 2 * ny), c(11, 60, rep(10, 2 * ny)))
freezePane(wb, DG, firstActiveRow = DH + 1, firstActiveCol = 3)
DG_ON  <- sprintf("Data_GDP!$C$%d:$%s$%d", min(DR), int2col(2 + ny), max(DR))
DG_CA  <- sprintf("Data_GDP!$%s$%d:$%s$%d", int2col(3 + ny), min(DR), int2col(2 + 2 * ny), max(DR))
DG_KEY <- sprintf("Data_GDP!$A$%d:$A$%d", min(DR), max(DR))
DG_YRS <- sprintf("Data_GDP!$C$%d:$%s$%d", DH, int2col(2 + ny), DH)

DJ <- "Data_Jobs"
sheet(DJ, TAB[["data"]])
put(DJ, "Statistics Canada, tables 14-10-0202-01 (employees, SEPH) and 32-10-0216-01 (agricultural employees): number of employees", 1, 1, st$title)
note(DJ, paste("SEPH counts employees on payrolls (not the self-employed) and excludes agriculture, fishing, private",
               "households, religious organisations and the military. Blank = suppressed or not yet published."), 2, 12, 2)
jd <- jobs_data
jd$source_table <- paste0(jd$source_table, "-01")
wj <- wide(jd, YEARS_JOBS)
nj <- length(YEARS_JOBS); JDH <- 4L; JDR <- (JDH + 1L):(JDH + nrow(wj$keys))
put(DJ, "Ontario", 5, 3, st$sub); put(DJ, "Canada", 5 + nj, 3, st$sub)
writeData(wb, DJ, t(c("Key", "Table", "NAICS code", "Industry")), startRow = JDH, colNames = FALSE)
writeData(wb, DJ, t(c(YEARS_JOBS, YEARS_JOBS)), startCol = 5, startRow = JDH, colNames = FALSE)
style(DJ, st$head, JDH, 1:(4 + 2 * nj))
writeData(wb, DJ, paste(wj$keys$source_table, wj$keys$naics_code, sep = "|"), startCol = 1, startRow = min(JDR))
writeData(wb, DJ, wj$keys[, c("source_table", "naics_code", "industry")], startCol = 2,
          startRow = min(JDR), colNames = FALSE)
writeData(wb, DJ, as.data.frame(wj$on), startCol = 5, startRow = min(JDR), colNames = FALSE)
writeData(wb, DJ, as.data.frame(wj$ca), startCol = 5 + nj, startRow = min(JDR), colNames = FALSE)
style(DJ, st$num0, JDR, 5:(4 + 2 * nj))
setColWidths(wb, DJ, 1:(4 + 2 * nj), c(22, 14, 12, 60, rep(10, 2 * nj)))
freezePane(wb, DJ, firstActiveRow = JDH + 1, firstActiveCol = 5)
DJ_ON  <- sprintf("Data_Jobs!$E$%d:$%s$%d", min(JDR), int2col(4 + nj), max(JDR))
DJ_CA  <- sprintf("Data_Jobs!$%s$%d:$%s$%d", int2col(5 + nj), min(JDR), int2col(4 + 2 * nj), max(JDR))
DJ_KEY <- sprintf("Data_Jobs!$A$%d:$A$%d", min(JDR), max(JDR))
DJ_YRS <- sprintf("Data_Jobs!$E$%d:$%s$%d", JDH, int2col(4 + nj), JDH)

## ===========================================================================
## GDP_by_NAICS: the GDP concordance and the calculation for each industry
## ===========================================================================
GN <- "GDP_by_NAICS"
sheet(GN, TAB[["calc"]])
put(GN, "GDP by detailed NAICS industry: concordance and Ontario calculation (C$ million, chained 2017)", 1, 1, st$title)
note(GN, paste("Column E maps each DETAILED industry to a GTAP activity (edit it to change the concordance). Aggregates",
               "are listed for reference and must stay blank, or they would be counted twice. Each mapped industry",
               "takes its GTAP sector's GVA change from Calc_GDP."), 2, 12, 2)
NH <- 4L; NR <- (NH + 1L):(NH + nrow(cgdp))
writeData(wb, GN, t(c("NAICS code", "Industry", "Level", "Type", "GTAP activity", "Note",
                      "Ontario GDP", "Canada GDP", "Change (%)", "Ontario change", "Canada change",
                      "Data check")), startRow = NH, colNames = FALSE)
style(GN, st$head, NH, 1:12)
writeData(wb, GN, cgdp[, c("naics_code", "naics_industry")], startCol = 1, startRow = min(NR), colNames = FALSE)
writeData(wb, GN, as.integer(cgdp$level), startCol = 3, startRow = min(NR))
writeData(wb, GN, cgdp[, c("type", "gtap_activity", "note")], startCol = 4, startRow = min(NR), colNames = FALSE)
r <- NR
look <- function(rng_, r) sprintf("INDEX(%s,MATCH($A%d,%s,0),MATCH(GDPYear,%s,0))", rng_, r, DG_KEY, DG_YRS)
fml(GN, sprintf("IF($E%d=\"\",\"\",IFERROR(N(%s),0))", r, look(DG_ON, r)), 7, min(r))
fml(GN, sprintf("IF($E%d=\"\",\"\",IFERROR(N(%s),0))", r, look(DG_CA, r)), 8, min(r))
fml(GN, sprintf("IF($E%d=\"\",\"\",IFERROR(INDEX(Calc_GDP!$M$%d:$M$%d,MATCH($E%d,Calc_GDP!$A$%d:$A$%d,0)),\"\"))",
                r, min(GR), max(GR), r, min(GR), max(GR)), 9, min(r))
fml(GN, sprintf("IF(ISNUMBER(I%d),G%d*I%d/100,\"\")", r, r, r), 10, min(r))
fml(GN, sprintf("IF(ISNUMBER(I%d),H%d*I%d/100,\"\")", r, r, r), 11, min(r))
fml(GN, sprintf(paste0("IF($E%d=\"\",\"\",IF(NOT(ISNUMBER(I%d)),\"UNKNOWN GTAP CODE\",",
                       "IF(AND(ISNUMBER(%s),ISNUMBER(%s)),\"\",\"MISSING DATA\")))"),
                r, r, look(DG_ON, r), look(DG_CA, r)), 12, min(r))
style(GN, st$input, r, 5); style(GN, st$note, r, 6)
style(GN, st$num1, r, c(7, 8, 10, 11)); style(GN, st$pct, r, 9)
setColWidths(wb, GN, 1:12, c(10, 55, 6, 16, 15, 50, 12, 12, 10, 12, 12, 18))
freezePane(wb, GN, firstActiveRow = NH + 1, firstActiveCol = 3)
GN_ACT <- sprintf("GDP_by_NAICS!$E$%d:$E$%d", min(NR), max(NR))
GN_COL <- function(L) sprintf("GDP_by_NAICS!$%s$%d:$%s$%d", L, min(NR), L, max(NR))

## ===========================================================================
## Jobs_by_NAICS: the employment concordance and the calculation for each line
## ===========================================================================
JN <- "Jobs_by_NAICS"
sheet(JN, TAB[["calc"]])
put(JN, "Employment by industry: concordance and Ontario calculation (number of employees)", 1, 1, st$title)
note(JN, paste("Each line adds (weight 1) or subtracts (weight -1) one Statistics Canada industry. Column E is a GTAP",
               "activity or a pool such as a_TransLand+a_TransWA+a_Warehouse, used where Statistics Canada suppresses",
               "the detail: pooled sectors share one change, from their combined labour. Edit D and E to change it."), 2, 13, 2)
LH <- 4L; LR <- (LH + 1L):(LH + nrow(cjobs))
writeData(wb, JN, t(c("Table", "NAICS code", "Industry", "Weight", "GTAP activity or pool", "Note",
                      "Year used", "Ontario employees", "Canada employees", "Change (%)",
                      "Ontario change", "Canada change", "Data check")), startRow = LH, colNames = FALSE)
style(JN, st$head, LH, 1:13)
writeData(wb, JN, cjobs[, c("source_table", "naics_code", "industry")], startCol = 1,
          startRow = min(LR), colNames = FALSE)
writeData(wb, JN, cjobs$weight, startCol = 4, startRow = min(LR))
writeData(wb, JN, cjobs[, c("gtap_activity", "note")], startCol = 5, startRow = min(LR), colNames = FALSE)
r <- LR
jlook <- function(rng_, r) sprintf("INDEX(%s,MATCH($A%d&\"|\"&$B%d,%s,0),MATCH($G%d,%s,0))",
                                   rng_, r, r, DJ_KEY, r, DJ_YRS)
fml(JN, sprintf("IF($A%d=\"32-10-0216-01\",AgYear,EmpYear)", r), 7, min(r))
fml(JN, sprintf("IF($E%d=\"\",\"\",$D%d*IFERROR(N(%s),0))", r, r, jlook(DJ_ON, r)), 8, min(r))
fml(JN, sprintf("IF($E%d=\"\",\"\",$D%d*IFERROR(N(%s),0))", r, r, jlook(DJ_CA, r)), 9, min(r))
fml(JN, sprintf("IF($E%d=\"\",\"\",%s)", r, pool_pct(sprintf("$E%d", r))), 10, min(r))
fml(JN, sprintf("IF(ISNUMBER(J%d),H%d*J%d/100,\"\")", r, r, r), 11, min(r))
fml(JN, sprintf("IF(ISNUMBER(J%d),I%d*J%d/100,\"\")", r, r, r), 12, min(r))
fml(JN, sprintf(paste0("IF($E%d=\"\",\"\",IF(NOT(ISNUMBER(J%d)),\"UNKNOWN GTAP CODE\",",
                       "IF(AND(ISNUMBER(%s),ISNUMBER(%s)),\"\",\"MISSING DATA\")))"),
                r, r, jlook(DJ_ON, r), jlook(DJ_CA, r)), 13, min(r))
style(JN, st$input, r, 4:5); style(JN, st$note, r, 6)
style(JN, st$num0, r, c(8, 9, 11, 12)); style(JN, st$pct, r, 10)
setColWidths(wb, JN, 1:13, c(14, 12, 50, 7, 34, 50, 8, 12, 12, 10, 12, 12, 18))
freezePane(wb, JN, firstActiveRow = LH + 1, firstActiveCol = 4)
JN_ACT <- sprintf("Jobs_by_NAICS!$E$%d:$E$%d", min(LR), max(LR))
JN_COL <- function(L) sprintf("Jobs_by_NAICS!$%s$%d:$%s$%d", L, min(LR), L, max(LR))

## ===========================================================================
## Results
## ===========================================================================
RE <- "Results"
put(RE, "Results: the GTAP scenario translated to Ontario", 1, 1, st$title)
fml(RE, "\"Scenario: \"&ScenarioName&\"    Window: \"&FirstYear&\"-\"&LastYear&\" (\"&NYears&\" years)    Policy compared with: \"&RefRun", 1, 2)
fml(RE, "IF(COUNTIF(Checks!$C:$C,\"CHECK\")=0,\"Status: all checks OK\",\"Status: \"&COUNTIF(Checks!$C:$C,\"CHECK\")&\" check(s) need attention - see the Checks sheet\")", 1, 3)
addStyle(wb, RE, createStyle(textDecoration = "bold"), 3, 1)
## headline: label in A:B, units in C, Ontario in D, Canada in E
H0 <- 5L
writeData(wb, RE, t(c("Headline", "", "Units", "Ontario", "Canada")), startRow = H0, colNames = FALSE)
style(RE, st$head, H0, 1:5)
writeData(wb, RE, c("GDP at basic prices: average change over the window",
                    "GDP at basic prices: average change (%)",
                    "GDP at basic prices: base level",
                    "Employment: change at the end of the window",
                    "Employment: change (%)",
                    "Employment: base level"), startCol = 1, startRow = H0 + 1)
writeData(wb, RE, c("C$ million, chained 2017", "%", "C$ million, chained 2017", "jobs", "%", "jobs"),
          startCol = 3, startRow = H0 + 1)
for (k in 0:6) mergeCells(wb, RE, cols = 1:2, rows = H0 + k)
ST <- 22L                                  # GDP table header row
SR <- (ST + 1L):(ST + NA_); STT <- ST + NA_ + 1L
grp <- on_group_order(unique(cjobs$gtap_activity), acts)
JT0 <- STT + 4L; JTR <- (JT0 + 1L):(JT0 + length(grp)); JTT <- JT0 + length(grp) + 1L
fml(RE, c(sprintf("E%d", STT), sprintf("IF(D%d<>0,100*E%d/D%d,0)", STT, STT, STT), sprintf("D%d", STT),
          sprintf("E%d", JTT), sprintf("IF(D%d<>0,100*E%d/D%d,0)", JTT, JTT, JTT), sprintf("D%d", JTT)),
    4, H0 + 1)
fml(RE, c(sprintf("G%d", STT), sprintf("IF(F%d<>0,100*G%d/F%d,0)", STT, STT, STT), sprintf("F%d", STT),
          sprintf("G%d", JTT), sprintf("IF(F%d<>0,100*G%d/F%d,0)", JTT, JTT, JTT), sprintf("F%d", JTT)),
    5, H0 + 1)
style(RE, st$num0, H0 + c(1, 3, 4, 6), 4:5); style(RE, st$pct, H0 + c(2, 5), 4:5)
style(RE, createStyle(textDecoration = "bold"), H0 + c(1, 2, 4, 5), 4:5)
## memo
M1 <- H0 + 8L
put(RE, "FYI: Canada in GTAP (model weights)", 1, M1, st$sub)
writeData(wb, RE, c("Real GDP at market prices (qgdp): average change",
                    "Sum of industry gross value added: average change",
                    "Gap: net taxes on products and items no industry owns"), startCol = 1, startRow = M1 + 1)
writeData(wb, RE, c("%", "%", "percentage points"), startCol = 3, startRow = M1 + 1)
for (k in 1:3) mergeCells(wb, RE, cols = 1:2, rows = M1 + k)
fml(RE, c(MEMO$qgdp, MEMO$gva, MEMO$gap), 5, M1 + 1)
style(RE, st$pct, M1 + 1:3, 5)
put(RE, paste("The totals above are GDP at basic prices: the sum of the industries, the same concept as table 36-10-0711-01.",
              "GTAP's national real GDP (qgdp) is at market prices, so it also counts taxes on products (sales taxes,",
              "tariffs) that belong to no industry. That is the gap shown here, not an error: see About_GDP_Totals."),
    1, M1 + 4, st$note)
mergeCells(wb, RE, cols = 1:8, rows = M1 + 4); setRowHeights(wb, RE, M1 + 4, 30)
## GDP by sector
put(RE, "GDP at basic prices by GTAP sector (C$ million, chained 2017; average over the window)", 1, ST - 1, st$sub)
writeData(wb, RE, t(c("GTAP activity", "Sector", "Change (%)", "Ontario base GDP", "Ontario change",
                      "Canada base GDP", "Canada change", "Ontario share of Canada (%)")),
          startRow = ST, colNames = FALSE)
style(RE, st$head, ST, 1:8)
writeData(wb, RE, acts$gtap_activity, startCol = 1, startRow = min(SR))
writeData(wb, RE, acts$name, startCol = 2, startRow = min(SR))
r <- SR
fml(RE, sprintf("INDEX(Calc_GDP!$M$%d:$M$%d,MATCH($A%d,Calc_GDP!$A$%d:$A$%d,0))", min(GR), max(GR), r, min(GR), max(GR)), 3, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", GN_COL("G"), GN_ACT, r), 4, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", GN_COL("J"), GN_ACT, r), 5, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", GN_COL("H"), GN_ACT, r), 6, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", GN_COL("K"), GN_ACT, r), 7, min(r))
fml(RE, sprintf("IF(F%d>0,100*D%d/F%d,\"\")", r, r, r), 8, min(r))
put(RE, "Total", 1, STT); put(RE, "Total, all industries (GDP at basic prices)", 2, STT)
for (k in 4:7) fml(RE, sprintf("SUM(%s%d:%s%d)", int2col(k), min(r), int2col(k), max(r)), k, STT)
fml(RE, sprintf("IF(F%d>0,100*D%d/F%d,\"\")", STT, STT, STT), 8, STT)
style(RE, st$total, STT, 1:8); style(RE, st$num0, c(r, STT), 4:7); style(RE, st$pct, c(r, STT), c(3, 8))
## Jobs by sector
put(RE, "Employment by GTAP sector (employees; change at the end of the window)", 1, JT0 - 1, st$sub)
writeData(wb, RE, t(c("GTAP activity or pool", "Sector", "Change (%)", "Ontario employees", "Ontario change",
                      "Canada employees", "Canada change")), startRow = JT0, colNames = FALSE)
style(RE, st$head, JT0, 1:7)
writeData(wb, RE, grp, startCol = 1, startRow = min(JTR))
writeData(wb, RE, on_activity_name(grp), startCol = 2, startRow = min(JTR))
r <- JTR
fml(RE, pool_pct(sprintf("$A%d", r)), 3, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", JN_COL("H"), JN_ACT, r), 4, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", JN_COL("K"), JN_ACT, r), 5, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", JN_COL("I"), JN_ACT, r), 6, min(r))
fml(RE, sprintf("SUMIFS(%s,%s,$A%d)", JN_COL("L"), JN_ACT, r), 7, min(r))
put(RE, "Total", 1, JTT); put(RE, "Total, all mapped industries", 2, JTT)
for (k in 4:7) fml(RE, sprintf("SUM(%s%d:%s%d)", int2col(k), min(r), int2col(k), max(r)), k, JTT)
style(RE, st$total, JTT, 1:7); style(RE, st$num0, c(r, JTT), 4:7); style(RE, st$pct, r, 3)
put(RE, paste("Dwellings has no employees in Statistics Canada's data. Transport is pooled because Statistics Canada",
              "suppresses rail, air, pipeline and postal employment for Ontario."), 1, JTT + 1, st$note)
setColWidths(wb, RE, 1:8, c(30, 46, 22, 15, 15, 15, 15, 14))

## ===========================================================================
## Checks
## ===========================================================================
CK <- "Checks"
put(CK, "Checks", 1, 1, st$title)
writeData(wb, CK, t(c("Check", "Result", "Status", "What to do")), startRow = 3, colNames = FALSE)
style(CK, st$head, 3, 1:4)
blk_count <- function(nm) sprintf("COUNT(OFFSET(%s,0,0,%d,NYears))", nm, NA_)
okif <- function(cond) sprintf("IF(%s,\"OK\",\"CHECK\")", cond)
checks <- list(
  list("Window length is a whole number from 1 to 15",
       "NYears&\" years: \"&FirstYear&\"-\"&LastYear",
       okif("AND(NYears>=1,NYears<=15,NYears=INT(NYears))"), "Fix on Inputs."),
  list("GTAP base data entered (GTAP_Base)",
       "COUNT(base_output)&\" of 34 output values, \"&COUNT(base_lab1)+COUNT(base_lab2)&\" of 68 labour values\"",
       okif("AND(COUNT(base_output)=34,COUNT(base_int)=34,COUNT(base_lab1)=34,COUNT(base_lab2)=34,SUM(base_output)>0)"),
       "Paste the base-year levels, or fill with scripts/ontario_conversion.R."))
for (b in seq_len(nrow(blocks))) {
  checks[[length(checks) + 1L]] <- list(
    sprintf("GTAP results entered: block %d (%s)", b, sub(" -- ", ", ", blocks$title[b])),
    sprintf("%s&\" of \"&%d*NYears&\" cells in the window\"", blk_count(blocks$name[b]), NA_),
    okif(sprintf("%s=%d*NYears", blk_count(blocks$name[b]), NA_)),
    "Paste the full block for every year in the window (blank cells count as zero).")
}
checks <- c(checks, list(
  list("qgdp entered (FYI only)", "COUNT(OFFSET(in_qgdp,0,0,2,NYears))&\" of \"&2*NYears",
       "IF(COUNT(OFFSET(in_qgdp,0,0,2,NYears))=2*NYears,\"OK\",\"Info\")",
       "Only needed for the GDP comparison on Results."),
  list("Every detailed NAICS industry is mapped (GDP_by_NAICS)",
       sprintf("COUNTIFS(%s,\"detail\",%s,\"\")&\" unmapped\"", GN_COL("D"), GN_ACT),
       okif(sprintf("COUNTIFS(%s,\"detail\",%s,\"\")=0", GN_COL("D"), GN_ACT)),
       "Give every 'detail' row a GTAP activity in column E."),
  list("No aggregate NAICS row is mapped (it would be counted twice)",
       sprintf("SUMPRODUCT((%s<>\"detail\")*(%s<>\"\"))&\" mapped aggregates\"", GN_COL("D"), GN_ACT),
       okif(sprintf("SUMPRODUCT((%s<>\"detail\")*(%s<>\"\"))=0", GN_COL("D"), GN_ACT)),
       "Clear column E on aggregate rows."),
  list("GTAP codes in GDP_by_NAICS are recognised",
       sprintf("COUNTIF(%s,\"UNKNOWN GTAP CODE\")&\" unknown\"", GN_COL("L")),
       okif(sprintf("COUNTIF(%s,\"UNKNOWN GTAP CODE\")=0", GN_COL("L"))), "Use the codes on GTAP_Sectors."),
  list("Statistics Canada GDP published for every mapped industry in the GDP year",
       sprintf("COUNTIF(%s,\"MISSING DATA\")&\" missing\"", GN_COL("L")),
       okif(sprintf("COUNTIF(%s,\"MISSING DATA\")=0", GN_COL("L"))), "Pick another GDP year on Inputs."),
  list("Every GTAP sector has some Ontario GDP",
       sprintf("COUNTIF(Results!$D$%d:$D$%d,\"<=0\")&\" sectors with none\"", min(SR), max(SR)),
       okif(sprintf("COUNTIF(Results!$D$%d:$D$%d,\"<=0\")=0", min(SR), max(SR))),
       "Map at least one industry to each GTAP activity."),
  list("GDP: total by sector equals total by industry",
       sprintf("TEXT(Results!$E$%d-SUM(%s),\"0.000\")", STT, GN_COL("J")),
       okif(sprintf("ABS(Results!$E$%d-SUM(%s))<0.001", STT, GN_COL("J"))), "Should always hold."),
  list("Sum of detailed industries vs StatCan 'All industries', Ontario (chained dollars do not add up exactly)",
       sprintf("TEXT(Results!$D$%d,\"#,##0\")&\" vs \"&TEXT(INDEX(%s,MATCH(\"T001\",%s,0),MATCH(GDPYear,%s,0)),\"#,##0\")",
               STT, DG_ON, DG_KEY, DG_YRS),
       "\"Info\"", "Expected to differ by one or two per cent; the shares use the sum of the industries."),
  list("Employment data published for every line in the years used",
       sprintf("COUNTIF(%s,\"MISSING DATA\")&\" missing\"", JN_COL("M")),
       okif(sprintf("COUNTIF(%s,\"MISSING DATA\")=0", JN_COL("M"))),
       "Pick another year, or use a coarser industry in Jobs_by_NAICS."),
  list("GTAP codes and pools in Jobs_by_NAICS are recognised",
       sprintf("COUNTIF(%s,\"UNKNOWN GTAP CODE\")&\" unknown\"", JN_COL("M")),
       okif(sprintf("COUNTIF(%s,\"UNKNOWN GTAP CODE\")=0", JN_COL("M"))),
       "Use codes from GTAP_Sectors; join pooled codes with +."),
  list("Jobs: the Results table covers every line",
       sprintf("TEXT(Results!$E$%d-SUM(%s),\"0.000\")", JTT, JN_COL("K")),
       okif(sprintf("ABS(Results!$E$%d-SUM(%s))<0.001", JTT, JN_COL("K"))),
       "A new pool in Jobs_by_NAICS needs a row in the Results jobs table."),
  list("GDP total uses", "\"GDP at basic prices = sum of industries\"", "\"Info\"",
       "See About_GDP_Totals for why GTAP's qgdp differs.")))
CR <- 4L
for (k in seq_along(checks)) {
  put(CK, checks[[k]][[1]], 1, CR + k - 1)
  fml(CK, checks[[k]][[2]], 2, CR + k - 1)
  fml(CK, checks[[k]][[3]], 3, CR + k - 1)
  put(CK, checks[[k]][[4]], 4, CR + k - 1, st$note)
}
crow <- CR:(CR + length(checks) - 1)
conditionalFormatting(wb, CK, cols = 3, rows = crow, type = "contains", rule = "OK", style = st$ok)
conditionalFormatting(wb, CK, cols = 3, rows = crow, type = "contains", rule = "CHECK", style = st$bad)
conditionalFormatting(wb, RE, cols = 1, rows = 3, type = "contains", rule = "need attention", style = st$bad)
setColWidths(wb, CK, 1:4, c(70, 40, 10, 70))

## ===========================================================================
## GTAP_Sectors and About_GDP_Totals
## ===========================================================================
sheet("GTAP_Sectors", TAB[["data"]])
put("GTAP_Sectors", "GTAP activities ", 1, 1, st$title)
writeData(wb, "GTAP_Sectors", data.frame(`GTAP activity` = acts$gtap_activity, Name = acts$name,
                                         `GTAP 65-sector codes included` = acts$gtap65_sectors,
                                         check.names = FALSE),
          startRow = 3, headerStyle = st$head)
setColWidths(wb, "GTAP_Sectors", 1:3, c(16, 55, 40))

sheet("About_GDP_Totals", TAB[["read"]])
paras("About_GDP_Totals", row = 1, lines = readLines(on_path("gdp_totals_note.txt"), warn = FALSE))

## headings that wrap need two lines
for (x in list(c(RE, ST), c(RE, JT0), c(CG, GH), c(CJ, JH), c(BS, BH), c(GN, NH), c(JN, LH))) {
  setRowHeights(wb, x[1], as.integer(x[2]), 28)
}

## --- sheet order and save ----------------------------------------------------
worksheetOrder(wb) <- match(c("README", "Inputs", "Results", "Checks", "GTAP_Base", "GTAP_Results",
                              "Calc_GDP", "Calc_Jobs", "GDP_by_NAICS", "Jobs_by_NAICS", "Data_GDP",
                              "Data_Jobs", "GTAP_Sectors", "About_GDP_Totals", "Lists"), names(wb))
activeSheet(wb) <- 1
saveWorkbook(wb, out_file, overwrite = TRUE)
on_xlsx_tidy(out_file)
message("Wrote ", out_file)
