# Ontario conversion of GTAP results for Canada

GTAP-RD reports results for Canada as a whole. This translates them into **GDP and
employment impacts for Ontario**, following the Office of Economic Policy's
*Technical Explainer Deck for Producing Subnational GTAP Results for Ontario*
(August 2026).

**The idea in one sentence.** Every Ontario industry is assumed to change by the same
per cent as its Canadian GTAP sector. Ontario's dollar (or job) change is therefore
Ontario's own GDP (or employment) in that industry, from Statistics Canada, times that
per cent. Ontario's total differs from Canada's only because Ontario has a different
mix of industries.

There are three ways to run it. All three use the same method, data and concordances,
and give the same numbers (checked to 1e-9).

| Product | Use it when | Where |
|---|---|---|
| **Excel workbook** | You want to see and check every step, hand the work to someone without R, or paste results from ViewSOL. Stands alone: no R needed. | `ontario/Ontario_Conversion_Template.xlsx` (blank template, in the repository), or a filled copy (see below) |
| **R script** | You have a RunDynam results folder and want the answer in one command, plus a filled copy of the workbook. | `scripts/ontario_conversion.R` |
| **Shiny tab** | You are already exploring the run in the app. | *Scenario analysis → Ontario conversion* |

```
R/ontario.R                          all the R logic (one file)
scripts/ontario_conversion.R         one-command run from a RunDynam folder
scripts/build_ontario_template.R     rebuilds the Excel template
tests/test_ontario.R                 tests, incl. the deck's worked examples
ontario/
  gtap_activities.csv                the 34 GTAP activities of the DB12 aggregation
  concordance_gdp.csv                NAICS (36-10-0711-01) -> GTAP activity
  concordance_employment.csv         NAICS (14-10-0202-01, 32-10-0216-01) -> GTAP activity
  gdp_totals_note.txt                text of the workbook's About_GDP_Totals sheet
  statcan-cache/                     cached Statistics Canada extracts (+ when fetched)
  Ontario_Conversion_Template.xlsx   the workbook, without GTAP data
docs/ONTARIO_CONVERSION.md           this file
docs/GDP_TOTALS.md                   why national GDP is not the sum of the industries
```

---

## 1. Quick start

### Excel

1. Open the filled copy for GTAP Data Base 12. It is `Ontario_Conversion.xlsx`, made
   from the base-year database (e.g. `dat-bs1b-br1r-2024.har`) by `scripts/ontario_conversion.R --base ...`. It is
   not in the repository because it contains licensed GTAP data. Alternatively, open
   the template and paste the base-year levels into `GTAP_Base`.
2. **Inputs**: scenario name, first year of the window (e.g. 2025), number of years (5), the
   reference run (Rerun), and the Statistics Canada years (latest by default).
3. **GTAP_Results**: paste the year-on-year % changes for Canada, activities down and
   years across, for both runs:
   * `qo` and `qint` (GDP);
   * `qes` for unskilled and skilled labour (jobs);
   * `qgdp` (FYI only).

   These are the numbers ViewSOL shows when you open each year's solution file
   (e.g. `bs1b-br1r-pl1p-2025.sl4`), choose the variable and the region Canada, and
   take the TOTAL column. RunDynam's year-on-year (ssy) export holds the same numbers.
4. **Results**: read the headline and the sector tables. The status line at the top
   says whether every check on the **Checks** sheet passed.

Blue text on yellow = an input. Everything else is a formula or published data.

### R, from a RunDynam results folder

```bash
Rscript scripts/ontario_conversion.R --run "C:/gtap-rd_db12/results/2533" --years 2025-2029 --out results/2533
```

This prints the headline results and checks, and writes into `--out`:

* `ontario_results.xlsx`: summary, GDP and jobs by sector and by NAICS industry, the
  GTAP figures for Canada, the GDP FYI comparison, checks and settings;
* `Ontario_Conversion.xlsx`: the Excel workbook, filled with this run, so every figure
  can be followed in Excel.

By default the policy run is compared with the **rerun**. The base-year database is
the reference run's `dat-*-2024.har` for a 2025-2029 window. Other options are
`--reference Base`, `--base FILE`, `--scenario NAME` and `--refresh`; the header of the
script lists them all. Keep `--out` outside the repository: the results are internal
work product.

To prepare the workbook for a new database before any scenario exists:

```bash
Rscript scripts/ontario_conversion.R --base dat-bs1b-br1r-2024.har --out .
```

From an R session:

```r
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f)
res <- on_convert("C:/gtap-rd_db12/results/2533", 2025:2029)   # reference = "Rerun"
tb  <- on_tables(res)          # summary, gdp_sector, gdp_naics, jobs_group, ..., memo (the GDP FYI), checks
tb$summary
on_write_results(res, "ontario_results.xlsx")
```

### Shiny

1. On the **RunDynam run** tab, index the results folder and load the solutions for
   both runs.
2. Go to **Scenario analysis → Ontario conversion**.
3. Choose the runs, years and base-year database (the defaults follow the rules
   above), then press **Run the conversion**.
4. Download the results or the filled workbook.

### Installing

```r
install.packages(c("HARr", "openxlsx", "cansim"))   # plus shiny, DT, ggplot2, plotly for the app
```

`cansim` is needed only to refresh the Statistics Canada data. The cached copy in
`ontario/statcan-cache/` works without it, and without internet.

---

## 2. The method

The method follows the deck. The notes below record the choices the deck leaves open.

### GDP (deck slides 2-3)

For each GTAP activity *a* in Canada, over the reporting window *t = 1..T* (e.g. 2025-2029):

```
Output(a,t)        = MAKB(a)      x  prod_{s<=t} (1 + qo(a,s)/100)       chained from the base year
Intermediates(a,t) = VDFP+VMFP(a) x  prod_{s<=t} (1 + qint(a,s)/100)
GVA(a,t)           = Output - Intermediates                               (basic prices)

dGVA(a)  = mean_t [ GVA_policy(a,t) - GVA_reference(a,t) ]               deck step 1
%dGDP(a) = dGVA(a) / mean_t GVA_reference(a,t)                           deck step 2
```

Then for each detailed NAICS industry *i* mapped to GTAP activity *a(i)*:

```
dGDP_ON(i) = GDP_ON(i) x %dGDP(a(i))            deck steps 3-4: same per cent as Canada
dGDP_CA(i) = GDP_CA(i) x %dGDP(a(i))
```

These are summed to GTAP sectors and to the total (deck step 5). The Ontario total per
cent is (sum of changes) / (sum of base GDP).

* **Base-year levels** come from the updated database at the **end of the year before
  the window**: for 2025-2029, `dat-bs1b-br1r-2024.har`. Policy and reference are
  identical up to then.
* **"Base GDP"** in deck step 2 is read as the reference run's GVA averaged over the
  same years, which matches the existing Sectoral GDP tab. It is a like-for-like ratio.
  Dividing by the base-year level instead would overstate the per cent by the reference
  run's growth (around 5% relative over five years).
* **GVA is at basic prices**: output at basic prices (`MAKB`) less intermediate inputs
  at purchasers' prices (`VDFP + VMFP`, the values `qint` is a change in). The same
  definition is used for the change and for the level it is divided by.
* **Statistics Canada GDP** is table 36-10-0711-01, chained (2017) dollars. Current
  dollars are not published for 2023-2025. The table has no Canada row, so Canada is
  the sum of the 13 provinces and territories. Only the 174 **detailed** industries are
  used. They partition the economy exactly: checked in current dollars, where the
  series add up.
* **Totals are GDP at basic prices** (the sum of industries). GTAP's `qgdp` is shown
  as an FYI. Why they differ, and why this is the right total, is in
  [GDP_TOTALS.md](GDP_TOTALS.md).

### Jobs (deck slides 4-5)

For each GTAP activity *a* and labour type *l* (unskilled, skilled), with `qes` the
labour supplied to *a*:

```
I_run(l,a)  = prod_{t=1..T} (1 + qes_run(l,a,t)/100)       cumulative index, END of window
L_run(a)    = sum_l EVOS(l,a) x I_run(l,a)                  labour at the end of the window
%dEMP(a)    = L_policy(a) / L_reference(a) - 1              deck steps 1-2
dEMP_ON(i)  = EMP_ON(i) x %dEMP(a(i))                       deck steps 3-4
```

This is the deck's weighted average of each type's cumulative difference
(`I_policy/I_reference - 1`). The weights are the reference run's volume of each
labour type: the deck's "base scenario's quantity supplied". `EVOS` is used because
`qes` is defined as a percentage change in `EVOS` (`orig_level=EVOS` in the model code).

**Alternative: jobs averaged over the window.** `Calc_Jobs` columns N-Q also show
labour averaged over the window, the same averaging the GDP calculation uses, instead
of labour at the window's end:

```
Lbar_run(a) = sum_l EVOS(l,a) x mean_{t=1..T} I_run(l,a,t)  average labour      (N: reference, O: policy)
dLbar(a)    = Lbar_policy(a) - Lbar_reference(a)            average change      (P)
%dLbar(a)   = dLbar(a) / Lbar_reference(a)                  average change (%)  (Q)
```

where `I_run(l,a,t)` is the cumulative index up to year *t*. With a one-year window
the two measures coincide. With a longer window the average is smaller in size when the
effect builds up over time, because the early years count as much as the last.

* This measure is shown for comparison only: the Ontario job figures on `Results` use
  the end-of-window change.
* `P` is in GTAP's labour units (base-year wage bill, US$ million), not jobs.
* `M` (end of window) and `Q` are displayed as percentages.
* In R the same numbers are `labour_ref_avg`, `labour_pol_avg` and `jobs_avg_pct` in
  `res$labour`, and the column "Labour change, average over window (%)" in
  `on_tables(res)$canada_gtap`. That table has a total row matching row 39 of
  `Calc_Jobs`.

* **Employees** are table 14-10-0202-01 (SEPH, all employees, 2025). Agriculture comes
  from table 32-10-0216-01 (total employees, 2024, the latest published), because SEPH
  excludes crop and animal production.
* **Pooling.** Statistics Canada suppresses some Ontario cells (rail, air, pipelines,
  postal; gas distribution and water). Two devices keep the concordance simple:
  * a **weight** of -1 subtracts a line, e.g. *other utilities = utilities - electric
    power*;
  * a **pool** such as `a_TransLand+a_TransWA+a_Warehouse` makes several GTAP sectors
    share one per-cent change, computed from their combined labour.
* The **Dwellings** sector has no employees in the Statistics Canada data, so it has no
  job impact.
* As the deck notes, the method applies a future per-cent change to today's
  employment levels.

### Checked against the deck

`tests/test_ontario.R` reproduces both of the deck's worked examples: Ontario GDP -5.8%
against Canada -7.5% on slide 3, and -11.9% / -14.3% / -453 jobs on slide 5.

**Slide 5 contains a typo.** It shows the policy change for industry iM's skilled
labour as **-25%**. Every number derived from it on the same slide (-23.8%, -14.3%,
-215, -453, -12.9%) follows from **-20%**: 0.80 / 1.05 - 1 = -23.8%, whereas
0.75 / 1.05 - 1 = -28.6%. The test uses -20%. The slide also multiplies rounded
percentages (-14.3% × 1,500 = -215, where the exact answer is -214.3).

---

## 3. Data and the cache

| Table | What is used | Cache file |
|---|---|---|
| 36-10-0711-01 GDP at basic prices, by industry, provinces and territories | Chained (2017) dollars, 2017 onwards, Ontario and the sum of all 13 provinces and territories | `ontario/statcan-cache/36100711.csv` |
| 14-10-0202-01 Employment by industry, annual (SEPH) | All employees, Ontario and Canada, 2017 onwards | `14100202.csv` |
| 32-10-0216-01 Employees in the agriculture sector, by province | Total number of employees, Ontario and Canada | `32100216.csv` |

* All data are fetched with `cansim::get_cansim()`, reduced to the rows used, and
  saved as small CSVs. Each CSV has a `.txt` file next to it recording when it was
  fetched.
* **By default the cache is used**, so results are reproducible and work offline.
* To update, call `on_gdp_data(refresh = TRUE)` and `on_jobs_data(refresh = TRUE)`, or
  pass `--refresh` to the script.
* If Statistics Canada cannot be reached, the cache is used with a warning. If there
  is no cache either, you get a clear error.
* Statistics Canada data are under the Statistics Canada Open Licence, so the cache is
  committed. GTAP data never are.
* After refreshing, run `Rscript scripts/build_ontario_template.R` so the Excel
  template carries the new data too.

---

## 4. Concordances

Both concordances are plain CSV files in `ontario/`. The R code reads them; the
template builder copies them into the workbook (column E of `GDP_by_NAICS` and
`Jobs_by_NAICS`), where they can also be edited.

**GDP (`concordance_gdp.csv`).**

* There is one row per member of table 36-10-0711-01, in Statistics Canada's order.
* `type` is `detail`, `aggregate` or `special aggregate`.
* Only `detail` rows may have a `gtap_activity`. Mapping an aggregate would count it
  twice, and a check fails if that happens.

**Employment (`concordance_employment.csv`).**

* There is one row per line added or subtracted (`weight` 1 or -1).
* `gtap_activity` is an activity or a pool (`a+b+c`).
* Lines use the coarsest SEPH industry that maps to a single GTAP sector, to avoid
  suppressed cells.

**Judgement calls** (each is flagged in the `note` column):

| Industry | Mapped to | Why it is a judgement |
|---|---|---|
| 519 Web search portals, libraries, archives | `a_Accom_Rec` | Mixes web portals (GTAP `cmn`, ICT) with libraries (GTAP `ros`). |
| 5615 Travel arrangement | `a_Accom_Rec` | GTAP puts travel agencies in `obs` (Business services). |
| 811A / 811 Repair and maintenance | `a_Ret_Whl` | GTAP splits repair across trade, `ros` and manufacturing. |
| 213 Support activities for mining and oil and gas (jobs) | `a_OtherExt` | SEPH does not split the two. Fine for Ontario; for Canada a large share is really oil and gas. |
| 488 Support activities for transportation | `a_Warehouse` | GTAP `whs` covers warehousing and support activities. |
| 491-492 Postal, couriers | `a_ICT` | GTAP `cmn` includes postal and courier services. |

**To change a mapping:**

* For R, edit the CSV, run `Rscript tests/test_ontario.R`, then rebuild the template.
* For a one-off in Excel, edit column E on `GDP_by_NAICS` or `Jobs_by_NAICS`. The
  Checks sheet reports unknown codes, mapped aggregates and missing data. A new pool
  also needs a row in the Results jobs table: the check "Jobs: the Results table
  covers every line" tells you.

**A new GTAP aggregation** needs the following:

1. Update `gtap_activities.csv`.
2. Remap both concordances.
3. Rebuild the template.

The R checks report any activity in the database that is missing from the CSV.

---

## 5. The Excel workbook

| Sheet | Contents |
|---|---|
| README | How to use it, the method, sources, limits |
| Inputs | Scenario name, window, reference run, Statistics Canada years |
| Results | Headline (Ontario and Canada), GDP FYI comparison, GDP by sector, jobs by sector |
| Checks | Every check, OK / CHECK / Info. The Results status line counts the CHECKs. |
| GTAP_Base | Base-year levels for Canada (output, intermediates, labour, GDP) |
| GTAP_Results | Paste area: 8 blocks of 34 activities × up to 15 years, plus qgdp |
| Calc_GDP | Chained output, intermediates and GVA, per cent change by activity; the qgdp FYI; index grids |
| Calc_Jobs | Cumulative labour indexes, end-of-window labour and per cent change by activity (A-M); the alternative averaged over the window (N-Q) |
| GDP_by_NAICS | GDP concordance (editable) and the calculation for each industry |
| Jobs_by_NAICS | Employment concordance (editable) and the calculation for each line |
| Data_GDP, Data_Jobs | Statistics Canada extracts, 2017 onwards |
| GTAP_Sectors | The 34 activities and the GTAP 65-sector codes in each |
| About_GDP_Totals | Why GTAP's qgdp is not the sum of the industries |

* Everything is plain formulas: `SUMIFS`, `INDEX`/`MATCH`, `SUMPRODUCT`. There are no
  macros, no dynamic arrays and no links to other files.
* Every input block is a **named range**, e.g. `in_qo_ref`, `base_output`, `FirstYear`.
  That is how the R script finds them.
* To shorten the window, change *Number of years*. The grids ignore later columns,
  which are greyed out.
* To update the Statistics Canada data without R, paste a newer extract into `Data_GDP`
  or `Data_Jobs` in the same layout and choose the year on `Inputs`.

---

## 6. Checks

The R checks (`on_checks()`) and the workbook's Checks sheet test the same things:

* every GTAP activity in the database is known;
* every detailed industry is mapped, and no aggregate is;
* GTAP codes in both concordances are recognised;
* Statistics Canada published every value used, for the years used;
* every GTAP sector has some Ontario GDP;
* sector totals equal NAICS totals;
* every requested year has a solution in both runs (R stops if not; the workbook
  counts the cells);
* for information, the sum of the detailed industries is compared with StatCan's
  "All industries";
* for information, `qgdp` is compared with the sum of industry GVA.

Run the tests after any change to the R code or the concordances:

```bash
Rscript tests/test_ontario.R
```

---

## 7. Limits

* **Same per cent within an industry.** Ontario's industry mix is captured. Differences
  within an industry (product mix, export exposure, trading partners) are not.
* **Two different time points.** GDP impacts are averages over the window. Job impacts
  are at its end, as in the deck. `Calc_Jobs` columns N-Q show the job change averaged
  over the window for comparison.
* **Today's employment.** Jobs apply a future per-cent change to the latest
  employment levels.
* **Employees only.** SEPH counts employees, not the self-employed, and excludes
  fishing, private households, religious organisations and the military.
* **Chained dollars do not add up exactly.** Ontario's detailed industries sum to
  about 1.5% more than StatCan's total (2025). Shares use the sum of the industries.
* **One labour mix per sector.** Both labour types are combined with GTAP's value
  weights (`EVOS`). The headcount mix of skilled and unskilled workers is not
  available in GTAP.
* **Two labour types in the workbook.** It assumes exactly two, as in this
  aggregation. The R code handles any number.

---

## 8. What changed from the prototype workbook

| Prototype (DB10) | Now |
|---|---|
| GTAP DB10 base data (2014 reference, 2023 projection) | DB12, `dat-bs1b-br1r-2025.har` |
| StatCan GDP 2024, sheet removed for size, values hard-coded | 2025, a compact extract with years 2017-2025 (about 250 KB), selectable |
| Sector GVA changes divided by GVA at **basic-price** intermediates | Same GVA definition top and bottom |
| Finance mapped to a non-existent "Financial Sector", dropped from totals | Mapped to `a_BusServ` |
| Special aggregate 51A counted, ICT overstated by a third | Aggregates flagged, never mapped |
| Dwellings and public administration labels swapped, matched by name | Matched by GTAP code |
| Employment sheet mixing hierarchy levels, coverage depending on which lookups happened to succeed; finance jobs (336,000 in Ontario) left out of the totals | One line per StatCan industry used, explicit weights and pools, finance included |
| Policy against **base** run | Policy against **rerun** by default (base selectable) |
| Totals: unclear which GDP | Sum of industries (GDP at basic prices), with `qgdp` as an FYI |
