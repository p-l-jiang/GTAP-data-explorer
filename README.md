# GTAP HAR Explorer

A Shiny application for reading, checking and analysing GEMPACK header-array
files without ViewHAR, without a GEMPACK licence, and without the clipboard.

It reads the model's own inputs (`basedata.har`, `sets.har`, `default.prm`) and
its outputs (`.har` updated databases, `.sl4` solutions) using
[`HARr`](https://github.com/mivanic/HARr), then presents everything with
plain-language names next to the four-character header codes.

The division of labour this is designed for: **solve in RunDynam, analyse in R.**
`tabloToR` cannot yet run recursive-dynamic models, but nothing about the
analysis step requires GEMPACK, and that is where the manual effort actually
sits.

---

## Installing

```r
install.packages(c("shiny", "DT", "ggplot2", "plotly", "openxlsx", "cansim"))
install.packages(c("yaml", "data.table"))     # tariff shocks: --spec files, fast reads (optional)
install.packages("HARr")                       # or:
# remotes::install_github("mivanic/HARr")
```

No Fortran compiler, no GEMPACK build, no administrator rights.

## Running

```r
shiny::runApp("gtap-explorer")
```

On startup the app looks for a folder called `data/` (override with the
`GTAP_DATA_DIR` environment variable) and loads anything matching
`basedata*.har`, `*set*.har`, `*.prm` and `*.sl4`. Otherwise use the first tab
to point it at a folder.

The first tab holds three of those folder panels, one per database. Database 1
is the working database that every analysis tab reads; databases 2 and 3 are
optional and exist so that one database can be held against another on the
**Compare databases** tab - a different vintage, a different aggregation, or the
updated database a simulation wrote. Databases 2 and 3 are auto-loaded at
startup as well if `GTAP_DATA_DIR_2` and `GTAP_DATA_DIR_3` name folders.

```
gtap-explorer/
├── app.R                  # UI and server
├── R/dictionary.R         # plain-language names: headers, sets, model variables
├── R/har_utils.R          # HARr wrappers, reshaping, header metadata recovery
├── R/indicators.R         # derived economics: output, GVA, GDP, tariffs, checks
├── R/rundynam.R           # run-folder indexing, levels panel, policy deviation
├── R/workbook.R           # chained-level engine reproducing the Excel workbook
├── R/ontario.R            # GTAP results for Canada -> Ontario (GDP and jobs)
├── R/tariff_shocks.R      # tariff schedule -> trade-weighted rates -> tms shocks (.PSH)
├── R/tariff_canada.R      # Canada: CBSA Customs Tariff + Statistics Canada weights
├── R/tariff_us.R          # U.S.: Budget Lab tariff-rate-tracker snapshots
├── scripts/verify_sectoral.R  # checks the sectoral table against the workbook
├── scripts/extract.R      # batch conversion of a run directory to tidy CSV
├── scripts/ontario_conversion.R     # Ontario conversion in one command
├── scripts/build_ontario_template.R # rebuilds the Ontario Excel workbook
├── scripts/make_tariff_shocks.R     # tariff schedule(s) -> RunDynam .PSH files
├── tests/test_ontario.R   # tests for the Ontario conversion
├── tests/test_tariff_shocks.R # tests for the tariff shocks
├── ontario/               # concordances, Statistics Canada cache, Excel template
├── tariffs/               # HS6->GTAP, country->GTAP region, Canada treatments
├── docs/                  # ONTARIO_CONVERSION.md, GDP_TOTALS.md, TARIFF_SHOCKS.md
└── data/                  # put basedata.har, sets.har, default.prm here
```

---

## What each tab does

| Tab | Purpose |
|---|---|
| **Load data** | Point up to three folder panels - database 1 plus two optional ones - at folders of HAR files, assign each file its role, and see an index of every header in database 1 with its plain-language name, dimension roles and size. |
| **Scenario analysis → Sectoral GDP** | The workbook's headline block: average change in output, intermediates and GVA by activity over the reporting window, with the year-by-year chain behind any single row, the base-year levels it is anchored to, a GVA-to-GDP bridge, and a checks panel. |
| **Scenario analysis → Forecasts** | Level paths by scenario and the deviation between runs. |
| **Scenario analysis → Variable panel** | Any solution variable, every run, every year, year-on-year or compounded. |
| **Scenario analysis → Ontario conversion** | National results for Canada translated to Ontario GDP and employment by industry, with Statistics Canada data; downloads the results and a filled copy of the stand-alone Excel workbook. |
| **RunDynam run** | Point at a results folder: it identifies every file by kind, run and year, builds a levels panel across the whole projection from the updated databases, charts base / rerun / policy paths, and computes the policy deviation. |
| **Overview** | Regional accounts: GDP, its expenditure components, gross output, gross value added, capital, saving, openness. Plus GDP built independently from the value-added side. |
| **Region profile** | One region in depth: industry table (gross output, intermediates, GVA, factor bill), commodity table (output, exports, imports, tariff rates, import penetration), factor shares, trade partners. |
| **Sector across regions** | One sector compared across every region. |
| **Bilateral trade** | Exporter × importer matrices with a heat map, for values, duties, applied tariff rates, export taxes or freight margins. |
| **Parameters** | Every elasticity in the parameter file, summarised and then cell by cell. |
| **Header browser** | The general-purpose replacement for ViewHAR: any header, any file of any loaded database, filter each dimension, view long or cross-tabbed, download. |
| **Simulation results** | `.sl4` variables with readable names and units, filtered, charted, and — for RunDynam runs — traced across every loaded period. |
| **Compare databases** | Any two of the loaded databases, cell by cell, in levels and per cent. |
| **Data checks** | The accounting identities, set sizes and the aggregation mapping. |

Every table has copy, CSV and Excel buttons, so handing numbers to a note or a
deck is a download rather than a transcription.

---

## The RunDynam workflow

RunDynam names every file `<stream>-<year>.<ext>`, or `<prefix>-<stream>-<from>-<to>.<ext>`
for files spanning an interval. The stream name gains a segment at each stage,
which is how the app tells the three runs apart:

| Stream | Segments | Run |
|---|---|---|
| `bs1b` | one | Base case |
| `bs1b-br1r` | two | Rerun — the base re-solved over the policy years |
| `bs1b-br1r-pl1p` | three | Policy run |

**The policy result is the deviation of the policy run from the rerun, not from
the base.** That is what the rerun is for. The app follows that convention:
`rd_deviation()` differences Policy against Rerun, year by year.

### What is in a results folder

| Pattern | What it is | Use it for |
|---|---|---|
| `<stream>-<year>.sl4` | Solution: percentage and ordinary changes for every variable, that year | Simulation results tab |
| `dat-<stream>-<year>.har` | Updated database: the full GTAP data in levels at the end of that year | Levels panel, Compare databases, Data checks |
| `wel-<stream>-<from>-<to>.har` | Welfare decomposition written by the model's post-simulation code | Header browser |
| `vol-…`, `sum-…`, `tax-…` | Other write-statement output | Header browser |
| `<stream>-<year>.slc` | Pre-simulation coefficient values for that year | Converting that year's percentage changes into dollars |
| `<stream>-<year>.udc` | Post-simulation coefficient values | AnalyseGE |
| `<stream>-<year>.sol`, `.sli` | ViewSOL support files — they speed up ViewSOL and carry no results you cannot get elsewhere | Ignore |
| `*.rsl`, `*.seq` | RunDynam's own results and graph files | Ignore, or open in RunDynam |
| `*-ssy.csv`, `*-ssc.csv`, `*-devc.csv` | Year-on-year, cumulative and policy-deviation spreadsheets RunDynam exports | Cross-checking the app against RunDynam |
| `*.cmf`, `*.log`, `*.bot` | Command files and logs | Auditing closures and shocks |
| `aahist` | Provenance note listing the run names, years and file types | Shown in the RunDynam tab |

### Suggested sequence

1. **Index the folder.** Reads nothing; just classifies every file by kind, run
   and year.
2. **Build the levels panel.** Opens each `dat-*.har` in turn, computes the
   regional aggregates, re-runs the accounting identities, and discards the
   database again, so a twenty-year run does not sit in memory. This is the
   step that turns a folder of binaries into a time path.
3. **Read the paths.** Base, rerun and policy on one chart per region, then the
   policy deviation in per cent.
4. **Drop into the detail.** Load the policy run's solutions for the mechanism
   in percentage changes; load `dat-<...>-br1r-<year>.har` as database 2 and
   `dat-<...>-br1r-pl1p-<year>.har` as database 3, then use Compare databases on
   the pair for the same deviation in levels and dollars.

Two things worth keeping in mind. Each period's `.sl4` reports change against
*that year's* starting database, so you cannot get a cumulative result by
stacking them — that is what the updated databases and RunDynam's own `-ssc`
and `-devc` spreadsheets are for. And the `.slc` earns its keep in a dynamic
run specifically: turning a year-5 percentage change into dollars needs year
5's pre-simulation values, which the original base year cannot give you.

For anything that should not involve a person at all:

```bash
Rscript scripts/extract.R /path/to/run /path/to/run/tidy
```

which writes one tidy CSV per header plus a `solution_panel.csv` combining
every `.sl4` in the directory, with the four-digit year lifted out of the file
name into a `period` column.

---

## Ontario conversion

GTAP reports Canada as a whole. `R/ontario.R` translates the results into **GDP and
employment impacts for Ontario**: every Ontario industry takes the per-cent change of
its Canadian GTAP sector, applied to Ontario's own GDP (table 36-10-0711-01) and
employees (14-10-0202-01, 32-10-0216-01) from Statistics Canada.

* **Excel**: `ontario/Ontario_Conversion_Template.xlsx` does the whole conversion with
  plain formulas and needs no R. It ships without GTAP data. Paste the base-year levels
  and the year-on-year results, or let the script fill it.
* **R**: `Rscript scripts/ontario_conversion.R --run <RunDynam folder> --years 2025-2029 --out <folder>`
  writes the results and a filled copy of the workbook.
* **App**: *Scenario analysis → Ontario conversion*.

Statistics Canada data are fetched with `cansim` and cached in
`ontario/statcan-cache/`, so everything also works offline. The concordances are
CSV files in `ontario/`.

Why GTAP's national GDP change is not the sum of the industries, and which total to
report: [docs/GDP_TOTALS.md](docs/GDP_TOTALS.md). Full guide:
[docs/ONTARIO_CONVERSION.md](docs/ONTARIO_CONVERSION.md).

---

## Tariff shocks

`scripts/make_tariff_shocks.R` builds the **policy shock files RunDynam reads
(`.PSH`)** from a tariff schedule: the applied rate on every tariff line x
exporting country that traded, weighted by import value, rolled up to the
model's own commodities and regions (from `sets.har`), and written as

```
ashock tms("mvh","usa","can") = 2.5000;
```

one file per year. It follows the Budget Lab at Yale's method for U.S. tariffs
(and reads their tariff-rate-tracker output), and adds Canada: the CBSA Customs
Tariff database with all 26 tariff treatments, specific duties valued at
Statistics Canada unit values, and surtaxes layered on as overlays.

```bash
Rscript scripts/make_tariff_shocks.R --country canada \
    --weights CIMT-CICM_Imp_2024.zip \
    --from 01-99-2025-0-eng.accdb --from-date 2025-01-01 \
    --to   01-99-2026-2-eng.accdb --to-date 2026-09-01 --label 2026 \
    --sets data/sets.har --out shocks/ca_2026
```

How the Budget Lab does it, what is done differently here and why, and the
Canadian details: [docs/TARIFF_SHOCKS.md](docs/TARIFF_SHOCKS.md).

---

## Reproducing the results workbook

The workbook's analysis rests on one calculation, repeated: take a level in the
base year, chain it forward with each run's year-on-year percentage changes,
difference the runs, average over the window.

```
L(t)   = L(t-1) x (1 + pct(t)/100)
change = mean over t of [ L_policy(t) - L_reference(t) ]
```

Verified against sheet **2025-2040 Sectoral GDP**, range `N198:Q233`: the chain
reproduces the workbook's average level changes and percentages to every digit
the spreadsheet carries.

### The three things that have to be right

**1. The window is where both runs overlap.** The base run spans 2019-2029 but
the rerun and policy runs only 2025-2029, so the reporting window is
2025-2029. The app intersects the two runs' available years rather than taking
the span of everything loaded. Years present in one run but not the other are
excluded, not averaged over — a missing year would give a wrong number, not a
smaller one, and the Checks tab reports any it dropped.

**2. The chain starts the year before the window opens.** That is `2024`, and
the only database for it is `dat-bs1b-2024.har` from the base run — which is
correct, because at the start of the window the reference and policy paths have
not yet diverged, so both chains start from the same levels. The base-year
database is a dropdown, defaulted to that file, so the anchor is always visible
rather than inferred.

**3. The base-year levels use the right convention.** Cell `L82` labels the
workbook's output column **`MAKEBACT`** — the MAKE matrix at *basic* prices
summed by activity. That is the default. The alternatives matter and are
selectable:

| Basis | What it is | Consequence |
|---|---|---|
| `MAKB` | output at basic prices | GVA = factor cost **plus net output tax** |
| `MAKS` | output at supply prices, identically total production cost | GVA = factor cost exactly, equal to the EVFP column sum |
| `VOSB` | output by commodity | only comparable when the make matrix is diagonal |

Intermediates default to purchasers' prices, matching `qf`, the variable the
workbook chains them with.

**Confirm the anchor before trusting anything downstream.** The *Base-year
levels* sub-tab shows every candidate side by side for the chosen database and
region. Compare against column L of the workbook: if the output and intermediates
columns line up under MAKB, the app and the spreadsheet start from the same
place.

### Checks

The *Checks* sub-tab independently recomputes what the results table asserts:
GVA equals output less intermediates for every activity; the total row equals
the sum of the rows; the percentages equal mean change over mean reference
level; the first chained year reproduces `L x (1 + pct/100)` directly from the
base-year database; every requested year was available in both runs; no
activity was dropped between the database and the solutions; the percentage
changes are on a percentage scale rather than fractions; and the base-year
database passes the accounting identities. The conventions in force and the
runs being differenced are stated as Info rows, so a downloaded workbook
records how its own numbers were made.

To check against a run from the command line:

```bash
Rscript scripts/verify_sectoral.R "/path/to/run-folder" Canada 2025 2029
```

The figures it compares against live in `scripts/reference_values.local.R`,
which is git-ignored so that scenario results never reach the repository.

### One thing to decide deliberately

The workbook differences the policy run against the **base** run, and the tab
defaults to that so the numbers tie out. RunDynam's own convention is to
difference against the **rerun**, which is what the rerun exists for. The
*Compare against* selector switches between them, and they will differ whenever
the rerun is not identical to the base over the policy years.

Percentages here are the average level change divided by the average reference
level. The workbook stores this as a fraction and formats it as a percentage;
the app shows the percentage directly, so `0.0762` in Excel appears as `7.62`.

---

## Accounting identities

These were verified numerically against the supplied `basedata.har` before the
code was written; the **Data checks** tab re-runs them on whatever is loaded.

| Identity | Meaning |
|---|---|
| `Σ_c MAKS(c,a,r)` = intermediates + factor cost | Each activity's output at supply prices equals total production cost. |
| `VOSB(c,r)` = `Σ_a MAKB(c,a,r)` | Commodity output equals the MAKE matrix at basic prices. |
| `MAKB − MAKS` = `OSEP` | The net output tax. |
| `VOSB` = domestic use + exports + margin exports | The commodity market clears. |
| `VCIF − VFOB` = `Σ_m VTWR` | Freight margins. |
| `Σ VST` = `Σ VTWR` | The global transport pool balances. |
| `VMSB − VCIF` = `TFRV` = `Σ` ad valorem + specific | Import duties. |
| `VFOB − VXSB` = `XTRV` | Export taxes. |
| `EVFP − EVFB` = `FTRV + FBEP` | Factor-use taxes net of subsidies. |
| GDP (expenditure) = `Σ EVFP` + output + intermediate + investment + consumption + import + export taxes | Both sides of the regional accounts. |

On the base data the last identity closes with a discrepancy of zero.

---

## Value concepts, briefly

- **Basic prices** — what the producer receives.
- **Agents' / purchasers' prices** — what the buyer pays, taxes included.
- **Gross output** — the column sum of the MAKE matrix at supply prices, which
  is identically total production cost.
- **Gross value added** — the primary factor bill at agents' prices; output
  less intermediate consumption.
- **FOB / CIF** — export value before international freight, import value
  after it.

---

## Known limits

- `HARr` reads real, integer and character headers in the standard HAR layouts.
  An exotic header type will simply not appear in the list.
- HAR files store single-precision reals, so relative discrepancies below about
  `1e-4` in the checks tab are rounding, not error.
- If GEMPACK wrote the file in its compressed layout, the data still read
  correctly but the 70-character long names stored in the file cannot be
  recovered; the app falls back to its own dictionary, which covers every
  header in the standard GTAP v7 data structure.
- `tabloToR` handles comparative-static TABLO models only, which is why solving
  stays in RunDynam for now. If that changes, the reading and analysis layers
  here do not.

## Extending

Names live in `R/dictionary.R` — one lookup table per concept (headers,
regions, sectors, factors, model variables). Derived tables live in
`R/indicators.R`. Adding a sector aggregation or a new indicator means editing
one list, not touching the app.
