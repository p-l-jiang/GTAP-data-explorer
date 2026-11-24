# Tariff shocks: from a tariff schedule to a RunDynam `.PSH` file

`R/tariff_shocks.R` turns a national tariff schedule into GTAP `tms` shocks:
it finds the rate that applies to every tariff line x exporting country that
actually traded, weights those rates by import value, rolls them up to the
model's commodities and regions, and writes the change as GEMPACK shock
statements in a RunDynam policy shock file.

```
schedule(s)  --adapter-->  line x partner applied rates  --weights-->  commodity x source rates  -->  tms shocks  -->  .PSH
(CBSA TPHS,                (R/tariff_canada.R,                         (ts_rollup, aggregation     (ts_path_shocks)     (ts_write_psh)
 tracker panel, ...)        R/tariff_us.R)                              from sets.har)
```

The method is the one the Budget Lab at Yale uses for U.S. tariffs. The first
half of this note explains exactly how they do it, because every choice here
is a deliberate copy of, or departure from, theirs.

---

## 1. How the Budget Lab builds its shocks

Two repositories, coordinating through a published data bundle.

### 1.1 `BLY-Tariff-Rate-Tracker`: the statutory rate on every HTS10 x country

The tracker parses every USITC HTS revision (JSON archives, Chapter 99, the
U.S. notes) and builds the **statutory** rate for every 10-digit HTS line and
every Census country code, interval by interval:

* the **base rate** - column 1 general (MFN), or column 2 for Cuba, North
  Korea, Russia and Belarus; specific and compound duties are *not* converted
  to ad valorem equivalents (`docs/assumptions.md` #19: they count as 0 and are
  flagged);
* every **additional authority** as its own column - Section 232 (metals,
  autos, derivatives by metal content), Section 301 (China lists; Brazil),
  IEEPA reciprocal and fentanyl, Section 122, Section 338 (Canada), Section
  201, other Chapter 99;
* **stacking** by `mutual_exclusion` (232 takes the metal share; IEEPA/122 fill
  only the non-metal share; 301, 338 and 301-Brazil are additive);
* **preferences** through utilisation shares: USMCA by HTS10 from DataWeb
  (H2-2025 average), MFN exemption shares for other programmes.

The result is `total_rate` (base + all additional duties, a fraction) per
`hts10 x cty_code x [valid_from, valid_until)`. A *vintage* publishes it as
`<root>/<vintage>/{actual | scenarios/<name>}/snapshots/valid_from=<date>/rates.parquet`
plus a `manifest.json`.

**Weights.** Each vintage also ships
`weights/import_weights_hs10_country.parquet`: 2024 Census *consumption*
imports by HTS10 x country (customs value, USD), **re-keyed to the panel's
current HTS10 codes**. Codes retired since 2024 have their value moved onto
the surviving codes with the longest common prefix (HS8 first, then HS6, HS4,
HS2), split by those codes' own 2024 value, so the total is conserved and the
join to the rate panel is 100% exact (`docs/weights.md`; the tell-tale of the
older static join was `matched_imports_b` at ~94.7% of total imports, which
silently understated every weighted rate by about 0.8 pp).

### 1.2 `BLY-Tariff-Model` Step 0a: rates -> GTAP shocks (`src/00a_prepare_rate_inputs.R`)

1. **Weights carry the GTAP sector.** `attach_gtap_code()` joins each HTS10 on
   its first six digits to `resources/rate_aggregation/hs6_gtap_crosswalk.csv`
   (HS6 -> one of the 65 GTAP commodities, strictly 1:1). An unmapped HS6 with
   trade is a hard error. Zero-value pairs are dropped.
2. **The pair frame is driven by the weights** (`build_pair_frame()`): every
   traded `(hts10, cty_code)` is left-joined to the scenario snapshot at the
   date and to the *baseline* snapshot (`baseline_date: 2025-01-01`, series
   `actual`). A coverage guard measures the import value that matched exactly;
   at the tip date anything less than 100% stops the run. Remaining gaps are
   filled by the partner's mean rate over the HS8, HS6, HS4, HS2 prefix, then
   the partner's overall mean (`apply_prefix_rate_fallback()`).
3. **Delta.** `delta = level - base_level`: the change in the statutory total
   rate since 1 January 2025. The GTAP database's own tariffs are never read;
   the shock is the change, not a level.
4. **Partners.** Census codes map to eight groups
   (`resources/rate_aggregation/2024/country_partner_mapping.csv`): China,
   Canada, Mexico, UK, Japan, EU-27, `ftrow` (FTA partners: Australia, Korea,
   Singapore, Chile, Colombia, Peru, CAFTA-DR, Bahrain, Israel, Jordan, Oman,
   ...), and `row` for everything else - the regions of their GTAP aggregation.
5. **Noncompliance (rate "b").** `apply_eta_prime()` multiplies each pair's
   delta by `eta' = 1 - eta`, a calibrated factor per GTAP commodity x partner
   group (Korea split out of `ftrow`) from `calibrate.R`, which fits statutory
   rates to the duties Treasury actually collects. Uncovered cells pass through
   at 1. **Only rate (b) reaches GTAP.**
6. **Roll-up.** `rollup_gtap()`:
   `etr(partner, gtap) = sum(delta x imports) / sum(imports)` - an
   import-value-weighted mean with fixed 2024 weights.
7. **Shock file.** `write_shocks()` writes, for the reference date only
   (`gtap_reference_date`, e.g. 2026-11-10), one line per non-zero cell, rounded
   to 0.1:
   ```
   Shock tms("mvh","Canada","USA") = 12.3;
   ```
   commodity, source, destination - the U.S. is always the importer.

### 1.3 Step 0b: running GTAP (`src/00b_run_gtap.R`)

`run_gtap()` lowercases `shocks.txt`, appends optional retaliation shocks from
`config/scenarios/<s>/retaliation/shocks.txt`, and appends both to
`resources/gtap/cmf_template.cmf` - standard comparative-static GTAP v7 closure
(`tms` exogenous), midpoint method with 2-4-6 steps, `basedata.har`, `default.prm`.
`gtapv7.exe -cmf` solves; `sltoht` extracts the variables in
`resources/gtap/tariff_model.map` (`qo`, `qgdp`, `qmwreg`, `ppa`, ...) for the
downstream price, revenue and macro modules.

### 1.4 Five things worth knowing about that method

1. **Percentage points, not power.** `tms` is the per-cent change in the
   *power* of the tariff, `1 + t`. Moving from `t0` to `t1` is exactly
   `100 x ((1 + t1)/(1 + t0) - 1)`. Shocking `100 x (t1 - t0)` is exact only
   when `t0 = 0`; otherwise it overstates the shock by the factor `1 + t0`
   (5% -> 30%: 25.0 instead of 23.8).
2. **Fixed weights understate high tariffs.** A line whose tariff chokes off
   trade gets a small weight in the year it is measured. Using 2024 weights for
   2025-26 rates limits that, but prohibitive lines still pull the average
   down.
3. **One reference date.** The time path of rates is used for revenue, but
   GTAP sees a single snapshot.
4. **The base is the schedule on 2025-01-01, not the GTAP database.** Fine for
   a change; a level comparison with `VMSB/VCIF` would mix in methodological
   differences (MAcMap AVEs, preference utilisation).
5. **Rounding.** Cells below 0.05 pp vanish from the GTAP leg while staying in
   the price and revenue legs (their own review flags this, `docs/model_review.md`).

---

## 2. What this tool does differently, and why

| | Budget Lab | here |
|---|---|---|
| importer | U.S. only | any: an adapter per country (Canada, U.S. so far) |
| rates | tracker `total_rate` (statutory) | the adapter's applied rate; for Canada the schedule itself, best treatment claimed, specific duties valued |
| weights | 2024 Census, re-keyed to the panel | the adapter's: StatCan CIMT for Canada, the tracker bundle for the U.S. |
| commodities | HS6 -> GTAP 65, fixed | same map, then **MCOM from your `sets.har`** to your aggregate commodities |
| regions | 8 fixed partner groups | ISO -> GTAP region (GTAP 10/11 published composition), then **MREG from your `sets.har`** |
| shock | `100 (t1 - t0)` | `100 ((1+t1)/(1+t0) - 1)` by default; `--method pp` reproduces theirs |
| rounding | 0.1, zero cells dropped | 4 decimals; dropped cells counted |
| file | `Shock tms(...)` appended to a CMF | `ashock tms(...)` in one `.PSH` per year, for RunDynam |
| time | one reference date | a path of steps; each PSH holds the year-on-year change |

**Why `ashock`.** In a RunDynam policy run the Command file for a year is the
base-case shocks for that year plus the policy shocks, and GEMPACK will not
accept the same variable shocked twice by the same kind of statement. `ashock`
("additional shock") adds the policy change to whatever the base case does to
`tms` that year; `tshock` would override it. If your base case never touches
`tms` the two agree with a plain `shock`. Choose with `--statement`.

**Why year-on-year.** RunDynam applies a PSH within the solution for one
year, as a change from that year's starting database. A path
`2024 (anchor) -> 2025 -> 2026` therefore writes `2025.psh` with the change
from 2024 to 2025 and `2026.psh` with the change from 2025 to 2026; the shocks
compound back to the 2026 level. A temporary measure appears as a rise and,
the next year, the matching fall. Select each year's file on RunDynam's
Closure/Shocks page, and use a `NONE.PSH` (a file holding only a `!` comment)
for policy years without one.

**Level mode.** `ts_level_shocks()` computes the shock that moves the
database's own tariff power, `VMSB/VCIF` (for RunDynam, from the
`dat-*-<year-1>.har` that starts the year), to the schedule's level. Use it
deliberately: it shocks every difference between the database's tariffs and
yours, policy or not.

---

## 3. Canada

### 3.1 The schedule

The CBSA's Customs Tariff database (`01-99-<year>-<edition>-eng.accdb`,
table `TPHS`) holds one row per heading, tariff item (8 digits) and statistical
suffix (10 digits), with the rate under each of 26 tariff treatments:

| column | treatment | who |
|---|---|---|
| MFN | Most-Favoured-Nation | almost everyone |
| General Tariff | General Tariff | countries without MFN: North Korea; Russia and Belarus since 2022 |
| UST, MXT | CUSMA | United States (and Puerto Rico), Mexico |
| CEUT | CETA | EU-27 member states and their territories |
| UKT | Canada-UK TCA | United Kingdom, Channel Islands, Isle of Man, Gibraltar |
| CPTPT | CPTPP | Australia, Brunei, Chile, Japan, Malaysia, Mexico, New Zealand, Peru, Singapore, Viet Nam |
| CPUKT | CPTPP (UK) | United Kingdom - column new in the 2026-2 edition, effective 2026-09-01 |
| KRT, CIAT, CT, CRT, IT, NT, SLT, PT, COLT, JT, PAT, HNT, UAT | bilateral FTAs | Korea, Israel, Chile, Costa Rica, Iceland, Norway, Switzerland-Liechtenstein, Peru, Colombia, Jordan, Panama, Honduras, Ukraine |
| AUT, NZT | Australia / New Zealand Tariff | legacy, ~670 items |
| GPT, LDCT, CCCT | unilateral preferences | GPT and LDC beneficiaries, Commonwealth Caribbean |

Who may claim what comes from the CBSA's *List of countries and applicable
tariff treatments* (identical in the 2025 and 2026 editions), stored as
`tariffs/canada/country_treatments.csv`. The rate for a pair is the **lowest
rate among the treatments the exporter is entitled to that the line offers**,
measured against MFN (or the General Tariff for the three non-MFN countries).
That assumes every importer claims the best preference; `--pref-utilization`
(scalar or by treatment, R API) blends towards MFN.

### 3.2 Specific and compound duties

About 400 tariff items carry specific or compound rates - supply-managed
dairy, poultry and eggs over access commitments
(`245.5 % but not less than $4.52/kg`), sugar, wine and spirits
(`12.28 c/litre of absolute ethyl alcohol`), some produce
(`8.43 c/kg but not less than 8.5 %`). Every string parses into
*main [but not less than floor [or more than cap]] [plus extra]*.
StatCan reports a quantity with each import line, so the specific parts are
valued at the pair's own unit value, `duty per unit x quantity / value`,
converting units where needed (kg, tonne, litre, hl, LPA, dozen, each). Where
no usable quantity exists the specific part counts as zero and the pair is
flagged; on 2024 trade that is CAD 0.15 million out of CAD 767 billion.

### 3.3 Weights

`CIMT-CICM_Imp_<year>.zip` from
<https://www150.statcan.gc.ca/n1/pub/71-607-x/2021004/zip/> (Open Government
Licence - Canada): HS10 x country (ISO2) x province x month, value in CAD
and quantity. The adapter sums it to HS10 x country for the year; the first
eight digits are the tariff item. Items renumbered since the weight year
borrow the first tariff item under the same HS6 (13 pairs in 2024 data).

### 3.4 What is *not* in the schedule

Surtaxes are separate orders under the Customs Tariff and do not appear in
`TPHS`: the 2025 countermeasures on U.S. goods, the China surtax order
(electric vehicles, steel and aluminium), the 2025 steel measures. Add them as **overlays**
(`tariffs/canada/surtax_overlay.TEMPLATE.csv`): tariff-line prefix, partner,
per cent, validity dates. Within one measure the highest matching row applies;
different measures add. With `overlay_mode: annual` a measure counts by the
share of the year it was in force - the annual average an annual model wants.

### 3.5 What the two attached schedules give

On 2024 Canadian imports (CAD 767 billion; 97.1% kept after removing chapters
98-99 and Canadian re-imports):

* the trade-weighted applied rate is **0.544%** under the 2025-0 schedule
  and **0.543%** under 2026-2 (China 3.19%, Brazil 0.23%, Viet Nam
  0.19% -> 0.15%, Japan 0.014% -> 0.010%, U.S. 0.02%, Mexico 0.00%);
* at GTAP 65 x 160 detail only **20 cells change by 0.0001 or more** - CPTPP
  and other staged cuts on leather, dairy and food from Malaysia, Singapore,
  Viet Nam, Japan and Australia, the largest -2.98 (`lea` from Malaysia).

Canada's tariff *policy* of 2025-26 lives in the surtaxes, not in the
schedule; without overlays a 2025 -> 2026 shock is close to zero, which is
the right answer for the schedule alone.

---

## 4. Running it

Canada, two schedules:

```bash
Rscript scripts/make_tariff_shocks.R --country canada \
    --weights CIMT-CICM_Imp_2024.zip \
    --from 01-99-2025-0-eng.accdb --from-date 2025-01-01 \
    --to   01-99-2026-2-eng.accdb --to-date 2026-09-01 --label 2026 \
    --sets data/sets.har --out shocks/ca_2026
```

A path with surtaxes: copy `tariffs/examples/canada_path.yaml`, edit the
paths, then

```bash
Rscript scripts/make_tariff_shocks.R --spec my_path.yaml
```

United States, from a tracker vintage (parquet needs `arrow`):

```bash
Rscript scripts/make_tariff_shocks.R --country us \
    --weights <vintage>/weights/import_weights_hs10_country.parquet \
    --from <vintage>/actual/snapshots/valid_from=2025-01-01/rates.parquet \
    --to   <vintage>/actual/snapshots/valid_from=2026-11-10/rates.parquet \
    --label 2026 --sets data/sets.har --out shocks/us_2026
```

The `--method pp --statement shock` options, with the Budget Lab's eight-region
aggregation passed as `--regions`, reproduce their `shocks.txt` without the
noncompliance factor (which needs their calibration output).

Reading the `.accdb` needs `mdb-export` (mdbtools: `apt install mdbtools`,
`brew install mdbtools`). On Windows without it, open the database in Access,
export table TPHS to CSV and pass the CSV. Reading `sets.har` needs `HARr`.

### Outputs

| file | what |
|---|---|
| `<prefix>_<step>.psh` | shock statements for that year, with a comment header recording the inputs |
| `<prefix>_shocks.csv` | every commodity x source cell: weight, rate before, rate after, shock |
| `<prefix>_rates_pct.csv` | the trade-weighted rate at every step, per cent |
| `<prefix>_coverage.csv` | import value kept, and dropped at each step with the reason |

**Pass `--sets`.** Without it, element names are the GTAP 65 commodity codes
and the GTAP 11 regions as published; RunDynam will reject any name that is
not in the model's sets. With it, commodities and regions follow your
database's own `MCOM` and `MREG`, so the names match by construction.

### Checks

`Rscript tests/test_tariff_shocks.R` - 39 checks, built in memory: parsing
every rate form, AVE arithmetic (floors, caps, compound, unit conversion),
treatment choice (CUSMA, CPTPP, GPT, General Tariff, unlisted countries,
utilisation), proxies for renumbered items, the roll-up, the `sets.har`
mapping, shock arithmetic, the PSH format, path compounding, overlays and the
U.S. adapter.

---

## 5. Known limits

* **Preference utilisation** defaults to 100%. In practice a sizeable share of
  CUSMA-eligible trade enters at MFN (often because MFN is already free, which
  costs nothing here, but not always).
* **Rules of origin** are not modelled: entitlement is by country of origin as
  StatCan records it.
* **Tariff-rate quotas** are modelled through the within/over-access tariff
  items themselves, each weighted by what actually entered under it. A change
  in the quota volume is not a change in any rate and is not captured.
* **Value basis.** Canadian duty is levied on value for duty (broadly FOB);
  GTAP's `tms` applies to CIF. The difference is the freight margin's share of
  the duty, usually second order.
* **Composite regions** use the GTAP 11 composition. For another release pass
  `--gtap-version 10`, or let `sets.har` decide: a country whose ISO3 code is a
  DREG element always maps to itself.
* **Anti-dumping and countervailing duties** are not in either schedule.
