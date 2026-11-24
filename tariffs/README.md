# Tariff shock resources

Reference data for `R/tariff_shocks.R` and its country adapters. Method and
usage: [docs/TARIFF_SHOCKS.md](../docs/TARIFF_SHOCKS.md).

| File | What | Source |
|---|---|---|
| `concordances/hs6_gtap65.csv` | HS6 subheading -> GTAP 65 commodity (blank for chapter 98 provisions) | The Budget Lab at Yale: `tariff-rate-tracker/resources/hs10_gtap_crosswalk.csv` (MIT licence, Copyright (c) 2025-2026 The Budget Lab at Yale), as extended with 125 further HS6 codes in `Tariff-Model/resources/rate_aggregation/hs6_gtap_crosswalk.csv`. Identical on every HS6 the two share. |
| `concordances/gtap_regions.csv` | Every country and territory -> its GTAP 10 and GTAP 11 region, with ISO3/ISO2 | GTAP Center regional composition pages (`databases/regions.aspx?version=10.211`, `11.211`); ISO codes attached by name |
| `canada/country_treatments.csv` | Which Customs Tariff treatments each country may claim | CBSA, *Customs Tariff 2026: List of countries and applicable tariff treatments* (the 2025 list is identical), country names mapped to the ISO2 codes Statistics Canada uses. Two additions are marked in the `source` column: North Korea (General Tariff; it is not on the list) and the United Kingdom's CPUKT treatment, *inferred* from the CPUKT column of the 2026-2 database (effective 2026-09-01) - confirm against the CBSA notice. |
| `canada/surtax_overlay.TEMPLATE.csv` | Format for surtaxes layered on the schedule | - |
| `us/census_country_iso2.csv` | U.S. Census Schedule C country code -> ISO2 | Code list from `tariff-rate-tracker/resources/census_codes.csv`; ISO2 attached by name |
| `examples/canada_path.yaml` | A multi-year path spec | - |

Not stored here, because they are large and published elsewhere:

* the Customs Tariff databases (`01-99-<year>-<edition>-eng.accdb`) - CBSA;
* Statistics Canada import detail (`CIMT-CICM_Imp_<year>.zip`, Open Government
  Licence - Canada) - <https://www150.statcan.gc.ca/n1/pub/71-607-x/2021004/zip/>;
* tariff-rate-tracker bundles (snapshots and weights).

`ca_write_weights_cache()` writes a compact HS10 x country aggregate (about
2 MB gzipped for 2024) that later runs read in a second; `tariffs/*/cache/` is git-ignored for it.

When the GTAP Center or the CBSA republishes, regenerate the concordance rather
than editing rows by hand, and check `*_coverage.csv` after the next run: the
share of import value kept should not fall.
