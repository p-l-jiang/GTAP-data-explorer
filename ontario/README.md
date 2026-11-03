# ontario/

Reference data for the Canada → Ontario conversion. The full guide is
[docs/ONTARIO_CONVERSION.md](../docs/ONTARIO_CONVERSION.md).

| File | What it is | Edit it? |
|---|---|---|
| `gtap_activities.csv` | The 34 GTAP activities of the DB12 aggregation, with names | When the aggregation changes |
| `concordance_gdp.csv` | Each industry in table 36-10-0711-01 → GTAP activity. Only `type = detail` rows are mapped. | Yes: column `gtap_activity` |
| `concordance_employment.csv` | Each employment line (table 14-10-0202-01 or 32-10-0216-01) → GTAP activity or pool (`a+b+c`), with weight 1 or -1 | Yes: `weight`, `gtap_activity` |
| `gdp_totals_note.txt` | Text of the workbook's About_GDP_Totals sheet | Rarely |
| `statcan-cache/` | Statistics Canada extracts used by R and the workbook, with fetch dates | No: refresh with `on_gdp_data(refresh = TRUE)` and `on_jobs_data(refresh = TRUE)` |
| `Ontario_Conversion_Template.xlsx` | The stand-alone Excel workbook, without GTAP data | No: rebuild with `Rscript scripts/build_ontario_template.R` |

After editing a CSV:

1. Run `Rscript tests/test_ontario.R`.
2. Rebuild the template so Excel and R stay in step.

GTAP data (`.har`, `.sl4`) and filled workbooks must never be committed: the
`.gitignore` blocks them.
