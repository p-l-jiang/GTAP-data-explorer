# Why the national GDP change is not the sum of the industry changes

**Question.** For a region, the total GDP impact reported by GTAP-RD differs from the
sum of all the sectors' GDP impacts. Why, is it an error, and which total should be
reported?

**Short answer.** The two numbers measure different things.

* GTAP's national real GDP (`qgdp`) is **GDP at market prices**, built from the
  expenditure side: what households, government and investors spend (including
  sales taxes), plus exports, less imports.
* The sector figures are **gross value added (GVA) at basic prices**: what each
  industry produces less what it buys from other industries.

GDP at market prices = GVA at basic prices + **taxes less subsidies on products**.
Those taxes (sales taxes, import tariffs, taxes on intermediate and investment
purchases, export taxes) belong to no industry. When a policy changes the volume of
taxed spending, real GDP at market prices moves and no industry's value added does.
That, plus a few smaller effects listed below, is the gap.

**It is not a methodological error.** It becomes one only when the two concepts are
mixed. The previous prototype workbook did contain errors of that kind; they are
listed at the end and fixed in the new products.

**What to report.** Report the **sum of the industries** (GDP at basic prices) as the
total, for Ontario and for Canada. Show GTAP's `qgdp` as a separate, clearly labelled
FYI item, together with the gap. Both products do this.

---

## 1. Where the difference comes from in the model code

References are to the model code supplied (`gtapv7-rd.txt`, GTAPv7-RD, July 2018
revision), by equation name and line number.

### 1.1 What `qgdp` is

`E_qgdp` (lines 3306-3315):

```
GDP(r) * qgdp(r) = sum{c, VGP(c,r) * qga(c,r)}          government, purchasers' prices
                 + sum{c, VPP(c,r) * qpa(c,r)}          households, purchasers' prices
                 + sum{c, VIP(c,r) * qia(c,r)}          investment, purchasers' prices
                 + sum{c,d, VFOB(c,r,d) * qxs(c,r,d)}   exports, FOB
                 + sum{m, VST(m,r) * qst(m,r)}          international margin services
                 - sum{c,s, VCIF(c,s,r) * qxs(c,s,r)}   imports, CIF (before tariffs)
```

with `GDP(r)` the sum of the `GDPEXP` components (lines 3254-3274). Final demand is
valued at purchasers' prices, which include every tax on products, and imports are
deducted before tariffs. So `qgdp` is a volume index of **GDP at market prices**.

### 1.2 What a sector's "GDP" is

The sectoral calculation (R: `on_gva_change()`, workbook: `Calc_GDP`) chains, for each
activity *a*:

```
output        MAKB(a)            output at basic prices, chained with qo(a,r)
intermediates VDFP(a) + VMFP(a)  intermediate inputs at purchasers' prices, chained with qint(a,r)
GVA           output - intermediates
```

In levels, `MAKB - (VDFP + VMFP) = EVFP + output tax`, i.e. factor payments plus net
taxes on production: **GVA at basic prices**, the concept Statistics Canada publishes
in table 36-10-0711-01. Summed over industries it excludes all taxes on products.

The model splits GDP the same way in its own summary output: `GDPINC` (lines 5484-5490)
is factor income `EVFP` plus `"IndTaxes"` = `INDTAX - TAXRFU` (lines 1587-1589), the
indirect taxes other than those on factor use.

### 1.3 The identity in levels

For any region and year of the database:

```
GDP at market prices = GVA at basic prices
                     + taxes on intermediate inputs        (VDFP-VDFB, VMFP-VMFB)
                     + taxes on household purchases        (VDPP-VDPB, VMPP-VMPB)
                     + taxes on government purchases       (VDGP-VDGB, VMGP-VMGB)
                     + taxes on investment purchases       (VDIP-VDIB, VMIP-VMIB)
                     + import duties                       (VMSB-VCIF)
                     + export taxes                        (VFOB-VXSB)
```

This was checked on the GTAP Data Base 12 file supplied (`dat-bs1b-br1r-2025.har`):
for Canada it closes to rounding, and the product taxes are roughly **7% of GDP**,
mostly sales taxes on household purchases (about 4%) and on intermediate inputs
(about 2%), with investment about 1% and tariffs under 0.5%. The repository's
**Data checks** tab and `gtap_gdp_reconciliation()` reproduce this for any database.

### 1.4 The identity in changes

Two pieces of the model make the change version explicit.

**A sector's real GVA.** The production nest (`E_qint`, `E_qva`, `E_qo`, lines
1101-1149) implies, for each activity, by the usual CES and zero-profit algebra:

```
VOS*qo - VINT*qint = VVA*qva + VVA*ava + VINT*aint + VOS*ao
```

so the chained change in output less intermediates is the change in primary factor
input plus technical change in that activity (plus `PTAX*qo`, because output is
valued at basic prices).

**Real GDP.** The equivalent-variation decomposition `E_EV_ALT` (lines 4111-4161)
splits the welfare change into allocative efficiency, endowments, technology, terms
of trade and population. The first three together correspond to the change in real
GDP (expressed per capita, and net of depreciation through the `VDEP*kb` term). Its
**allocative efficiency** block lists every tax times the change in the quantity it
is levied on:

| Term in `E_EV_ALT` | Tax | In a sector's GVA? |
|---|---|---|
| `PTAX(c,a,r) * qca` | output taxes | yes (output at basic prices) |
| `ETAX(e,a,r) * qfe`, `INCTAX * qes` | taxes on factor use and income | yes (inside `EVFP`) |
| `DFTAX * qfd`, `MFTAX * qfm` | taxes on intermediate inputs | **no** |
| `DPTAX * qpd`, `MPTAX * qpm` | sales taxes on household purchases | **no** |
| `DGTAX * qgd`, `MGTAX * qgm` | taxes on government purchases | **no** |
| `DITAX * qid`, `MITAX * qim` | taxes on investment purchases | **no** |
| `XTAXD * qxs` | export taxes | **no** |
| `MTAX * qxs` | import tariffs | **no** |

And its **technology** block includes terms that belong to no domestic industry:

| Term | Meaning |
|---|---|
| `VMSB(c,s,r) * ams(c,s,r)` | import-augmenting technical change (often used for non-tariff barriers) |
| `VTMFSD * atmfsd` | efficiency of international transport |
| `VFP(c,a,r) * afa(c,a,r)` | input-specific intermediate efficiency, which the composite `qint` already nets out |

So, to first order,

```
change in real GDP (market prices) - sum of sector GVA changes
   = sum over all product taxes of  tax x change in taxed quantity
   + import and transport technical change (ams, atmfsd, afa)
```

The tax terms are exactly the quantities a trade policy moves. A new counter-tariff
that cuts imports, for instance, reduces `MTAX * qxs` (tariff revenue at base-year
rates on a smaller volume) and, through lower real incomes, the sales-tax terms on
household purchases. Real GDP at market prices then falls by more than the sum of
the sectors.

### 1.5 Smaller, purely statistical differences

* **Weights.** `qgdp` is re-weighted every year with that year's updated database. The
  sectoral levels are chained from fixed base-year values.
* **Additivity.** Chained volume measures do not add up exactly. This is the same
  reason Statistics Canada's chained-dollar industries do not sum to its "All
  industries" line. In the 2025 data for Ontario, the detailed industries sum to about
  1.5% more than the total.
* **Output aggregation.** `qo` aggregates commodities at supply prices, whereas the
  workbook values activity output with `MAKB`. The difference is negligible unless
  output-tax rates differ greatly across one activity's commodities.

---

## 2. Is the difference a methodological error?

**No.** The gap is real economics, not a bug in the model or in the chaining: it is the
change in the volume of taxed spending, plus effects (import and transport
productivity) that no industry owns. Both numbers are correct answers to different
questions.

**It becomes an error when the two concepts are mixed**, for example:

* quoting `qgdp` as "the total" above an industry table that is supposed to add up
  to it;
* dividing a sector's GVA change computed one way by a base level computed another
  way;
* summing industries that overlap, or dropping industries silently, so the "sum of
  sectors" is not the sum of the right sectors.

The prototype workbook (`Ontario_Conversion_DB12.xlsx`, DB10 data) had four errors of
this second kind. Each is fixed in the new products.

| # | Prototype | Effect | Fix |
|---|---|---|---|
| 1 | Sector GVA **changes** used intermediates at purchasers' prices (the R tool's default, matching `qint`). Base-year GVA **levels** (sheet "GDP SHARES", column S) used intermediates at **basic** prices. | Per-cent changes understated where input taxes are large: by roughly 10% for chemicals and land transport. | Numerator and denominator use the same GVA: output (MAKB) less intermediates at purchasers' prices. |
| 2 | Finance industries (52BX, 522B, 5222, 52C, 52D, 526A) were mapped to "Financial Sector", which is not a sector in this GTAP aggregation (finance is in Business services). | Returned `#N/A` and dropped out of every total: about C$82 billion of Ontario GDP. | Mapped to `a_BusServ`. |
| 3 | NAICS 51A, a Statistics Canada special aggregate overlapping 517, 518 and 519, was counted as if it were a detailed industry. | Ontario ICT GDP overstated by about one third (C$91.6 billion instead of C$69.0 billion, 2024). | Every aggregate is flagged in the concordance and never mapped. A check fails if one is. |
| 4 | Sector names were attached to the wrong codes: `c_govserv` was labelled "Dwellings" and `c_dwellings` "Public administration", and the matching was done by name. | Ontario's public administration, education and health took dwellings' per-cent change, and vice versa. | All matching is by GTAP code (`a_GovServ`, `a_Dwellings`), never by name. |

---

## 3. The recommended way to report total GDP impacts

1. **Headline total = sum of the industries**, for Ontario and for Canada: GDP at basic
   prices. The per cent is (total change) / (total base GDP). This is the only total
   that:
   * is the same concept as the Statistics Canada data the Ontario figures are built
     on (table 36-10-0711-01, GDP at basic prices);
   * adds up exactly to the industry table;
   * can be produced for Ontario at all, because the allocation works industry by
     industry.
2. **Show `qgdp` for Canada as an FYI item**, next to GTAP's own sum of industry GVA and
   the gap in percentage points, labelled as net taxes on products and other items no
   industry owns. If it is quoted, call it "national real GDP at market prices". Never
   present it as the total of the industry table.
3. **If a market-price figure for Ontario is ever required**, the simplest defensible
   approximation is: Ontario's basic-price change + (Ontario's share of Canada's
   basic-price GDP) × (Canada's gap). Label it as an approximation. Ontario's share of
   product taxes depends on its share of taxed spending, which this method does not
   model.

### Where this appears in the products

| Product | Headline total | FYI comparison |
|---|---|---|
| Excel workbook | `Results`: GDP at basic prices, sum of industries | `Results`, "FYI: Canada in GTAP": qgdp, sum of GVA, gap. Explanation on `About_GDP_Totals`. |
| R (`on_tables()`) | `summary`, `gdp_sector` (total row) | `memo` |
| R script output | `ontario_results.xlsx`, sheets "Summary" and "GDP by sector" | sheet "GDP FYI" |
| Shiny app | Ontario conversion → Summary | same tab, "National GDP against the sum of industries" |
