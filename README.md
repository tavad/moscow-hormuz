# From Moscow to Hormuz: the R code and data

The R code reproducing each indicator in:

> Tavadyan, A. (2026). *From Moscow to Hormuz: The Self-Concealing Windfall of
> Financial Sanctions.*

Archived at [10.5281/zenodo.21762629](https://doi.org/10.5281/zenodo.21762629).
A continuous update of the monitoring procedure described in section six is
published at [tvyal.com/rate/stress](https://tvyal.com/rate/stress).

![Foreign exchange reserves (excluding gold), indexed to February 2022 = 100, for selected economies. The two shaded areas mark the Russian (2022) and Iranian (2025–26) waves. The corridor economies diverge from the baseline in both cases.](plots/png/fig02_fx_reserve_divergence.png)

## Contents

| Path | What it is |
|---|---|
| `R/pub_01_fetch_imf_panels.R` | Fetches the IMF Central Bank Survey and the WEO indicator panels. Run first |
| `R/pub_02_capital_flows_imf.R` | Figures 2, 3, 4 and 8: IRFCL reserves, gold, money-market rates, WEO GDP |
| `R/pub_03_hormuz_portwatch.R` | Figure 1: Strait of Hormuz daily transits (IMF PortWatch) |
| `R/pub_04_armenia_cba_timeline.R` | Figure 7: Central Bank of Armenia daily analytical accounts |
| `R/pub_05_sensor_panel.R` | Table 1: the corridor sensor panel |
| `R/pub_07_cost_inversion.R` | Figures 5 and 6: the buffer drawdown and the inversion |
| `R/pub_08_tables.R` | Tables 2, 3 and 4: the cost of absorption, the inversion, the control episode |
| `R/pub_theme.R` | Shared figure styling (sourced by the scripts above) |
| `plots/png/` | The eight figures as published |
| `plots/tiff/` | The same figures as 600 dpi LZW TIFF, the format the journal asks for |
| `outputs/` | The four tables as generated, in pandoc pipe format |
| `data/` | The statistical series behind them, as published in August 2026 |

## Reproducing the figures and tables

Run from the repository root, in this order:

```sh
Rscript R/pub_01_fetch_imf_panels.R
Rscript R/pub_02_capital_flows_imf.R
Rscript R/pub_03_hormuz_portwatch.R
Rscript R/pub_04_armenia_cba_timeline.R
Rscript R/pub_05_sensor_panel.R
Rscript R/pub_07_cost_inversion.R
Rscript R/pub_08_tables.R
```

`pub_01` through `pub_04` fetch from the primary source (no API keys) and cache in
`cache/`; `pub_05`, `pub_07` and `pub_08` read those caches. Figures are written to
both `plots/png/` and `plots/tiff/`, tables to `outputs/`. You need tidyverse,
scales, lubridate, tidyr, readr, httr, jsonlite, countrycode, ggrepel, readxl and
ragg installed, and Arial available to the font system.

## The data

A fetch made today will not return the August 2026 series. The IMF revises IRFCL and
adds a month to each series on its own schedule, and it has renamed series identifiers
before, so a later release can move the last observation in a figure or a table cell.
`data/` holds the exact series the published figures and tables were built from. IRFCL,
PortWatch and the Central Bank of Armenia were pulled on 10 August 2026, the Central
Bank Survey and the WEO panels on 4 August 2026.

The scripts also stop at a fixed month. `DATA_CUT` in `pub_02` and `pub_05` holds the
reserve and rate series at June 2026, the last month the whole panel reports, so that
one economy reporting ahead of the others cannot move a figure or a table cell. Raise
it to read the later data, at the cost of the published numbers.

| File | Source |
|---|---|
| `imf_irfcl_reserves_total_usd.csv` | IMF IRFCL, total reserve assets, USD |
| `imf_irfcl_reserve_gold_usd.csv` | IMF IRFCL, reserve gold, USD |
| `imf_irfcl_reserve_gold_fto.csv` | IMF IRFCL, reserve gold, fine troy ounces |
| `imf_mfs_money_market_rate.csv` | IMF MFS, money-market rate, % p.a. |
| `imf_mfs_central_bank_survey.csv` | IMF MFS Central Bank Survey: monetary base, net foreign assets, claims on non-residents |
| `imf_weo_gdp_2025.csv` | IMF WEO, GDP 2025, USD bn |
| `imf_weo_ngdp_rpch.csv` | IMF WEO, real GDP growth, percent |
| `imf_weo_ggxcnl_ngdp.csv` | IMF WEO, fiscal balance, % of GDP |
| `imf_weo_ggxwdg_ngdp.csv` | IMF WEO, gross public debt, % of GDP |
| `portwatch_hormuz_daily_transits.csv` | IMF PortWatch, daily transits through the Strait of Hormuz by vessel type |
| `cba_analytical_accounts_daily.csv` | Central Bank of Armenia, daily analytical accounts, million AMD |
| `cba_nir_history.csv` | Central Bank of Armenia, net international reserves, daily from 2008 |
| `sanctions_alignment.csv` | The alignment of each economy (sanctioning, non-aligned, target), which defines the control groups |

The last two have no upstream API. `cba_nir_history.csv` is the long reserve series
behind the ninety-day rate of change in Figure 7, taken from the continuous update at
[tvyal.com/rate/stress](https://tvyal.com/rate/stress). `sanctions_alignment.csv` is
the author's own reading of each economy's alignment, and the control groups in
Tables 3 and 4 are built from it.

Reserves in the paper exclude gold (total reserve assets less reserve gold) to
neutralise the appreciation effect. The note on data in the manuscript sets this out.

The generated output goes wider than the published tables in two places.
`outputs/tbl_sensor_panel.md` carries a Kyrgyz row that Table 1 does not include,
because that case is discussed in the text instead, and `pub_08` reports the
correlation between absorption and economic growth quoted in section four, which
appears in no table.

## License

The code is MIT-licensed (see `LICENSE`). The manuscript text and figures are © the
author. The data belong to their primary sources, the IMF and the Central Bank of
Armenia, and appear here as their public APIs returned them.
