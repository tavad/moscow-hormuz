# From Moscow to Hormuz: replication package

Code, data, and figures for:

> Tavadyan, A. (2026). *From Moscow to Hormuz: Central Bank Balance Sheets as Early
> Warnings of Geopolitical Capital Flight.*

The monitoring procedure in section 5 runs live at
[https://tvyal.com/rate/stress](https://tvyal.com/rate/stress).

![FX reserves excluding gold for ten economies, indexed to February 2022 = 100. The shaded bands mark the Russian (2022) and Iranian (2025–26) reallocation waves; the transit economies pull away from the stress zones within weeks of each.](plots/png/fig2_fx_reserve_divergence.png)

## Contents

| Path | What it is |
|---|---|
| `pub_02_capital_flows_imf.R` | Figures 2, 3, 4, 6: IMF IRFCL reserves, gold, money-market rates, WEO GDP |
| `pub_03_hormuz_portwatch.R` | Figure 1: Strait of Hormuz daily transits (IMF PortWatch) |
| `pub_04_armenia_cba_timeline.R` | Figure 5: Central Bank of Armenia daily analytical accounts |
| `pub_theme.R` | Shared figure styling (sourced by the three scripts above) |
| `plots/png/` | The six figures as published |
| `plots/tiff/` | The same figures as LZW TIFF, the format used for journal submission |
| `data/` | Frozen CSV snapshot of every input series, as fetched in August 2026 |

## Reproducing the figures

```sh
Rscript pub_02_capital_flows_imf.R
Rscript pub_03_hormuz_portwatch.R
Rscript pub_04_armenia_cba_timeline.R
```

Each script fetches from the primary source (no API keys), caches in `cache/`,
and writes every figure to both `plots/png/` and `plots/tiff/`. You need
tidyverse, scales, lubridate, httr, jsonlite, countrycode, ggrepel, readxl and
ragg installed, and Arial available to the font system.

Live fetches will reflect source revisions made after August 2026 (the IMF revises
IRFCL, and has renamed series identifiers before). The `data/` directory holds
the exact date of the published figures were built from:

| File | Source |
|---|---|
| `imf_irfcl_reserves_total_usd.csv` | IMF IRFCL, total reserve assets, USD |
| `imf_irfcl_reserve_gold_usd.csv` | IMF IRFCL, reserve gold, USD |
| `imf_irfcl_reserve_gold_fto.csv` | IMF IRFCL, reserve gold, fine troy ounces |
| `imf_mfs_money_market_rate.csv` | IMF MFS, money-market rate, % p.a. |
| `imf_weo_gdp_2025.csv` | IMF WEO, nominal GDP 2025, USD bn |
| `portwatch_hormuz_daily_transits.csv` | IMF PortWatch, Strait of Hormuz daily transit counts by vessel type |
| `cba_analytical_accounts_daily.csv` | Central Bank of Armenia, daily analytical accounts, mln AMD |

Reserve series in the paper *exclude* gold (total reserve assets minus reserve gold), so valuation gains on gold do not contaminate the flow signal. The manuscript's data note goes into this.

## License

The code is MIT-licensed (see `LICENSE`). The manuscript text and figures are © the author. The data belong to their primary sources, the IMF and the Central Bank of Armenia, and appear here exactly as their public APIs returned them.
