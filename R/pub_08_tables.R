# Tables 2, 3 and 4. Values recomputed from cache, not transcribed.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr)})

CORR  <- c(ARM = "Armenia", GEO = "Georgia", KAZ = "Kazakhstan", KGZ = "Kyrgyz Republic")
CMP   <- c("ARM", "GEO", "KAZ")     # the three with 2026 coverage
PRE   <- 2015:2019                  # NOT 2019-21: that window contains the pandemic contraction
POST  <- 2022:2025
WAVE_START <- as.Date("2022-02-01")
FOREIGN <- 0.03                     # foreign yield on reserves, for the carry

dir.create("outputs", showWarnings = FALSE)

# true minus sign, matching the manuscript
mn <- function(x, digits = 2, pct = FALSE, sign = TRUE) {
  ifelse(is.na(x), "n/a",
    paste0(ifelse(x < 0, "−", ifelse(x > 0 & sign, "+", "")),
           formatC(abs(x), format = "f", digits = digits), if (pct) "%" else ""))
}

cbs  <- readRDS("cache/09_mfs_cbs.rds")
fxr  <- readRDS("cache/02_imf_fx_total.rds") |> transmute(iso3 = COUNTRY, date, res_usd = value)
rate <- readRDS("cache/02_imf_rate.rds")     |> transmute(iso3 = COUNTRY, date, mmr = value)
gdp  <- readRDS("cache/02_imf_gdp.rds")
cls  <- read_csv("data/sanctions_alignment.csv", show_col_types = FALSE)

w <- cbs |>
  filter(indicator %in% c("S121_L_MB_CBS", "S121_N_NFRA_CBS", "S121_A_ACO_NRES_CBS")) |>
  pivot_wider(names_from = indicator, values_from = value) |>
  rename(mb = S121_L_MB_CBS, nfa = S121_N_NFRA_CBS, cnr = S121_A_ACO_NRES_CBS) |>
  mutate(nda = mb - nfa) |>
  inner_join(fxr, by = c("iso3", "date")) |>
  filter(!is.na(nda), !is.na(cnr), !is.na(res_usd), res_usd > 0) |>
  mutate(implied_fx = cnr / res_usd)

#### Table 2 - the cost of absorption
COMMON_END <- min(w |> filter(iso3 %in% CMP) |> group_by(iso3) |>
                    summarise(m = max(date), .groups = "drop") |> pull(m))
KGZ_END <- max(w$date[w$iso3 == "KGZ"])

cost_over <- function(end_date, who) {
  w |> filter(iso3 %in% who, date >= WAVE_START, date <= end_date) |>
    group_by(iso3) |> arrange(date) |>
    summarise(peak_d = date[which.max(nda)], peak_nda = max(nda),
              end_nda = last(nda), end_d = max(date),
              fx_end = last(implied_fx), .groups = "drop") |>
    left_join(gdp, by = "iso3") |>
    mutate(draw_usd = (peak_nda - end_nda) / fx_end / 1e9,
           pct_gdp  = 100 * draw_usd / gdp_b,
           months   = round(as.numeric(difftime(end_d, peak_d, units = "days")) / 30.44))
}

# no domestic series, no price: the cell says so rather than borrow a proxy
# from a neighbour
base_res <- fxr |> filter(iso3 %in% names(CORR), date <= as.Date("2022-03-01")) |>
  group_by(iso3) |> slice_max(date, n = 1) |> ungroup() |> select(iso3, base = res_usd)

carry <- fxr |>
  filter(
    iso3 %in% names(CORR), date >= WAVE_START,
    date <= if_else(iso3 == "KGZ", KGZ_END, COMMON_END)
  ) |>
  left_join(base_res, by = "iso3") |>
  left_join(rate, by = c("iso3", "date")) |>
  mutate(increment = pmax(res_usd - base, 0)) |>
  group_by(iso3) |>
  summarise(
    avg_inc = mean(increment, na.rm = TRUE), avg_rate = mean(mmr, na.rm = TRUE),
    months = n(), .groups = "drop"
  ) |>
  left_join(gdp, by = "iso3") |>
  # IRFCL is raw USD, gdp_b is billions
  mutate(
    carry_usd = ifelse(is.na(avg_rate), NA_real_,
                       avg_inc * (avg_rate / 100 - FOREIGN) * months / 12 / 1e9),
    carry_pct = 100 * carry_usd / gdp_b
  )

t2 <- cost_over(COMMON_END, CMP) |> arrange(desc(pct_gdp)) |>
  left_join(carry |> select(iso3, avg_rate, carry_pct), by = "iso3") |>
  mutate(total = pct_gdp + coalesce(carry_pct, 0), name = CORR[iso3])
kgz <- cost_over(KGZ_END, "KGZ") |> mutate(name = CORR[iso3])

tbl2 <- c(
  "| Economy | Buffer peak | Drawdown, $bn | Drawdown, % of GDP | Domestic rate | Carry cost, % of GDP | Total, % of GDP | Months |",
  "|---|---|--:|--:|--:|--:|--:|--:|",
  sprintf("| %s | %s | %.2f | %s | %s | %s | **%s** | %d |",
          t2$name, format(t2$peak_d, "%b %Y"), t2$draw_usd,
          mn(t2$pct_gdp, 2, pct = TRUE, sign = FALSE),
          ifelse(is.na(t2$avg_rate), "no series", sprintf("%.2f%%", t2$avg_rate)),
          ifelse(is.na(t2$carry_pct), "not priceable", mn(t2$carry_pct, 2, pct = TRUE, sign = FALSE)),
          mn(t2$total, 2, pct = TRUE, sign = FALSE), t2$months),
  sprintf("| **Corridor total** | | **%.2f** | | | | | |", sum(t2$draw_usd)),
  "",
  sprintf("Table 2. The cost of absorption, measured from each economy's own peak in net domestic assets to %s, the last month all three report. Net domestic assets are the monetary base less net foreign assets; local currency is converted at the rate implied by the central bank's claims on non-residents against its reported reserves, which keeps the calculation within one source. The carry cost is the reserve increment over the February 2022 level at the spread between the domestic money market rate and a %.0f percent foreign yield, integrated monthly. Kazakhstan has no usable money market series, so its total is the drawdown alone and understates. The Kyrgyz Republic cannot enter this window: its central bank survey ends %s, before the Georgian drawdown begins. Measured on its own truncated window it gives %s of GDP ($%.2f bn), which is a lower bound.^[Source: IMF Central Bank Survey (MFS_CBS), IRFCL and International Financial Statistics.]",
          format(COMMON_END, "%B %Y"), 100 * FOREIGN, format(KGZ_END, "%B %Y"),
          mn(kgz$pct_gdp, 2, pct = TRUE, sign = FALSE), kgz$draw_usd))

writeLines(tbl2, "outputs/tbl_2_cost.md")

#### Table 3 - the inversion
IND <- c(growth = "NGDP_RPCH", fiscal = "GGXCNL_NGDP", debt = "GGXWDG_NGDP")
weo <- bind_rows(lapply(names(IND), function(n)
  readRDS(sprintf("cache/10_weo_%s.rds", IND[n])) |> mutate(series = n)))

delta <- weo |> filter(year %in% c(PRE, POST)) |>
  mutate(period = if_else(year %in% PRE, "pre", "post")) |>
  group_by(iso3, series, period) |>
  summarise(v = mean(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = period, values_from = v) |>
  filter(!is.na(pre), !is.na(post)) |> mutate(d = post - pre) |>
  select(iso3, series, d) |> pivot_wider(names_from = series, values_from = d)

# The correlation quoted in the text, on the Table 2 window. Not plotted: on
# axes at n = 4 it reads as though absorption were driving growth.
r_cost <- bind_rows(select(t2, iso3, pct_gdp), select(kgz, iso3, pct_gdp)) |>
  inner_join(select(delta, iso3, growth), by = "iso3")
cat(sprintf("Absorption against growth, n = %d: r = %.3f\n",
            nrow(r_cost), cor(r_cost$pct_gdp, r_cost$growth)))

# tolerances, so rounding noise cannot satisfy the rule
inv <- function(g, f, d) g > 0 & f > -1 & d < 2

grp <- cls |>
  mutate(
    grp = case_when(iso3 %in% names(CORR)  ~ "corridor",
                    group == "nonaligned"  ~ "nonaligned",
                    group == "sanctioner"  ~ "sanctioner",
                    TRUE ~ NA_character_)
  ) |>
  filter(!is.na(grp), !iso3 %in% c("UKR", "RUS", "BLR")) |>
  select(iso3, grp) |> inner_join(delta, by = "iso3") |>
  mutate(hit = inv(growth, fiscal, debt))

corr <- grp |> filter(grp == "corridor") |> arrange(match(iso3, names(CORR)))
ctl  <- grp |> filter(grp != "corridor")
ctl_sum <- ctl |> group_by(grp) |>
  summarise(
    n = n(), growth = mean(growth, na.rm = TRUE),
    fiscal = mean(fiscal, na.rm = TRUE), debt = mean(debt, na.rm = TRUE),
    hits = sum(hit), .groups = "drop"
  )

tt <- function(g) {
  x <- corr$growth; y <- ctl$growth[ctl$grp == g]
  t.test(x, y)
}
t_na <- tt("nonaligned"); t_sa <- tt("sanctioner")

base_rate <- 100 * sum(ctl$hit) / nrow(ctl)
corr_rate <- 100 * sum(corr$hit) / nrow(corr)

lab <- c(nonaligned = "Non-aligned, outside the corridor", sanctioner = "Sanctioning economies")

tbl3 <- c(
  "| | Real GDP growth | Fiscal balance | Gross public debt | Inversion |",
  "|---|--:|--:|--:|:-:|",
  sprintf("| %s | %s | %s | %s | %s |", CORR[corr$iso3],
          mn(corr$growth), mn(corr$fiscal), mn(corr$debt),
          ifelse(corr$hit, "yes", "**no**")),
  sprintf("| **Corridor mean** (n = %d) | **%s** | **%s** | **%s** | **%.0f%%** |",
          nrow(corr), mn(mean(corr$growth)), mn(mean(corr$fiscal)),
          mn(mean(corr$debt)), corr_rate),
  sprintf("| %s (n = %d) | %s | %s | %s | %.0f%% |", lab[ctl_sum$grp], ctl_sum$n,
          mn(ctl_sum$growth), mn(ctl_sum$fiscal), mn(ctl_sum$debt),
          100 * ctl_sum$hits / ctl_sum$n),
  "",
  sprintf("Difference in the growth change, corridor against the two control groups: **%s points** (t = %.2f, p = %.3f) and **%s points** (t = %.2f, p = %.3f).",
          mn(mean(corr$growth) - ctl_sum$growth[ctl_sum$grp == "nonaligned"]),
          t_na$statistic, t_na$p.value,
          mn(mean(corr$growth) - ctl_sum$growth[ctl_sum$grp == "sanctioner"]),
          t_sa$statistic, t_sa$p.value),
  "",
  sprintf("Table 3. The inversion. Each cell is the change from the %d–%d mean to the %d–%d mean, in percentage points. The %d–%d baseline is used rather than the years immediately before the wave because those contain the pandemic contraction, against which any later reading is a rebound; on a 2019–21 baseline the growth change is overstated by about two points in each corridor economy. An economy records the inversion when growth rises while the fiscal balance does not fall by more than one point and debt does not rise by more than two. Among the %d control economies the rate is **%.0f percent**; among the four corridor economies it is **%.0f percent**, a lift of **%.1f times**. Ukraine, Russia and Belarus are excluded as direct parties.^[Source: IMF World Economic Outlook, indicators NGDP_RPCH for real GDP growth, GGXCNL_NGDP for the fiscal balance and GGXWDG_NGDP for gross public debt.]",
          min(PRE), max(PRE), min(POST), max(POST), min(PRE), max(PRE),
          nrow(ctl), base_rate, corr_rate, corr_rate / base_rate))

writeLines(tbl3, "outputs/tbl_3_inversion.md")

#### Table 4 - the 2014 control episode and the pre-trend
g08 <- readRDS("cache/08_gdp_growth_weo.rds")
PS  <- c("ARM","AZE","BLR","EST","GEO","KAZ","KGZ","LVA","LTU","MDA","RUS","TJK","TKM","UZB")

did <- function(pre, post) {
  g08 |> filter(year >= pre[1], year <= post[2]) |>
    mutate(per = case_when(year >= pre[1] & year <= pre[2] ~ "pre",
                           year >= post[1] & year <= post[2] ~ "post",
                           TRUE ~ NA_character_)) |>
    filter(!is.na(per)) |> group_by(iso3, per) |>
    summarise(m = mean(value, na.rm = TRUE), n = n(), .groups = "drop") |>
    pivot_wider(names_from = per, values_from = c(m, n)) |>
    filter(!is.na(m_pre), !is.na(m_post), n_pre >= 3, n_post >= 2) |>
    mutate(did = m_post - m_pre) |> inner_join(cls, by = "iso3")
}

p14 <- did(c(2010, 2013), c(2014, 2016)) |> filter(iso3 %in% PS)
p22 <- did(c(2015, 2019), c(2022, 2025)) |> filter(iso3 %in% PS, iso3 != "UKR")
s14 <- p14 |> group_by(group) |> summarise(n = n(), d14 = mean(did), .groups = "drop")
s22 <- p22 |> group_by(group) |> summarise(n = n(), d22 = mean(did), .groups = "drop")
cmp <- full_join(s14, s22, by = "group", suffix = c("_14", "_22")) |>
  filter(group %in% c("nonaligned", "sanctioner", "target")) |>
  mutate(
    label = c(nonaligned = "Non-aligned", sanctioner = "Sanctioning",
              target = "Target")[group]
  )

gap14 <- t.test(p14$did[p14$group == "nonaligned"], p14$did[p14$group == "sanctioner"])

# Were the groups already separating before Feb 2022? Post-Soviet only,
# matching the control episode above. Dropping that restriction gives -0.170
# (p = 0.374), still not significant but a different number, and the two must
# not disagree.
pt <- g08 |> filter(year %in% 2015:2021) |> inner_join(cls, by = "iso3") |>
  filter(iso3 %in% PS, group %in% c("nonaligned", "sanctioner")) |>
  group_by(year, group) |> summarise(m = mean(value, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = group, values_from = m) |>
  mutate(gap = nonaligned - sanctioner)
fit <- summary(lm(gap ~ year, data = pt))

tbl4 <- c(
  "| Group | n | 2014 sanctions (2010–13 to 2014–16) | 2022 sanctions (2015–19 to 2022–25) |",
  "|---|--:|--:|--:|",
  sprintf("| %s | %d | %s pp | %s pp |", cmp$label, cmp$n_22, mn(cmp$d14), mn(cmp$d22)),
  "",
  sprintf("Gap, non-aligned against sanctioning: **%s points in 2014** (p = %.3f), against **%s points in 2022**. The sign reverses.",
          mn(mean(p14$did[p14$group == "nonaligned"]) - mean(p14$did[p14$group == "sanctioner"])),
          gap14$p.value,
          mn(mean(p22$did[p22$group == "nonaligned"]) - mean(p22$did[p22$group == "sanctioner"]))),
  "",
  sprintf("Pre-trend in the same gap, %d–%d: **%s points a year** (p = %.3f). The groups were not already diverging.",
          min(pt$year), max(pt$year), mn(fit$coefficients["year", "Estimate"], 3),
          fit$coefficients["year", "Pr(>|t|)"]),
  "",
  "Table 4. Two checks on the objection that non-aligned economies were selected on an expected gain. The 2014 Crimea sanctions are the control episode: the same states, the same alignment, an earlier coercive shock directed at the same origin economy, and the receiving infrastructure not yet in place. If non-alignment were a standing growth advantage the two columns would agree in sign, and they do not. The pre-trend test asks whether the two groups were already separating in the years before February 2022. Target is Russia and Belarus. Post-Soviet states only, Ukraine excluded as a direct party.^[Source: IMF World Economic Outlook, indicator NGDP_RPCH for real GDP growth.]")

writeLines(tbl4, "outputs/tbl_4_endogeneity.md")
cat("Wrote: outputs/tbl_2_cost.md, tbl_3_inversion.md, tbl_4_endogeneity.md\n")
