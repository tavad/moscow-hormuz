# Figures 5 and 6. Buffer drawdown and the inversion, on pub_08's caches.

source("R/pub_theme.R")
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr)})

CORR <- c(ARM = "Armenia", GEO = "Georgia", KAZ = "Kazakhstan", KGZ = "Kyrgyz Republic")
PRE  <- 2015:2019
POST <- 2022:2025
WAVE_START <- as.Date("2022-02-01")

cbs <- readRDS("cache/09_mfs_cbs.rds")
fx  <- readRDS("cache/02_imf_fx_total.rds") |> transmute(iso3 = COUNTRY, date, res_usd = value)
gdp <- readRDS("cache/02_imf_gdp.rds")
cls <- read_csv("data/sanctions_alignment.csv", show_col_types = FALSE)

nda <- cbs |>
  filter(indicator %in% c("S121_L_MB_CBS", "S121_N_NFRA_CBS", "S121_A_ACO_NRES_CBS")) |>
  pivot_wider(names_from = indicator, values_from = value) |>
  rename(mb = S121_L_MB_CBS, nfa = S121_N_NFRA_CBS, cnr = S121_A_ACO_NRES_CBS) |>
  mutate(nda = mb - nfa) |>
  inner_join(fx, by = c("iso3", "date")) |>
  filter(!is.na(nda), !is.na(cnr), res_usd > 0) |>
  # implied rate, so no external FX series enters the calculation
  mutate(implied_fx = cnr / res_usd)

cost <- nda |> filter(iso3 %in% names(CORR), date >= WAVE_START) |>
  group_by(iso3) |> arrange(date) |>
  summarise(peak = max(nda), peak_d = date[which.max(nda)], last_nda = last(nda),
            fx_end = last(implied_fx), .groups = "drop") |>
  left_join(gdp, by = "iso3") |>
  mutate(cost_pct = 100 * ((peak - last_nda) / fx_end / 1e9) / gdp_b)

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

ctl <- cls |>
  mutate(grp = case_when(iso3 %in% names(CORR) ~ "corridor",
                         group == "nonaligned" ~ "Non-aligned, non-corridor",
                         group == "sanctioner" ~ "Sanctioning economies",
                         TRUE ~ NA_character_)) |>
  filter(!is.na(grp), !iso3 %in% c("UKR", "RUS", "BLR")) |>
  select(iso3, grp) |> inner_join(delta, by = "iso3")

ctl_means <- ctl |> filter(grp != "corridor") |> group_by(grp) |>
  summarise(growth = mean(growth, na.rm = TRUE), n = n(), .groups = "drop")

N_NONALIGNED <- ctl_means$n[ctl_means$grp == "Non-aligned, non-corridor"]
N_SANCTIONER <- ctl_means$n[ctl_means$grp == "Sanctioning economies"]

#### Figure 5
# Share of the monetary base, NOT indexed to each peak: NDA crosses zero in
# GEO and KGZ, and dividing a sign-changing quantity by its maximum is
# meaningless.
d7b <- nda |> filter(iso3 %in% names(CORR), date >= as.Date("2021-06-01"), mb > 0) |>
  arrange(date) |> mutate(idx = 100 * nda / mb, name = CORR[iso3])
ends <- d7b |> group_by(name) |> slice_max(date, n = 1) |> ungroup()

p7b <- d7b |>
  ggplot(aes(date, idx, colour = name)) +
  annotate(
    "rect", xmin = WAVE_START, xmax = max(d7b$date), ymin = -Inf, ymax = Inf,
    fill = "grey60", alpha = 0.08
  ) +
  geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.4) +
  geom_line(linewidth = 0.85) +
  ggrepel::geom_text_repel(
    data = ends, aes(label = name), hjust = 0, size = 3,
    direction = "y", nudge_x = 40, seed = 2,
    segment.colour = "grey70", min.segment.length = 0
  ) +
  scale_colour_manual(
    values = unname(OI[c("vermillion", "blue", "green", "purple")]),
    guide = "none"
  ) +
  scale_x_date(
    date_breaks = "1 year", date_labels = "%Y",
    expand = expansion(mult = c(0.02, 0.16))
  ) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    x = NULL, y = "Net domestic assets,\npercent of the monetary base",
    caption = pub_note(
      "IMF Central Bank Survey (MFS_CBS)",
      note = paste0("Net domestic assets are the monetary base less net foreign ",
                    "assets. The line falls as a central bank uses up the room it ",
                    "has to sterilise; below zero, foreign assets exceed the ",
                    "monetary base. Shading marks February 2022 onward. The ",
                    "Kyrgyz series ends in February 2025."))
  )
save_pub(p7b, "fig05_buffer_drawdown.png", w = 6.4, h = 4.2)

#### Figure 6 - the inversion
d7c <- cost |> inner_join(delta, by = "iso3") |> mutate(name = CORR[iso3]) |>
  transmute(
    name,
    `Central bank buffer\n(% of GDP)` = -cost_pct,
    `GDP growth\n(pp)` = growth,
    `Fiscal balance\n(pp of GDP)` = fiscal,
    `Gross debt\n(pp of GDP, sign flipped)` = -debt
  ) |>
  pivot_longer(-name, names_to = "measure", values_to = "value") |>
  mutate(
    measure = factor(measure, levels = c(
    "Central bank buffer\n(% of GDP)", "GDP growth\n(pp)",
    "Fiscal balance\n(pp of GDP)", "Gross debt\n(pp of GDP, sign flipped)")),
    side = if_else(value < 0, "cost", "recorded as strength")
  )

# growth panel only: no control economy absorbed a wave, so none has a
# drawdown. staggered, the two means are 1.4 pp apart and the labels collide
GROWTH_PANEL <- "GDP growth\n(pp)"
ctl_marks <- ctl_means |>
  mutate(
    measure = factor(GROWTH_PANEL, levels = levels(d7c$measure)),
    lab = c("Non-aligned, non-corridor", "Sanctioning economies")[
      match(grp, c("Non-aligned, non-corridor", "Sanctioning economies"))],
    ypos = c(4.72, 5.30)[
      match(grp, c("Non-aligned, non-corridor", "Sanctioning economies"))]
  )

p7c <- d7c |>
  ggplot(aes(value, name, fill = side)) +
  geom_col(width = 0.62) +
  geom_vline(xintercept = 0, colour = "grey25", linewidth = 0.4) +
  geom_vline(
    data = ctl_marks, aes(xintercept = growth),
    linetype = "dashed", colour = "grey40", linewidth = 0.4,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = ctl_marks, aes(x = growth, y = ypos, label = lab),
    hjust = -0.06, vjust = 0.5, size = 2.25, colour = "grey30",
    inherit.aes = FALSE
  ) +
  facet_wrap(~measure, nrow = 1, scales = "free_x") +
  coord_cartesian(clip = "off") +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.7))) +
  scale_fill_manual(
    values = c(cost = unname(OI["vermillion"]),
               `recorded as strength` = unname(OI["blue"]))
  ) +
  labs(
    x = NULL, y = NULL,
    caption = pub_note(
      "Buffer: IMF Central Bank Survey. Growth, fiscal balance and debt: IMF WEO",
      note = paste0("The buffer bar is net domestic assets drawn down from their ",
                    "peak; the other three compare the 2015–19 mean with the ",
                    "2022–25 mean. Dashed lines in the growth panel mark control ",
                    "group means over the same years: ", N_NONALIGNED,
                    " non-aligned economies outside the corridor and ",
                    N_SANCTIONER, " sanctioning economies. The debt panel ",
                    "reverses the sign, so that a bar to the right is a ",
                    "favourable movement throughout. The Kyrgyz buffer is a ",
                    "lower bound, its series ending in February 2025."))
  )
save_pub(p7c, "fig06_inversion.png", w = 7.6, h = 3.4)
