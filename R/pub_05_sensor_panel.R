# Table 1, the corridor sensor panel. One row per economy and wave.

suppressPackageStartupMessages({
  library(tidyverse)
})

CACHE <- "cache"
dir.create("outputs", showWarnings = FALSE)

FEB22 <- as.Date("2022-02-01")

# as pub_02: rows are read to each economy's own last observation
DATA_CUT <- as.Date("2026-06-30")

fx_total <- readRDS(file.path(CACHE, "02_imf_fx_total.rds")) |>
  transmute(iso3 = COUNTRY, date, total = value)
gold_usd <- readRDS(file.path(CACHE, "02_imf_gold_usd.rds")) |>
  transmute(iso3 = COUNTRY, date, gold = value)
rate_raw <- readRDS(file.path(CACHE, "02_imf_rate.rds")) |>
  transmute(iso3 = COUNTRY, date, rate = value) |>
  filter(!is.na(rate), date <= DATA_CUT)
gdp_tbl  <- readRDS(file.path(CACHE, "02_imf_gdp.rds"))

fx <- fx_total |>
  left_join(gold_usd, by = c("iso3", "date")) |>
  mutate(fx_bn = (total - coalesce(gold, 0)) / 1e9) |>
  filter(!is.na(fx_bn), fx_bn > 0, date <= DATA_CUT) |>
  select(iso3, date, fx_bn) |>
  arrange(iso3, date)

latest_date <- max(fx$date)

val_at <- function(df, iso, on) {
  v <- df |> filter(iso3 == iso, date <= on)
  if (nrow(v) == 0) return(NA_real_)
  v |> slice_max(date, n = 1) |> pull(fx_bn)
}

# MDA and JPN money market series stop in 2017. Unguarded, the last-obs lookup
# returns that stale value at BOTH endpoints: a change of exactly 0.0 reading
# as "rate flat" where there is no series at all.
MAX_RATE_LAG <- 183L

rate_at <- function(iso, on) {
  v <- rate_raw |> filter(iso3 == iso, date <= on)
  if (nrow(v) == 0) return(NA_real_)
  v <- v |> slice_max(date, n = 1)
  if (as.integer(on - v$date[1]) > MAX_RATE_LAG) return(NA_real_)
  v |> pull(rate)
}

onset_month <- function(iso, start, end) {
  s <- fx |> filter(iso3 == iso, date >= start, date <= end) |> arrange(date)
  if (nrow(s) < 2) return(NA_character_)
  base <- val_at(fx, iso, start)
  if (is.na(base) || base <= 0) return(NA_character_)
  s <- s |> mutate(idx = fx_bn / base * 100)
  for (i in seq_len(nrow(s))) {
    if (s$idx[i] >= 105 && min(s$idx[i:nrow(s)]) >= 102) {
      return(format(s$date[i], "%b %Y"))
    }
  }
  NA_character_
}

russ_start <- as.Date("2022-02-01"); russ_end <- as.Date("2022-12-01")
iran_start <- as.Date("2025-10-01"); iran_end <- latest_date

spec <- tribble(
  ~iso3, ~name,             ~wave,     ~start,     ~end,     ~role,
  "ARM", "Armenia",         "Russian", russ_start, russ_end, "sensor",
  "GEO", "Georgia",         "Russian", russ_start, russ_end, "sensor",
  "MDA", "Moldova",         "Russian", russ_start, russ_end, "sensor",
  "KGZ", "Kyrgyz Republic", "Russian", russ_start, russ_end, "sensor",
  "KAZ", "Kazakhstan",      "Russian", russ_start, russ_end, "border",
  "ARM", "Armenia",         "Iranian", iran_start, iran_end, "sensor",
  "JOR", "Jordan",          "Iranian", iran_start, iran_end, "sensor",
  "JPN", "Japan",           "Russian", russ_start, russ_end, "large",
  "IND", "India",           "Russian", russ_start, russ_end, "large",
)

last_obs <- fx |> group_by(iso3) |> summarise(last = max(date), .groups = "drop")

panel <- spec |>
  rowwise() |>
  mutate(
    onset      = onset_month(iso3, start, end),
    fx_start   = val_at(fx, iso3, start),
    fx_end     = val_at(fx, iso3, end),
    wave_chg   = (fx_end - fx_start) / fx_start * 100,
    fx_feb22   = val_at(fx, iso3, FEB22),
    own_last   = last_obs$last[match(iso3, last_obs$iso3)],
    fx_latest  = val_at(fx, iso3, own_last),
    gdp_b      = gdp_tbl$gdp_b[match(iso3, gdp_tbl$iso3)],
    cum_gdp    = (fx_latest - fx_feb22) / gdp_b * 100,
    rate_chg   = rate_at(iso3, end) - rate_at(iso3, start),
    lead       = case_when(
      role == "large"                    ~ "—",
      iso3 == "ARM" & wave == "Iranian"  ~ "1 quarter, to the GDP release",
      iso3 == "ARM" & wave == "Russian"  ~ "weeks to quarters, not dated",
      TRUE                               ~ "monthly data only"
    ),
  ) |>
  ungroup() |>
  mutate(
    reading = case_when(
      role == "large"                    ~ "no corridor divergence",
      # KGZ absorbed into bullion: ounces +255%, foreign exchange -10%, so
      # every other cell in this row reads as an economy that did nothing
      iso3 == "KGZ"                      ~ "absorbing into gold; foreign exchange flat",
      role == "border"                   ~ "absorbing; small share of GDP",
      is.na(rate_chg)                    ~ "absorbing; no rate series",
      rate_chg > 0.75                    ~ "absorbing; rate rise tracks the global cycle",
      TRUE                               ~ "absorbing; rate flat"
    )
  )

fmt <- function(x, digits = 1, pct = FALSE, sign = FALSE) {
  body <- formatC(abs(x), format = "f", digits = digits)
  pre  <- ifelse(x < 0, "−", ifelse(x > 0 & sign, "+", ""))
  ifelse(is.na(x), "n/a", paste0(pre, body, if (pct) "%" else ""))
}

md <- panel |>
  filter(role != "large") |>
  mutate(
    econ = sprintf("%s (%s)", name, recode(role, sensor = "sensor", border = "border")),
    onset_c = coalesce(onset, "—"),
    c_wave  = fmt(wave_chg, 0, pct = TRUE, sign = TRUE),
    # reporters lag each other a month or two anyway; stamping every row
    # buries the one that matters
    c_gdp   = paste0(fmt(cum_gdp, 1, sign = TRUE),
                     ifelse(as.integer(latest_date - own_last) > 180L,
                            sprintf(" (to %s)", format(own_last, "%b %Y")), "")),
    c_rate  = fmt(rate_chg, 1, sign = TRUE),
  ) |>
  transmute(
    row = sprintf("| %s | %s | %s | %s | %s | %s | %s | %s |",
                  econ, wave, onset_c, c_wave, c_gdp, c_rate, lead, reading)
  )

comp <- panel |>
  filter(role == "large") |>
  mutate(
    row = sprintf(
      "| %s (large economy) | %s | %s | %s | %s | %s | %s | %s |",
      name, wave, coalesce(onset, "—"),
      fmt(wave_chg, 0, pct = TRUE, sign = TRUE),
      fmt(cum_gdp, 1, sign = TRUE),
      fmt(rate_chg, 1, sign = TRUE), lead, reading
    )
  ) |>
  pull(row)

header <- c(
  "| Economy | Wave | Start of reserve divergence | Reserve change over the wave | Cumulative since Feb 2022 (% of GDP) | Money-market rate change (pp) | Lead over statistical confirmation | Reading |",
  "|---|---|---|---|---|---|---|---|"
)

writeLines(c(header, md$row, comp), file.path("outputs", "tbl_sensor_panel.md"))
cat(sprintf("Wrote: outputs/tbl_sensor_panel.md (%d corridor rows + %d large economies)\n",
            nrow(md), length(comp)))
