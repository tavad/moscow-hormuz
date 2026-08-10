# Figure 7. CBA daily accounts: repo provision against NIR momentum.

suppressPackageStartupMessages({
  library(readxl)
  library(httr)
  library(lubridate)
  library(tidyr)
  library(readr)
})
source("R/pub_theme.R")

DATE_FROM  <- as.Date("2025-07-01")
DATE_TO    <- as.Date("2026-06-30")
CACHE_FILE <- "cache/pub_04_cba_accounts.rds"
CACHE_AGE_HOURS <- 24
dir.create("cache", showWarnings = FALSE)

CBA_URL <- paste0(
  "https://www.cba.am/en/statistics/",
  "analytical-accounts-of-the-cba-daily/48/export-filtered"
)
HEADERS <- c(
  "User-Agent" = paste0(
    "Mozilla/5.0 (X11; Linux x86_64) ",
    "AppleWebKit/537.36 (KHTML, like Gecko) ",
    "Chrome/123.0.0.0 Safari/537.36"
  )
)

COL_NAMES <- c(
  "date", "NIR", "NDA", "gov_account", "banks_net",
  "repo_total", "repo_main", "repo_long", "repo_fine", "repo_lombard",
  "fx_swap_attract", "deposits", "deposit_auctions", "reverse_repo",
  "fx_swap_alloc", "securities_issued", "other_net",
  "monetary_base", "currency_outside_cba", "corr_dram",
  "corr_fx", "other_banks_dram", "other_banks_fx",
  "other_residents", "other_dram", "other_fx"
)

fetch_cba_accounts <- function(date_from, date_to) {
  tmp <- tempfile(fileext = ".xlsx")
  resp <- GET(
    CBA_URL,
    query = list(
      date_from = format(date_from, "%Y-%m-%d"),
      date_to   = format(date_to,   "%Y-%m-%d"),
      period    = "1",
      calc_type = "1",
      format    = "xlsx"
    ),
    add_headers(.headers = HEADERS),
    timeout(60)
  )
  stop_for_status(resp)
  writeBin(content(resp, "raw"), tmp)

  raw <- read_excel(tmp, sheet = 1, col_names = FALSE)
  data_rows <- slice(raw, -(1:2))
  if (ncol(data_rows) < length(COL_NAMES)) {
    for (i in (ncol(data_rows) + 1):length(COL_NAMES)) {
      data_rows[[paste0("pad", i)]] <- NA_character_
    }
  }
  data_rows |>
    set_names(COL_NAMES) |>
    mutate(
      date = suppressWarnings(as.Date(date)),
      across(-date, ~suppressWarnings(as.numeric(.)))
    ) |>
    filter(!is.na(date)) |>
    arrange(date)
}

cache_valid <- function(path, max_age_hours) {
  file.exists(path) &&
    difftime(Sys.time(), file.mtime(path), units = "hours") < max_age_hours
}

if (cache_valid(CACHE_FILE, CACHE_AGE_HOURS)) {
  cat(sprintf("Using cached CBA accounts (%s)\n", CACHE_FILE))
  accounts <- readRDS(CACHE_FILE)
} else {
  cat(sprintf("Fetching CBA analytical accounts %s - %s ...\n", DATE_FROM, DATE_TO))
  accounts <- fetch_cba_accounts(DATE_FROM, DATE_TO)
  saveRDS(accounts, CACHE_FILE)
}
cat(sprintf("Rows: %d | %s to %s\n",
            nrow(accounts), min(accounts$date), max(accounts$date)))

# 2008- history, so the lookback is defined on day one of the window
nir_long <- read_csv("data/cba_nir_history.csv", show_col_types = FALSE) |>
  transmute(date = as.Date(date), NIR = nir_t_amd) |>
  arrange(date) |> distinct(date, .keep_all = TRUE)

# CALENDAR 90 days, not 90 observations: lag(NIR, 90) on business-day data is
# ~126 calendar days, and the pre-2020 history is weekly.
i90 <- findInterval(nir_long$date - 90, nir_long$date)
nir_long$nir_roc <- ifelse(i90 > 0,
  100 * (nir_long$NIR - nir_long$NIR[pmax(i90, 1)]) / nir_long$NIR[pmax(i90, 1)], NA_real_)

ind <- nir_long |>
  select(date, nir_roc) |>
  right_join(accounts |> arrange(date), by = "date") |>
  arrange(date) |>
  filter(date >= DATE_FROM, date <= DATE_TO) |>
  transmute(date, repo_bn = repo_total / 1000, nir_roc) |>
  filter(!is.na(repo_bn)) |>
  # stocks, so carry across the 113 weekend and holiday dates CBA skips,
  # otherwise geom_col leaves white gaps
  complete(date = seq(min(date), max(date), by = "day")) |>
  arrange(date) |>
  fill(repo_bn, nir_roc, .direction = "down")

hormuz_date <- as.Date("2026-02-28")
gdp_date    <- as.Date("2026-04-17")

# 25 bn per pp, so gridlines land round on both scales (250 <-> 10%)
SCALE <- 25
Y_MAX <- 1000
y_top <- Y_MAX

EV_COLS <- c(hormuz = "grey35", gdp = unname(OI["green"]))
event_lab <- function(x, y, label, color) {
  annotate("label", x = x, y = y, label = label, size = 2.5, color = color,
           fill = "white", label.padding = unit(0.22, "lines"),
           fontface = "bold", hjust = 0, lineheight = 0.98)
}

#### Figure 7
p14 <- ind |>
  ggplot(aes(date)) +
  annotate(
    "rect", xmin = hormuz_date, xmax = max(ind$date),
    ymin = -Inf, ymax = Inf, fill = "grey55", alpha = 0.10
  ) +
  geom_vline(
    xintercept = as.numeric(c(hormuz_date, gdp_date)),
    linetype = "dashed", linewidth = 0.4,
    color = unname(EV_COLS[c("hormuz","gdp")])
  ) +
  geom_col(aes(y = repo_bn), fill = "grey70", width = 1) +
  geom_line(aes(y = nir_roc * SCALE), color = unname(OI["vermillion"]), linewidth = 0.9) +
  event_lab(
    as.Date("2025-07-10"), y_top * 0.30,
    "Repo provision to banks\n(bars, left axis)", "grey30"
  ) +
  event_lab(
    as.Date("2025-10-05"), y_top * 0.97,
    "Reserve momentum: NIR 90-day\nrate of change (line, right axis)",
    unname(OI["vermillion"])
  ) +
  event_lab(hormuz_date + 4, y_top * 0.62, "End-Feb: closure\nof the strait", EV_COLS["hormuz"]) +
  event_lab(
    gdp_date + 4,    y_top * 0.40,
    "17 Apr: 2025 GDP growth 7.2%\n(forecasts: 4.5-5.2%)", EV_COLS["gdp"]
  ) +
  scale_x_date(
    date_breaks = "2 months", date_labels = "%b %Y",
    expand = expansion(mult = c(0.01, 0.05))
  ) +
  scale_y_continuous(
    name = "Repo provision to banks, AMD bn",
    labels = label_number(big.mark = ","),
    limits = c(0, Y_MAX), breaks = seq(0, Y_MAX, 250), expand = expansion(mult = c(0, 0.02)),
    sec.axis = sec_axis(~ . / SCALE, name = "NIR, 90-day rate of change (%)",
                        breaks = seq(0, Y_MAX / SCALE, 10),
                        labels = function(x) paste0(x, "%"))
  ) +
  labs(
    x = NULL,
    caption = pub_note(
      "Central Bank of Armenia, analytical accounts of the CBA (daily), cba.am",
      note = paste0("Daily stock of the central bank's repo provision to banks, ",
                    "against the 90-day rate of change in net international reserves."))
  )

save_pub(p14, "fig07_armenia_cba_timeline.png", w = 7.5, h = 4.4)
