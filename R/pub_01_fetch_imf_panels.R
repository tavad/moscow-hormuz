# MFS_CBS and the WEO indicators that pub_07 and pub_08 read. Run first.
suppressPackageStartupMessages({
  library(httr); library(jsonlite); library(dplyr); library(tibble)
})

dir.create("cache", showWarnings = FALSE)
TTL_H <- 168

`%||%` <- function(a, b) if (is.null(a)) b else a

#### Central Bank Survey (MFS_CBS) -> cache/09_mfs_cbs.rds
SDMX      <- "https://api.imf.org/external/sdmx/2.1"
CBS_CACHE <- "cache/09_mfs_cbs.rds"
COUNTRIES <- c("ARM","GEO","KAZ","KGZ","UZB","AZE","MDA","SRB","JOR","TUR","MNG","ALB","MKD")
START     <- "2015-01"

parse_cbs <- function(j) {
  ds <- j$dataSets[[1]]$series
  if (!length(ds)) return(NULL)
  dims <- j$structure$dimensions$series
  dim_vals <- lapply(dims, function(d) vapply(d$values, function(v) v$id, character(1)))
  names(dim_vals) <- vapply(dims, function(d) d$id, character(1))
  tvals <- vapply(j$structure$dimensions$observation[[1]]$values, function(v) v$id, character(1))

  bind_rows(lapply(names(ds), function(k) {
    idx <- as.integer(strsplit(k, ":")[[1]]) + 1L
    obs <- ds[[k]]$observations
    if (!length(obs)) return(NULL)
    tibble(
      iso3      = dim_vals[["COUNTRY"]][idx[1]],
      indicator = dim_vals[["INDICATOR"]][idx[2]],
      time      = tvals[as.integer(names(obs)) + 1L],
      value     = suppressWarnings(as.numeric(vapply(obs, function(o) o[[1]] %||% NA_character_, character(1))))
    )
  }))
}

if (file.exists(CBS_CACHE) &&
    difftime(Sys.time(), file.mtime(CBS_CACHE), units = "hours") < TTL_H) {
  cat(sprintf("Using cached Central Bank Survey (%s)\n", CBS_CACHE))
} else {
  cat("Fetching IMF Central Bank Survey (MFS_CBS)...\n")
  out <- list()
  for (c3 in COUNTRIES) {
    # no Accept header: sdmx.data+json returns XML, bare returns JSON
    u <- sprintf("%s/data/MFS_CBS/%s...M?startPeriod=%s", SDMX, c3, START)
    r <- try(GET(u, timeout(120)), silent = TRUE)
    if (inherits(r, "try-error") || status_code(r) != 200) next
    j <- try(fromJSON(content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE),
             silent = TRUE)
    if (inherits(j, "try-error")) next
    p <- parse_cbs(j)
    if (is.null(p) || !nrow(p)) next
    out[[c3]] <- p
    Sys.sleep(1.5)
  }
  cbs <- bind_rows(out) |>
    mutate(date = as.Date(paste0(sub("M", "", time), "-01"))) |>
    filter(!is.na(value)) |> select(iso3, indicator, date, value)
  saveRDS(cbs, CBS_CACHE)
  cat(sprintf("Saved: %s (%d obs, %d economies)\n",
              CBS_CACHE, nrow(cbs), n_distinct(cbs$iso3)))
}

#### World Economic Outlook indicators -> cache/10_weo_*.rds
imf_datamapper <- function(ind) {
  f <- sprintf("cache/10_weo_%s.rds", ind)
  if (file.exists(f) && difftime(Sys.time(), file.mtime(f), units = "hours") < TTL_H) {
    cat(sprintf("Using cached WEO %s\n", ind))
    return(readRDS(f))
  }
  cat(sprintf("Fetching IMF WEO %s...\n", ind))
  r <- GET(paste0("https://www.imf.org/external/datamapper/api/v1/", ind), timeout(180))
  stopifnot(status_code(r) == 200)
  v <- fromJSON(content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE)$values[[ind]]
  d <- bind_rows(lapply(names(v), function(k) {
    x <- v[[k]]; x <- x[!vapply(x, is.null, logical(1))]
    if (!length(x)) return(NULL)
    tibble(iso3 = k, year = as.integer(names(x)), value = as.numeric(unlist(x)))
  }))
  saveRDS(d, f); Sys.sleep(2); d
}

growth <- imf_datamapper("NGDP_RPCH")
invisible(imf_datamapper("GGXCNL_NGDP"))
invisible(imf_datamapper("GGXWDG_NGDP"))

# same series under two names; pub_08 looks for its own
saveRDS(growth, "cache/08_gdp_growth_weo.rds")
cat("Saved: cache/08_gdp_growth_weo.rds\n")
