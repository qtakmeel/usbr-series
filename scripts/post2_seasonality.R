# post2_seasonality.R -- Post 2 (Wed Dec 9): "Seasonality I"
# (1) The annual snowmelt pulse at a major dam, charted
# (2) How pulse timing shifts across sites (latitude gradient; the dataset
#     carries coordinates but no elevation)
# (3) Snow-driven vs rain-driven sites, and how to tell them apart
# Inputs: usbr_nov26.csv, post1_item_map.csv, usbr-data.json
# Outputs: post2_results.txt, post2_site_timing.csv, post2_climatology.csv,
#          post2_candidates.csv, post2_series_years.csv

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

setwd("C:/Users/qanit/Documents/R Programming/doi-data")

con <- file("post2_results.txt", open = "wt")
sink(con, split = TRUE)
on.exit({ sink(); close(con) }, add = TRUE)

cat("=== POST 2 SEASONALITY ANALYSIS ===\n")
cat("run started:", format(Sys.time()), "\n\n")

## ---- 0. Setup -------------------------------------------------------------
# Flow-like parameters worth reading as "how much water is moving":
#  20 Average Streamflow, 12 Lake/Reservoir Inflow-cfs, 18 Release Total-cfs,
#  1815 Calculated Unregulated Flow, 11 Unregulated Inflow-cfs,
#  29 Streamflow (instant), 1749 Average Lake/Reservoir Inflow (computed)
FLOW_PARAMS <- c(20, 12, 18, 1815, 11, 29, 1749)
# priority when a site has several: most natural first (unregulated > inflow
# > streamflow > managed release)
prio <- c(1815, 12, 1749, 20, 29, 18)

cat("Loading usbr_nov26.csv (flow columns only) ...\n")
dt <- fread("usbr_nov26.csv",
            select = c("locationId", "parameterId", "sourceCode",
                       "dateTime", "result_num"))
cat("rows loaded:", format(nrow(dt), big.mark = ","), "\n")

dt <- dt[parameterId %in% FLOW_PARAMS & !is.na(result_num)]
cat("flow rows:", format(nrow(dt), big.mark = ","), "\n")
cat("negative-flow rows dropped:",
    format(dt[result_num < 0, .N], big.mark = ","), "\n")
dt <- dt[result_num >= 0]

dt[, d := as.IDate(substr(dateTime, 1, 10))]
dt[, yr := as.integer(substr(dateTime, 1, 4))]
dt[, mo := as.integer(substr(dateTime, 6, 7))]
dt[, wy := yr + (mo >= 10L)]                          # water year: Oct-Sep

# per-year lookups (fast: join on distinct years instead of formatting 8M dates)
wylu <- unique(dt[, .(wy)])
wylu[, wy_start := as.IDate(sprintf("%d-10-01", wy - 1L))]
dt[wylu, on = "wy", wy_start := i.wy_start]
dt[, doy_wy := as.integer(d - wy_start) + 1L]         # day 1 = Oct 1
yrlu <- unique(dt[, .(yr)])
yrlu[, jan1 := as.IDate(sprintf("%d-01-01", yr))]
dt[yrlu, on = "yr", jan1 := i.jan1]
dt[, doy_cal := as.integer(d - jan1) + 1L]
dt[, jan1 := NULL]

setorder(dt, locationId, parameterId, sourceCode, wy, d)
dt[, q7 := frollmean(result_num, 7, fill = NA, align = "center"),
   by = .(locationId, parameterId, sourceCode, wy)]

## ---- 1. Series metadata: titles and coordinates ---------------------------
cat("\nParsing catalog for titles and coordinates ...\n")
map <- fread("post1_item_map.csv")
cat_j <- fromJSON("usbr-data.json", simplifyVector = TRUE)
ds <- cat_j$dataset
get_url <- function(d) {
  if (is.null(d)) return(NA_character_)
  acc <- d$accessURL
  if (is.null(acc)) return(NA_character_)
  acc <- acc[grepl("time-series/output", acc)]
  if (length(acc) == 0) return(NA_character_)
  acc[1]
}
urls1 <- vapply(ds$distribution, get_url, character(1))
catalog <- data.table(
  itemId = suppressWarnings(as.integer(sub(".*[?&]it=(\\d+).*", "\\1", urls1))),
  title = ds$title,
  spatial = if (is.null(ds$spatial)) NA_character_ else as.character(ds$spatial)
)
catalog <- catalog[!is.na(itemId)]
catalog[, lon := as.numeric(sub('.*"coordinates":\\[(-?[0-9.]+),(-?[0-9.]+)\\].*', "\\1", spatial))]
catalog[, lat := as.numeric(sub('.*"coordinates":\\[(-?[0-9.]+),(-?[0-9.]+)\\].*', "\\2", spatial))]
cat("catalog items:", nrow(catalog),
    " with coordinates:", sum(!is.na(catalog$lat)), "\n")

# one title+coordinate per itemId (catalog repeats items across distributions)
cat_u <- catalog[!duplicated(itemId), .(itemId, title, lat, lon)]

series <- merge(map, cat_u, by = "itemId", all.x = TRUE, all.y = FALSE)
series <- series[parameterId %in% FLOW_PARAMS]
# site-level coordinate/title: median across the site's items
site_meta <- series[!is.na(lat),
                    .(lat = median(lat), lon = median(lon),
                      title = title[1]),
                    by = locationId]
cat("flow series in map:", nrow(series),
    " sites with coordinates:", nrow(site_meta), "\n\n")

## ---- 2. Per series-year aggregates ----------------------------------------
cat("Computing per water-year aggregates ...\n")
sy <- dt[, .(
  n_days   = uniqueN(d),
  total    = sum(result_num),
  apr_jul  = sum(result_num[mo %between% c(4L, 7L)]),
  djf      = sum(result_num[mo %in% c(12L, 1L, 2L)]),
  com      = sum(result_num * doy_wy) / sum(result_num),
  peak_doy_wy = doy_wy[which.max(q7)]
), by = .(locationId, parameterId, sourceCode, wy)]
sy <- sy[n_days >= 300]   # keep only well-observed water years
sy[, par_rank := match(parameterId, prio)]
sy[, frac_aprjul := apr_jul / total]
sy[, frac_djf := djf / total]
cat("series-year rows kept (>=300 days):", format(nrow(sy), big.mark = ","), "\n")
cat("water years span:", min(sy$wy), "to", max(sy$wy), "\n\n")

fwrite(sy[, .(locationId, parameterId, sourceCode, wy, n_days, total,
              frac_aprjul, frac_djf, com, peak_doy_wy)],
       "post2_series_years.csv")

## ---- 3. Per-series and per-site timing ------------------------------------
# One row per series (locationId x parameterId x sourceCode)
st <- sy[, .(
  n_years   = uniqueN(wy),
  wy_first  = min(wy),
  wy_last   = max(wy),
  com_med   = median(com, na.rm = TRUE),
  com_iqr   = IQR(com, na.rm = TRUE),
  peak_med  = as.numeric(median(peak_doy_wy, na.rm = TRUE)),
  aprjul_med = median(frac_aprjul, na.rm = TRUE),
  djf_med   = median(frac_djf, na.rm = TRUE),
  mean_q_cfs = mean(total) / 365.25
), by = .(locationId, parameterId, sourceCode)]
st[, par_rank := match(parameterId, prio)]

# per site: keep the most-natural parameter with the longest record
setorder(st, locationId, par_rank, -n_years)
site_pick <- st[!duplicated(locationId)]

site_timing <- merge(site_pick, site_meta, by = "locationId", all.x = TRUE)
# state via the Post 1 coordinate boxes
boxes <- data.table(
  state = c("Washington","Oregon","California","Idaho","Montana","Wyoming",
            "Colorado","Utah","Arizona","Nevada","New Mexico","Texas",
            "Oklahoma","Kansas","Nebraska","North Dakota","South Dakota"),
  lon_min = c(-124.9,-124.6,-124.5,-117.3,-116.1,-111.1,-109.1,-114.1,
              -114.8,-120.1,-109.1,-106.6,-103.0,-102.1,-104.1,-104.1,-104.1),
  lon_max = c(-116.9,-116.5,-114.1,-111.0,-104.0,-104.1,-102.0,-109.1,
              -108.9,-114.0,-103.0,-93.5,-94.4,-94.6,-95.3,-96.6,-96.4),
  lat_min = c(45.5,41.9,32.5,41.0,44.4,41.0,36.9,36.9,31.3,35.0,31.3,
              25.8,33.6,36.9,40.0,45.9,42.5),
  lat_max = c(49.0,46.3,42.0,49.0,49.0,45.0,41.0,42.0,37.0,42.0,37.0,
              36.5,37.0,40.0,43.0,49.0,46.0)
)
assign_state <- function(lat, lon) {
  out <- rep(NA_character_, length(lat))
  for (i in seq_len(nrow(boxes))) {
    hit <- !is.na(lat) & !is.na(out) &
      lon >= boxes$lon_min[i] & lon <= boxes$lon_max[i] &
      lat >= boxes$lat_min[i] & lat <= boxes$lat_max[i]
    out[hit] <- boxes$state[i]
  }
  out
}
site_timing[, state := assign_state(lat, lon)]

# classification: snowmelt-dominated / mixed / winter-dominated
site_timing[, flow_class := fcase(
  aprjul_med >= 0.50, "snowmelt-dominated",
  aprjul_med >= 0.30, "mixed",
  default = "winter-dominated"
)]

# COM day offset -> calendar date (offset from Oct 1, 1-based)
com_to_date <- function(off) {
  off <- round(off)
  as.IDate("2023-10-01") + (off - 1L)   # base water year 2024 spans a leap Feb
}
site_timing[, com_date := com_to_date(com_med)]
site_timing[, peak_date := com_to_date(peak_med)]

setorder(site_timing, -n_years)
cat("\n== SITES WITH 20+ YEARS OF DAILY FLOW ==\n")
cat("sites total:", nrow(site_timing),
    " with 20+ years:", sum(site_timing$n_years >= 20),
    " with 40+ years:", sum(site_timing$n_years >= 40), "\n\n")
print(site_timing[n_years >= 20,
                  .(locationId, par = parameterId, src = sourceCode,
                    n_years, wy_first, wy_last,
                    com_date, aprjul = round(aprjul_med, 2),
                    djf = round(djf_med, 2), class = flow_class,
                    lat = round(lat, 2), state)][1:25])

cat("\n== CLASS COUNTS (sites with 20+ years) ==\n")
print(site_timing[n_years >= 20, .N, by = flow_class])

cat("\n== TIMING BY STATE (sites with 20+ years) ==\n")
print(site_timing[n_years >= 20 & !is.na(state),
                  .(sites = .N,
                    median_com = median(com_date),
                    median_aprjul = round(median(aprjul_med), 2)),
                  by = state][order(-median_aprjul)])

## ---- 4. Hero-dam candidates ------------------------------------------------
cand <- site_timing[n_years >= 20 & parameterId %in% c(1815, 12, 1749, 20, 29)]
cand <- cand[order(-n_years)]
cand_out <- cand[, .(locationId, parameterId, sourceCode, title,
                     n_years, wy_first, wy_last, mean_q_cfs,
                     com_date, aprjul = round(aprjul_med, 2),
                     lat = round(lat, 2), state)]
fwrite(cand_out, "post2_candidates.csv")
cat("\n== TOP 15 HERO CANDIDATES (natural-flow params, 20+ years) ==\n")
print(head(cand_out, 15))

## ---- 5. Daily climatology for every qualifying site ------------------------
cat("\nComputing day-of-year climatology ...\n")
qual <- site_pick[locationId %in% site_timing[n_years >= 20, locationId]]
clim <- dt[parameterId %in% unique(qual$parameterId) &
             locationId %in% qual$locationId,
           .(q_mean = mean(result_num),
             q_median = median(result_num),
             q_p25 = quantile(result_num, 0.25),
             q_p75 = quantile(result_num, 0.75)),
           by = .(locationId, parameterId, sourceCode, doy_cal)]
clim <- clim[parameterId %in% unique(site_pick$parameterId)]
# keep only the picked series per site
clim <- merge(clim,
              site_pick[, .(locationId, parameterId, sourceCode)],
              by = c("locationId", "parameterId", "sourceCode"))
fwrite(clim, "post2_climatology.csv")
cat("climatology rows:", format(nrow(clim), big.mark = ","), "\n")

cat("\n=== DONE ===\n")
cat("run finished:", format(Sys.time()), "\n")
