# post2_site_timing_build.R -- rebuild post2_site_timing.csv from
# post2_series_years.csv (the main script printed the table but never saved it)
suppressPackageStartupMessages(library(data.table))
setwd("C:/Users/qanit/Documents/R Programming/doi-data")

sy <- fread("post2_series_years.csv")
prio <- c(1815, 12, 1749, 20, 29, 18)
sy[, par_rank := match(parameterId, prio)]

st <- sy[, .(
  n_years   = uniqueN(wy),
  wy_first  = min(wy),
  wy_last   = max(wy),
  com_med   = median(com, na.rm = TRUE),
  com_iqr   = IQR(com, na.rm = TRUE),
  peak_med  = as.numeric(median(peak_doy_wy, na.rm = TRUE)),
  aprjul_med = median(frac_aprjul, na.rm = TRUE),
  djf_med   = median(frac_djf, na.rm = TRUE),
  mean_q_cfs = mean(total, na.rm = TRUE) / 365.25
), by = .(locationId, parameterId, sourceCode)]
st[, par_rank := match(parameterId, prio)]
setorder(st, locationId, par_rank, -n_years)
site_pick <- st[!duplicated(locationId)]

# titles and coordinates from the catalog
map <- fread("post1_item_map.csv")
cat_j <- jsonlite::fromJSON("usbr-data.json", simplifyVector = TRUE)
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
cat_u <- catalog[!duplicated(itemId), .(itemId, title, lat, lon)]
series <- merge(map, cat_u, by = "itemId", all.x = TRUE)
series <- series[parameterId %in% prio]
site_meta <- series[!is.na(lat),
                    .(lat = median(lat), lon = median(lon), title = title[1]),
                    by = locationId]

site_timing <- merge(site_pick, site_meta, by = "locationId", all.x = TRUE)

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
    hit <- !is.na(lat) & is.na(out) &
      lon >= boxes$lon_min[i] & lon <= boxes$lon_max[i] &
      lat >= boxes$lat_min[i] & lat <= boxes$lat_max[i]
    out[hit] <- boxes$state[i]
  }
  out
}
site_timing[, state := assign_state(lat, lon)]
site_timing[, flow_class := fcase(
  aprjul_med >= 0.50, "snowmelt-dominated",
  aprjul_med >= 0.30, "mixed",
  default = "winter-dominated"
)]
com_to_date <- function(off) {
  off <- round(off)
  as.IDate("2023-10-01") + (off - 1L)
}
site_timing[, com_date := com_to_date(com_med)]
site_timing[, peak_date := com_to_date(peak_med)]
setorder(site_timing, -n_years)
fwrite(site_timing, "post2_site_timing.csv")

cat("sites:", nrow(site_timing),
    " states assigned:", sum(!is.na(site_timing$state)), "\n\n")
cat("== TIMING BY STATE (sites with 20+ years) ==\n")
print(site_timing[n_years >= 20 & !is.na(state),
                  .(sites = .N,
                    median_com = median(com_date),
                    median_aprjul = round(median(aprjul_med), 2)),
                  by = state][order(-median_aprjul)])

cat("\n== WINTER-DOMINATED SITES ==\n")
print(site_timing[flow_class == "winter-dominated",
                  .(title, state, n_years, aprjul = round(aprjul_med, 2),
                    djf = round(djf_med, 2), lat = round(lat, 2))])

cat("\n== LATITUDE GRADIENT (20+ yrs) ==\n")
ok <- site_timing[n_years >= 20 & !is.na(lat) & !is.na(com_med)]
cat("n =", nrow(ok), "\n")
cat("spearman rho (latitude vs center-of-mass day):",
    round(cor(ok$lat, ok$com_med, method = "spearman"), 2), "\n")
cat("spearman rho (latitude vs Apr-Jul share):",
    round(cor(ok$lat, ok$aprjul_med, method = "spearman"), 2), "\n")
cat("com day range:", min(ok$com_med), "to", max(ok$com_med), "\n")
