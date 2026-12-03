# post1_items.R -- Post 1 follow-up: item-level analysis with proper joins.
# Builds itemId mapping from raw jsonl first lines, joins catalog titles,
# recomputes item-level stats, and frames the Nov 26 metadata spike.
# Outputs: post1_item_map.csv, post1_item_results.txt, post1_decades2.csv,
#          post1_parameters2.csv, post1_spans2.csv, post1_states.csv,
#          post1_spike.csv

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

setwd("C:/Users/qanit/Documents/R Programming/doi-data")

con <- file("post1_item_results.txt", open = "wt")
sink(con, split = TRUE)
on.exit({ sink(); close(con) }, add = TRUE)

cat("=== POST 1 ITEM-LEVEL ANALYSIS ===\n")
cat("run started:", format(Sys.time()), "\n\n")

## ---- 1. Item mapping from raw jsonl --------------------------------------
if (file.exists("post1_item_map.csv")) {
  map <- fread("post1_item_map.csv")
  cat("mapping loaded from post1_item_map.csv:", nrow(map), "rows\n")
} else {
  cat("Reading first line of each raw jsonl ...\n")
  files <- list.files("raw", pattern = "^item_.*\\.jsonl$", full.names = TRUE)
  cat("jsonl files:", length(files), "\n")
  map <- rbindlist(lapply(files, function(f) {
    l <- readLines(f, n = 1, warn = FALSE)
    j <- fromJSON(l)
    data.table(itemId = j$itemId, locationId = j$locationId,
               parameterId = j$parameterId, sourceCode = j$sourceCode)
  }))
  fwrite(map, "post1_item_map.csv")
}
cat("mapping rows:", nrow(map), " distinct items:", uniqueN(map$itemId), "\n")
dup <- map[, .N, by = .(locationId, parameterId, sourceCode)][N > 1]
cat("series keys mapping to >1 item:", nrow(dup), "\n")
if (nrow(dup) > 0) {
  print(dup)
  map <- map[!duplicated(map, by = c("locationId", "parameterId", "sourceCode"))]
  cat("map deduplicated to:", nrow(map), "rows\n")
}

## ---- 2. Catalog titles ----------------------------------------------------
cat("\nParsing usbr-data.json ...\n")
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
  title = ds$title, description = ds$description,
  modified = as.Date(substr(ds$modified, 1, 10)),
  spatial = if (is.null(ds$spatial)) NA_character_ else as.character(ds$spatial)
)
catalog <- catalog[!is.na(itemId)]
cat("catalog datasets with itemId:", nrow(catalog), "\n")

batch <- catalog[itemId %in% map$itemId]
cat("batch items found in catalog:", nrow(batch), "of", nrow(map), "\n")
batch <- batch[!duplicated(itemId)]

## ---- 3. Nov 26 metadata spike framing ------------------------------------
cat("\n== METADATA SPIKE ==\n")
mod_tab <- batch[, .N, by = modified][order(-N)]
cat("batch items modified on 2026-11-26:", mod_tab[modified == "2026-11-26", N],
    "of", nrow(batch), "\n")

cat_all <- catalog[, .N, by = modified]
hist_daily <- cat_all[modified < "2026-11-26"]
med_daily <- median(hist_daily$N)
cat("catalog-wide median datasets modified per day (before Nov 26):", med_daily, "\n")
cat("Nov 26 batch republication vs that median:", round(nrow(batch) / med_daily, 1), "x\n")
fwrite(cat_all, "post1_spike.csv")
cat("Top 10 catalog modified days:\n")
print(head(cat_all[order(-N)], 10))

## ---- 4. Parameter names ---------------------------------------------------
pd <- merge(map, batch[, .(itemId, title, description)], by = "itemId", all.x = TRUE)
# Parameter phrase from the title: text between the sampling adjective and "Time Series Data"
pd[, par_phrase := sub("^.*? (Daily|Every Two Hours|Hourly|Monthly|Instant|Every Hour) (.*) Time Series Data.*$", "\\2", title)]
pd[!grepl("Time Series Data", title), par_phrase := NA_character_]
pn_t <- pd[!is.na(par_phrase) & par_phrase != "",
           .(n = .N), by = .(parameterId, par_phrase)][order(-n)]
par_names_t <- pn_t[, .SD[1], by = parameterId][, .(parameterId, par_phrase)]
pn_d <- pd[!is.na(description) & description != "",
           .(n = .N), by = .(parameterId, description)][order(-n)]
par_names_d <- pn_d[, .SD[1], by = parameterId][, .(parameterId, description)]
par_names <- merge(par_names_t, par_names_d, by = "parameterId", all = TRUE)
cat("\nparameters with a title-derived name:", nrow(par_names_t),
    " description-derived:", nrow(par_names_d), "\n")

## ---- 5. Load main CSV and join -------------------------------------------
cat("\nLoading usbr_nov26.csv ...\n")
dt <- fread("usbr_nov26.csv")
cat("rows:", format(nrow(dt), big.mark = ","), "\n")
dt[, itemId := NULL]  # CSV's itemId column is empty; item identity comes from the map
dt[, d := as.IDate(substr(dateTime, 1, 10))]
dt[, yr := as.integer(substr(dateTime, 1, 4))]

m <- merge(dt, map, by = c("locationId", "parameterId", "sourceCode"),
           all.x = TRUE)
cat("rows matched to an item:", sum(!is.na(m$itemId)), "\n")
m <- m[!is.na(itemId)]

## ---- 6. Item-level stats --------------------------------------------------
cat("\n== DEPTH OF RECORD (item-level) ==\n")
dec2 <- m[, .(records = .N, items = uniqueN(itemId), sites = uniqueN(locationId)),
          by = .(decade = floor(yr / 10) * 10)]
setorder(dec2, decade)
fwrite(dec2, "post1_decades2.csv")
print(dec2)

d50 <- m[yr < 1960]
cat("\n1950s: rows:", format(nrow(d50), big.mark = ","),
    " items:", uniqueN(d50$itemId), " sites:", uniqueN(d50$locationId), "\n")

d19 <- m[yr < 1900]
cat("\nPre-1900 rows:", nrow(d19), " items:", uniqueN(d19$itemId), "\n")
pre1900_items <- unique(d19$itemId)
cat("Pre-1900 item titles:\n")
print(batch[itemId %in% pre1900_items, .(itemId, title)])
d1900 <- m[yr >= 1900 & yr < 1953]
cat("\n1900-1952 rows:", format(nrow(d1900), big.mark = ","),
    " items:", uniqueN(d1900$itemId), "\n")

span <- m[, .(start = min(d), end = max(d), rows = .N), by = itemId]
span[, span_years := round(as.numeric(end - start) / 365.25, 1)]
span <- merge(span, batch[, .(itemId, title)], by = "itemId", all.x = TRUE)
setorder(span, -span_years)
fwrite(span, "post1_spans2.csv")
cat("\nTop 10 longest-spanning series:\n")
print(head(span[, .(itemId, start, end, span_years, rows, title)], 10))

## ---- 7. Parameters and states --------------------------------------------
ptop <- m[, .(records = .N, items = uniqueN(itemId), sites = uniqueN(locationId)),
          by = parameterId][order(-records)]
ptop <- merge(ptop, par_names, by = "parameterId", all.x = TRUE)
fwrite(ptop, "post1_parameters2.csv")
cat("\nTop 15 parameters (named):\n")
print(head(ptop, 15))

# States: title-based, then coordinate bounding-box fallback
state_names <- c("Washington", "Oregon", "California", "Idaho", "Montana",
                 "Wyoming", "Colorado", "Utah", "Arizona", "Nevada",
                 "New Mexico", "Texas", "Oklahoma", "Kansas", "Nebraska",
                 "North Dakota", "South Dakota")
st <- batch[, .(itemId, title)]
for (s in state_names) {
  set(st, j = tolower(gsub(" ", "_", s)), value = grepl(s, st$title, fixed = TRUE))
}
state_cols <- names(st)[names(st) != "itemId" & names(st) != "title"]
st[, n_states := Reduce(`+`, .SD), .SDcols = state_cols]
cat("\nItems with a state named in title:", sum(st$n_states > 0), "of", nrow(st), "\n")
state_counts <- rbindlist(lapply(state_cols, function(cc)
  data.table(state = cc, items = sum(st[[cc]]))))
state_counts <- state_counts[order(-items)]
fwrite(state_counts, "post1_states.csv")
cat("\nItems per state (title-based):\n")
print(state_counts)

# Coordinate-based check (rough bounding boxes, western states)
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
coords <- batch[!is.na(spatial) & spatial != "",
                .(itemId,
                  lon = as.numeric(sub('.*"coordinates":\\[(-?[0-9.]+),(-?[0-9.]+)\\].*', "\\1", spatial)),
                  lat = as.numeric(sub('.*"coordinates":\\[(-?[0-9.]+),(-?[0-9.]+)\\].*', "\\2", spatial)))]
cat("\nitems with coordinates:", nrow(coords), "\n")
cst <- rbindlist(lapply(seq_len(nrow(boxes)), function(i) {
  coords[lon >= boxes$lon_min[i] & lon <= boxes$lon_max[i] &
         lat >= boxes$lat_min[i] & lat <= boxes$lat_max[i],
         .(itemId, state = boxes$state[i])]
}))
cst_multi <- cst[, .N, by = itemId][N > 1, itemId]
cst <- cst[!(itemId %in% cst_multi)]  # drop border-ambiguous points
coord_counts <- cst[, .(items = uniqueN(itemId)), by = state][order(-items)]
cat("\nItems per state (coordinate bounding boxes, ambiguous dropped):\n")
print(coord_counts)

## ---- 8. Top sites ---------------------------------------------------------
sites <- m[, .(records = .N, items = uniqueN(itemId)), by = locationId][order(-records)]
site_map <- merge(map, batch[, .(itemId, title)], by = "itemId", all.x = TRUE)
site_titles <- site_map[, .(site_title = sub(" (Daily|Every Two Hours|Hourly|Monthly|Instant|Every Hour) .*$", "", title[1])),
                        by = locationId]
sites <- merge(sites, site_titles, by = "locationId", all.x = TRUE)
cat("\nTop 15 sites by records:\n")
print(head(sites, 15))
fwrite(sites, "post1_sites.csv")

cat("\n=== DONE ===\n")
cat("run finished:", format(Sys.time()), "\n")
