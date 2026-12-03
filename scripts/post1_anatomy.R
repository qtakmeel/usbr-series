# post1_anatomy.R -- Post 1 (Wed Dec 2): "What is this data, and what changed on Nov 26?"
# Computes: (1) the Nov 26 metadata/record spike, (2) what's in the batch
# (items, sites, parameters, sources), (3) how far back the record goes.
# Inputs: usbr_nov26.csv, items-manifest.csv, usbr-data.json (same folder)
# Outputs: post1_results.txt, post1_daily_updates.csv, post1_decades.csv,
#          post1_parameters.csv, post1_catalog.csv

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

setwd("C:/Users/qanit/Documents/R Programming/doi-data")

con <- file("post1_results.txt", open = "wt")
sink(con, split = TRUE)
on.exit({ sink(); close(con) }, add = TRUE)

cat("=== POST 1 ANATOMY ANALYSIS ===\n")
cat("run started:", format(Sys.time()), "\n\n")

## ---- Load main CSV -------------------------------------------------------
cat("Loading usbr_nov26.csv ...\n")
dt <- fread("usbr_nov26.csv")
cat("rows:", format(nrow(dt), big.mark = ","), " cols:", ncol(dt), "\n\n")

dt[, d := as.Date(substr(dateTime, 1, 10))]
dt[, yr := as.integer(substr(dateTime, 1, 4))]

## ---- Q3: how far back ----------------------------------------------------
cat("== Q3: DEPTH OF RECORD ==\n")
cat("earliest dateTime:", format(min(dt$d, na.rm = TRUE)), "\n")
cat("latest   dateTime:", format(max(dt$d, na.rm = TRUE)), "\n\n")

dec <- dt[, .(records = .N, items = uniqueN(itemId), sites = uniqueN(locationId)),
          by = .(decade = floor(yr / 10) * 10)]
setorder(dec, decade)
fwrite(dec, "post1_decades.csv")
cat("Records by decade:\n")
print(dec)

d50 <- dt[yr < 1960]
cat("\n1950s: rows:", format(nrow(d50), big.mark = ","),
    " items:", uniqueN(d50$itemId),
    " sites:", uniqueN(d50$locationId),
    " parameters:", uniqueN(d50$parameterId), "\n")
cat("1950s parameterId counts:\n")
print(d50[, .N, by = parameterId][order(-N)])

span <- dt[, .(start = min(d), end = max(d), rows = .N), by = itemId]
span[, span_years := round(as.numeric(end - start) / 365.25, 1)]
setorder(span, -span_years)
cat("\nTop 10 longest-spanning items:\n")
print(head(span, 10))
fwrite(span, "post1_item_spans.csv")

## ---- Q1: the Nov 26 spike ------------------------------------------------
cat("\n== Q1: THE NOV 26 SPIKE ==\n")

# Record-level update dates in the CSV
dt[, ud := as.Date(substr(updateDate, 1, 10))]
upd <- dt[!is.na(ud), .(records = .N, items = uniqueN(itemId)), by = ud]
setorder(upd, ud)
fwrite(upd, "post1_daily_updates.csv")

nov26 <- upd[ud == "2026-11-26"]
if (nrow(nov26) == 1) {
  cat("Nov 26 2026 updated records:", format(nov26$records, big.mark = ","),
      " across", nov26$items, "items\n")
  prior <- upd[ud >= "2025-11-26" & ud < "2026-11-26"]
  med <- median(prior$records)
  cat("prior-year median daily updated records:", format(med, big.mark = ","), "\n")
  cat("ratio vs median:", round(nov26$records / med, 1), "x\n")
  cat("Top 10 update days ever:\n")
  print(upd[order(-records)][1:10])
} else {
  cat("No Nov 26 updateDate rows found in CSV; checking createDate instead.\n")
}

# Ingestion history: createDate
dt[, cd := as.Date(substr(createDate, 1, 10))]
crd <- dt[!is.na(cd), .(records = .N), by = cd]
setorder(crd, cd)
fwrite(crd, "post1_daily_creates.csv")
cat("\ncreateDate range:", format(min(crd$cd)), "to", format(max(crd$cd)), "\n")
cat("Top 10 createDate days:\n")
print(crd[order(-records)][1:10])

# Catalog-level modified dates (metadata spike)
cat("\nParsing usbr-data.json ...\n")
cat_j <- fromJSON("usbr-data.json", simplifyVector = TRUE)
ds <- cat_j$dataset
cat("catalog datasets:", length(ds), "\n")

mod <- as.Date(substr(ds$modified, 1, 10))
cat("metadata modified-date counts (top 10):\n")
print(head(sort(table(mod), decreasing = TRUE), 10))

# Extract itemId, locationId, title, description from accessURL
urls <- ds$distribution
get_url <- function(d) {
  if (is.null(d)) return(NA_character_)
  acc <- d$accessURL
  if (is.null(acc)) return(NA_character_)
  acc <- acc[grepl("time-series/output", acc)]
  if (length(acc) == 0) return(NA_character_)
  acc[1]
}
urls1 <- vapply(ds$distribution, get_url, character(1))
it <- as.integer(sub(".*[?&]it=(\\d+).*", "\\1", urls1))
lo <- as.integer(sub(".*[?&]lo=(\\d+).*", "\\1", urls1))
catalog <- data.table(
  itemId = it, locationId = lo,
  title = ds$title, description = ds$description,
  modified = as.Date(substr(ds$modified, 1, 10))
)
cat("catalog rows with itemId parsed:", sum(!is.na(catalog$itemId)), "\n")
fwrite(catalog, "post1_catalog.csv")

# Does the catalog carry state/spatial info?
cat("\ncatalog fields available:", paste(names(ds[[1]]), collapse = ", "), "\n")
if (!is.null(ds$spatial)) {
  sp <- unique(na.omit(ds$spatial))
  cat("unique spatial values (first 10):", paste(head(sp, 10), collapse = " | "), "\n")
}

## ---- Q2: what's in the batch --------------------------------------------
cat("\n== Q2: WHAT'S IN THE BATCH ==\n")
cat("distinct items (series):", uniqueN(dt$itemId), "\n")
cat("distinct sites (locationId):", uniqueN(dt$locationId), "\n")
cat("distinct parameters:", uniqueN(dt$parameterId), "\n")
cat("distinct source codes:", uniqueN(dt$sourceCode), "\n\n")

cat("Rows by sourceCode:\n")
print(dt[, .N, by = sourceCode][order(-N)])

ptop <- dt[, .(records = .N, items = uniqueN(itemId), sites = uniqueN(locationId)),
           by = parameterId][order(-records)]
fwrite(ptop, "post1_parameters.csv")
cat("\nTop 15 parameterIds by rows:\n")
print(ptop[1:15])

# Join parameter descriptions from the catalog
desc_by_param <- catalog[!is.na(itemId), .(itemId, description)]
dt_desc <- merge(dt[, .(records = .N, items = uniqueN(itemId)), by = parameterId],
                 unique(desc_by_param), by.x = "parameterId", by.y = "itemId",
                 all.x = TRUE)
setorder(dt_desc, -records)
cat("\nTop 15 parameters with descriptions:\n")
print(head(dt_desc, 15))

# Site names: distinct titles per locationId
site_titles <- catalog[!is.na(locationId), .(sites = uniqueN(itemId)), by = .(locationId, title)]
site_titles <- site_titles[order(-sites)]
cat("\nTop 15 sites by number of series:\n")
print(head(site_titles, 15))

## ---- status / quality quick look ----------------------------------------
cat("\n== STATUS COLUMN ==\n")
print(dt[, .N, by = status][order(-N)][1:10])

cat("\n=== DONE ===\n")
cat("run finished:", format(Sys.time()), "\n")
