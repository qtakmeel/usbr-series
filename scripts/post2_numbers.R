# post2_numbers.R -- print every number the Dec 9 post will cite
suppressPackageStartupMessages(library(data.table))
setwd("C:/Users/qanit/Documents/R Programming/doi-data")

st <- fread("post2_site_timing.csv")
st[, com_date := as.Date(com_date)]
clim <- fread("post2_climatology.csv")
sy <- fread("post2_series_years.csv")

cat("=== SCALE ===\n")
cat("flow series in the batch:", nrow(fread("post1_item_map.csv")[parameterId %in% c(20,12,18,1815,11,29,1749)]), "\n")
cat("flow sites:", uniqueN(st$locationId), "\n")
cat("sites with 20+ years:", st[n_years >= 20, .N], "\n")
cat("sites with 40+ years:", st[n_years >= 40, .N], "\n")
cat("series-year rows kept:", nrow(sy), "\n")
cat("water-year span:", min(sy$wy), "-", max(sy$wy), "\n\n")

cat("=== HERO: Lucky Peak (7189, 1815, CPNHydromet) ===\n")
h <- st[locationId == 7189 & parameterId == 1815]
cat("n_years:", h$n_years, " span:", h$wy_first, "-", h$wy_last, "\n")
cat("mean flow cfs:", round(h$mean_q_cfs), "\n")
cat("COM date:", format(h$com_date), " (day", round(h$com_med), "of water year)\n")
cat("COM IQR (days):", round(h$com_iqr, 0), "\n")
cat("Apr-Jul share:", round(h$aprjul_med, 2), " Dec-Feb share:", round(h$djf_med, 2), "\n")
hc <- clim[locationId == 7189 & parameterId == 1815][order(doy_cal)]
pk <- hc[which.max(q_median)]
pk_date <- as.Date(145, origin = "2023-12-31")
pk_date <- as.Date(pk$doy_cal, origin = "2023-12-31")
cat("median peak doy:", pk$doy_cal, "->", format(pk_date), "\n")
cat("peak median flow cfs:", round(pk$q_median), "\n")
cat("peak p75 cfs:", round(pk$q_p75), " p25 cfs:", round(pk$q_p25), "\n")
feb <- hc[doy_cal %in% c(31, 32, 33)]  # early Feb
cat("early-Feb median flow cfs:", round(mean(feb$q_median)), "\n")
sep <- hc[doy_cal %in% c(274, 275, 276)]
cat("early-Oct median flow cfs:", round(mean(sep$q_median)), "\n\n")

cat("=== STATE TABLE (20+ yrs) ===\n")
print(st[n_years >= 20 & !is.na(state),
         .(sites = .N,
           com = format(median(com_date), "%b %d"),
           aprjul = round(median(aprjul_med), 2),
           djf = round(median(djf_med), 2)),
         by = state][order(-aprjul)])

cat("\n=== CLASS COUNTS (20+ yrs) ===\n")
print(st[n_years >= 20, .N, by = flow_class])
cat("all 224 sites:\n")
print(st[, .N, by = flow_class])

cat("\n=== WINTER-DOMINATED, 20+ yrs ===\n")
print(st[n_years >= 20 & flow_class == "winter-dominated",
         .(title, state, n_years, aprjul = round(aprjul_med, 2),
           djf = round(djf_med, 2))])

cat("\n=== LATITUDE ===\n")
ok <- st[n_years >= 20 & !is.na(lat) & !is.na(com_med)]
cat("rho(lat, com day):", round(cor(ok$lat, ok$com_med, method = "spearman"), 2), "\n")
cat("rho(lat, aprjul):", round(cor(ok$lat, ok$aprjul_med, method = "spearman"), 2), "\n")
cat("lat range of 20+ yr sites:", round(min(ok$lat), 1), "-", round(max(ok$lat), 1), "\n\n")

cat("=== EXTREMES (20+ yrs) ===\n")
cat("latest COM:\n")
print(st[n_years >= 20 & !is.na(com_date)][order(-com_med)][1:3,
      .(title, state, com = format(com_date, "%b %d"), aprjul = round(aprjul_med, 2))])
cat("earliest COM:\n")
print(st[n_years >= 20 & !is.na(com_date)][order(com_med)][1:3,
      .(title, state, com = format(com_date, "%b %d"), aprjul = round(aprjul_med, 2))])
cat("highest Apr-Jul share:\n")
print(st[n_years >= 20][order(-aprjul_med)][1:3,
      .(title, state, aprjul = round(aprjul_med, 2), com = format(com_date, "%b %d"))])
cat("lowest Apr-Jul share (20+ yrs):\n")
print(st[n_years >= 20][order(aprjul_med)][1:3,
      .(title, state, aprjul = round(aprjul_med, 2), djf = round(djf_med, 2),
        com = format(com_date, "%b %d"))])
cat("Apr-Jul share (20+ yrs):\n")
ok2 <- st[n_years >= 20]
cat("min:", round(min(ok2$aprjul_med), 2), " max:", round(max(ok2$aprjul_med), 2),
    " median:", round(median(ok2$aprjul_med), 2), "\n")
cat("share of 20+yr sites with aprjul >= 0.5:", round(mean(ok2$aprjul_med >= 0.5), 2), "\n")
cat("share with aprjul >= 0.4:", round(mean(ok2$aprjul_med >= 0.4), 2), "\n")

cat("\n=== DJF vs APRJUL ===\n")
cat("rho(aprjul, djf), 20+ yrs:",
    round(cor(ok2$aprjul_med, ok2$djf_med, method = "spearman"), 2), "\n")

