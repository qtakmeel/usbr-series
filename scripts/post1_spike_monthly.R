# post1_spike_monthly.R -- Augment to the daily spike chart: monthly view and
# 30-day windows of RISE catalog modifications, split by "in the Nov 26 batch"
# vs "rest of the RISE catalog". Tests whether the Nov 10 / Nov 26 / Nov 27
# 2026 spikes are one republish wave, and where the batch sits inside it.
# Inputs: post1_catalog.csv (all RISE items with modified dates), post1_item_map.csv
# Outputs: post1_spike_monthly_results.txt, post1_spike_monthly.csv,
#          post1_spike_30day.csv, post1_chart_spike_monthly.png

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

setwd("C:/Users/qanit/Documents/R Programming/doi-data")

con <- file("post1_spike_monthly_results.txt", open = "wt")
sink(con, split = TRUE)
on.exit({ sink(); close(con) }, add = TRUE)

cat("=== SPIKE AUGMENT: MONTHLY + 30-DAY WINDOWS ===\n")
cat("run started:", format(Sys.time()), "\n\n")

cat_j <- NULL
cat_items <- fread("post1_catalog.csv")
cat("catalog rows:", nrow(cat_items), "\n")
cat_items[, modified := as.Date(modified)]
# duplicate DCAT rows exist: keep one row per item; check modified dates agree
dup_rows <- cat_items[, duplicated(itemId)]
ndup <- cat_items[, .(n_mod = uniqueN(modified)), by = itemId][n_mod > 1, .N]
cat("duplicate rows:", sum(dup_rows), " items with conflicting modified dates:", ndup, "\n")
cat_items <- cat_items[!duplicated(itemId)]
cat("deduplicated to:", nrow(cat_items), "items\n")

map <- fread("post1_item_map.csv")
map <- map[!duplicated(map, by = c("locationId", "parameterId", "sourceCode"))]
cat_items[, in_batch := itemId %in% map$itemId]
cat("batch items:", sum(cat_items$in_batch), " rest of RISE catalog:", sum(!cat_items$in_batch), "\n\n")

## ---- 1. The November 2026 wave, day by day --------------------------------
nov <- cat_items[modified >= "2026-11-01"]
nov_tab <- nov[, .(items = .N, batch_items = sum(in_batch)), by = modified][order(modified)]
cat("== November 2026, RISE items modified per day ==\n")
print(nov_tab)
cat("\nNovember 2026 total:", nrow(nov),
    " (batch:", sum(nov$in_batch), ", rest of catalog:", sum(!nov$in_batch), ")\n")

cat("\nNov 10 items: batch?", sum(nov[modified == '2026-11-10']$in_batch),
    " of", sum(nov$modified == '2026-11-10'), "\n")
cat("Nov 27 items: batch?", sum(nov[modified == '2026-11-27']$in_batch),
    " of", sum(nov$modified == '2026-11-27'), "\n")
cat("\nSample of Nov 27 titles (rollover check):\n")
print(head(nov[modified == "2026-11-27", .(itemId, title)], 8))
cat("\nSample of Nov 10 titles:\n")
print(head(nov[modified == "2026-11-10", .(itemId, title)], 8))

## ---- 2. Monthly totals, split by batch membership --------------------------
cat_items[, month := as.IDate(paste0(substr(as.character(modified), 1, 7), "-01"))]
monthly <- cat_items[, .(items = .N,
                         batch_items = sum(in_batch),
                         rest = sum(!in_batch)), by = month][order(month)]
fwrite(monthly, "post1_spike_monthly.csv")
cat("\n== Top 10 months by RISE items modified ==\n")
print(head(monthly[order(-items)], 10))

## ---- 3. Rolling 30-day windows ---------------------------------------------
daily <- cat_items[, .N, by = modified][order(modified)]
full_days <- seq(min(daily$modified), max(daily$modified), by = "day")
daily <- merge(data.table(modified = full_days), daily, by = "modified", all.x = TRUE)
daily[is.na(N), N := 0]
daily[, roll30 := frollsum(N, 30)]
top_win <- daily[!is.na(roll30)][order(-roll30)][1:10]
setnames(top_win, "modified", "window_end")
fwrite(top_win[, .(window_end, roll30)], "post1_spike_30day.csv")
cat("\n== Top 10 rolling 30-day windows (by window end date) ==\n")
print(top_win[, .(window_end, roll30)])

## ---- 4. Chart: monthly, batch vs rest --------------------------------------
cap <- "Data: USBR RISE via data.gov, catalog metadata as of Nov 26, 2026. Chart: Quantitative Quill."
mm <- melt(monthly[month >= "2019-11-01"], id.vars = "month",
           measure.vars = c("batch_items", "rest"),
           variable.name = "part", value.name = "items")
mm[, part := factor(part, levels = c("batch_items", "rest"),
                    labels = c("In the Nov 26 batch", "Rest of RISE catalog"))]
nov_total <- monthly[month == "2026-11-01", items]
jun_total <- monthly[month == "2021-06-01", items]
p <- ggplot(mm, aes(x = month, y = items, fill = part)) +
  geom_col(width = 22, show.legend = TRUE) +
  scale_fill_manual(values = c("In the Nov 26 batch" = "#c4472e",
                               "Rest of RISE catalog" = "#9db8cc"), name = NULL) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  annotate("text", x = as.Date("2026-11-01"), y = nov_total + 130,
           label = paste0("Nov 2026: ", format(nov_total, big.mark = ","), " items"),
           hjust = 1, size = 3.6, color = "grey20") +
  annotate("text", x = as.Date("2021-06-01"), y = jun_total + 130,
           label = paste0("Jun 2021: ", format(jun_total, big.mark = ",")),
           hjust = 0, size = 3.6, color = "grey20") +
  labs(title = "Republish waves, not one big bang",
       subtitle = "RISE catalog items by month their metadata was last modified; the batch's Nov 26 spike is one slice of a November wave",
       x = NULL, y = "Items modified",
       caption = cap) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(color = "grey30", size = 13),
        plot.caption = element_text(color = "grey40", size = 10, hjust = 0),
        plot.title.position = "plot",
        legend.position = "top",
        plot.margin = margin(14, 16, 10, 12))
ggsave("post1_chart_spike_monthly.png", p, width = 10, height = 5.6, dpi = 200)

cat("\n=== DONE ===\n")
cat("run finished:", format(Sys.time()), "\n")
