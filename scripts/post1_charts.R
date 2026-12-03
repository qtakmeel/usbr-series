# post1_charts.R -- Post 1 figures: decade growth, Nov 26 metadata spike,
# parameter mix, state coverage. Reads the aggregate CSVs from post1_items.R;
# recomputes the coordinate-based state table into post1_states_coord.csv
# (post1_items.R printed it but only saved the title-based one).
# Outputs: post1_chart_decades.png, post1_chart_spike.png,
#          post1_chart_parameters.png, post1_chart_states.png

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(ggplot2)
})

setwd("C:/Users/qanit/Documents/R Programming/doi-data")

cat("run started:", format(Sys.time()), "\n")

## ---- 0. Recompute coordinate-based state counts ---------------------------
map <- fread("post1_item_map.csv")
map <- map[!duplicated(map, by = c("locationId", "parameterId", "sourceCode"))]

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
batch <- catalog[itemId %in% map$itemId][!duplicated(itemId)]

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
cst <- rbindlist(lapply(seq_len(nrow(boxes)), function(i) {
  coords[lon >= boxes$lon_min[i] & lon <= boxes$lon_max[i] &
         lat >= boxes$lat_min[i] & lat <= boxes$lat_max[i],
         .(itemId, state = boxes$state[i])]
}))
cst_multi <- cst[, .N, by = itemId][N > 1, itemId]
cst <- cst[!(itemId %in% cst_multi)]
coord_counts <- cst[, .(items = uniqueN(itemId)), by = state][order(-items)]
fwrite(coord_counts, "post1_states_coord.csv")
cat("coordinate state counts saved:", nrow(coord_counts), "states,",
    sum(coord_counts$items), "items assigned\n")

## ---- 1. Shared look -------------------------------------------------------
cap <- "Data: USBR RISE via data.gov, batch published Nov 26, 2026. Chart: Quantitative Quill."
base_theme <- theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(color = "grey30", size = 13),
        plot.caption = element_text(color = "grey40", size = 10, hjust = 0),
        plot.title.position = "plot",
        plot.margin = margin(14, 16, 10, 12))
ink <- "#1f3a5f"      # deep water blue
accent <- "#c4472e"   # rust, for the highlighted element
soft <- "#9db8cc"     # muted fill

png_width <- 10; png_height <- 5.6; png_dpi <- 200

## ---- 2. Chart 1: records by decade ----------------------------------------
dec <- fread("post1_decades2.csv")
dec[, decade_f := factor(paste0(decade, "s"),
  levels = paste0(seq(1890, 2020, by = 10), "s"))]
p1 <- ggplot(dec, aes(x = decade_f, y = records / 1e6, fill = decade_f == "2020s")) +
  geom_col(width = 0.78) +
  scale_fill_manual(values = c(`FALSE` = ink, `TRUE` = soft), guide = "none") +
  annotate("text", x = "2020s", y = max(dec$records) / 1e6 + 0.25,
           label = "partial:\nthrough Nov 2026", size = 3.4, color = "grey30", lineheight = 0.9) +
  scale_x_discrete(expand = expansion(mult = c(0.02, 0.14))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(title = "From 1,706 rows to 5.7 million per decade",
       subtitle = "Records in the USBR RISE batch by decade of measurement",
       x = NULL, y = "Records (millions)",
       caption = cap) +
  base_theme
ggsave("post1_chart_decades.png", p1, width = png_width, height = png_height, dpi = png_dpi)

## ---- 3. Chart 2: the Nov 26 metadata spike --------------------------------
spk <- fread("post1_spike.csv")
spk[, modified := as.Date(modified)]
top10 <- spk[order(-N)][1:10]
top10[, lab := format(modified, "%b %d, %Y")]
top10[, lab := factor(lab, levels = rev(lab))]  # most recent at top after coord_flip
top10[, is_nov26 := modified == "2026-11-26"]
p2 <- ggplot(top10, aes(x = lab, y = N, fill = is_nov26)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = format(N, big.mark = ",")),
            hjust = -0.15, size = 3.6, color = "grey20") +
  scale_fill_manual(values = c(`FALSE` = soft, `TRUE` = accent), guide = "none") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "One day, 1,676 datasets republished",
       subtitle = paste0("Top 10 days by USBR catalog entries modified; the daily median is 2,\n",
                         "so Nov 26 is 837x that. Jun 30, 2021 was a catalog-wide migration."),
       x = NULL, y = "Datasets modified",
       caption = cap) +
  base_theme
ggsave("post1_chart_spike.png", p2, width = png_width, height = png_height, dpi = png_dpi)

## ---- 4. Chart 3: parameter mix --------------------------------------------
par <- fread("post1_parameters2.csv")
top_par <- par[order(-records)][1:10]
# display only: collapse adjacent duplicated words from the title regex ("Calculated Calculated ...")
top_par[, par_phrase := gsub("\\b(\\w+) \\1\\b", "\\1", par_phrase)]
top_par[, par_phrase := factor(par_phrase, levels = rev(top_par$par_phrase))]
p3 <- ggplot(top_par, aes(x = par_phrase, y = records / 1e6)) +
  geom_col(fill = ink, width = 0.72) +
  geom_text(aes(label = sprintf("%.1fM", records / 1e6)),
            hjust = -0.12, size = 3.6, color = "grey20") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(title = "What USBR actually measures",
       subtitle = "Top 10 parameters by records in the batch, all 68 parameters named from catalog titles",
       x = NULL, y = "Records (millions)",
       caption = cap) +
  base_theme +
  theme(axis.text.y = element_text(size = 12))
ggsave("post1_chart_parameters.png", p3, width = png_width, height = png_height, dpi = png_dpi)

## ---- 5. Chart 4: state coverage -------------------------------------------
st <- coord_counts[state != "Texas" | items > 0]  # keep all nonzero states
st[, state := factor(state, levels = rev(st$state))]
p4 <- ggplot(st, aes(x = state, y = items)) +
  geom_col(fill = ink, width = 0.72) +
  geom_text(aes(label = items), hjust = -0.25, size = 3.6, color = "grey20") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.10))) +
  labs(title = "Where the dams are",
       subtitle = "Series per state, from each item's catalog coordinates; border-ambiguous points dropped",
       x = NULL, y = "Time series (items)",
       caption = cap) +
  base_theme
ggsave("post1_chart_states.png", p4, width = png_width, height = png_height, dpi = png_dpi)

cat("\n=== DONE ===\n")
cat("run finished:", format(Sys.time()), "\n")
