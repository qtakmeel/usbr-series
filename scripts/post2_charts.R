# post2_charts.R -- Post 2 figures: the snowmelt pulse at Lucky Peak,
# pulse timing by state, seasonal fingerprints by flow class, and the
# snow-vs-rain classification rule.
# Reads: post2_climatology.csv, post2_site_timing.csv, post1_item_map.csv,
#        usbr-data.json
# Outputs: post2_chart_pulse.png, post2_chart_timing.png,
#          post2_chart_fingerprints.png, post2_chart_class.png

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(ggplot2)
})

setwd("C:/Users/qanit/Documents/R Programming/doi-data")

cat("run started:", format(Sys.time()), "\n")

## ---- 0. Shared look (same as Post 1) --------------------------------------
cap_base <- "Data: USBR RISE via data.gov, batch published Nov 26, 2026."
base_theme <- theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(color = "grey30", size = 13),
        plot.caption = element_text(color = "grey40", size = 10, hjust = 0),
        plot.title.position = "plot",
        plot.margin = margin(14, 16, 10, 12))
ink <- "#1f3a5f"      # deep water blue
accent <- "#c4472e"   # rust, for the highlighted element
soft <- "#9db8cc"     # muted fill
mid  <- "#5f7f99"     # between ink and soft

png_width <- 10; png_height <- 5.6; png_dpi <- 200

month_starts <- c(1, 32, 61, 92, 122, 153, 183, 214, 245, 275, 306, 337)
month_labs <- month.abb

## ---- 1. Chart 1: the pulse at Lucky Peak -----------------------------------
clim <- fread("post2_climatology.csv")
hero <- clim[locationId == 7189 & parameterId == 1815 & sourceCode == "CPNHydromet"]
setorder(hero, doy_cal)
stopifnot(nrow(hero) > 300)

# exact catalog title for this series
map <- fread("post1_item_map.csv")
hero_item <- map[locationId == 7189 & parameterId == 1815 & sourceCode == "CPNHydromet", itemId][1]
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
  title = ds$title
)
hero_title <- catalog[itemId == hero_item, title][1]
hero_title <- sub(" Time Series Data$", "", hero_title)
hero_title <- gsub("\\b(\\w+) \\1\\b", "\\1", hero_title)
cat("hero series:", hero_title, "\n")

peak_doy <- hero[which.max(q_median), doy_cal]
peak_date <- as.IDate("2023-01-01") + (peak_doy - 1L)
peak_lab <- format(peak_date, "%B %d")
cat("median peak day-of-year:", peak_doy, "->", peak_lab, "\n")

p1 <- ggplot(hero, aes(x = doy_cal)) +
  geom_rect(aes(xmin = 91, xmax = 183, ymin = 0.5, ymax = Inf),
            fill = soft, alpha = 0.14) +
  geom_ribbon(aes(ymin = q_p25, ymax = q_p75), fill = soft, alpha = 0.45,
              color = NA) +
  geom_line(aes(y = q_median), color = ink, linewidth = 0.9) +
  annotate("text", x = 137, y = max(hero$q_p75) * 1.6,
           label = "Apr-Jul", color = mid, size = 4, fontface = "bold") +
  annotate("point", x = peak_doy, y = hero[which.max(q_median), q_median],
           color = accent, size = 2.4) +
  scale_x_continuous(breaks = month_starts, labels = month_labs,
                     expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_log10(labels = function(v) format(v, big.mark = ","),
                expand = expansion(mult = c(0.02, 0.06))) +
  labs(title = "The pulse at Lucky Peak",
       subtitle = paste0("Median daily unregulated inflow, 127 water years (1896-2026).\n",
                         "Ribbon: the middle half of years. Shaded: April-July, when the snow melts."),
       x = NULL, y = "Inflow, cubic feet per second (log scale)",
       caption = paste0(cap_base, " Site: Lucky Peak Dam (LUC). Chart: Quantitative Quill.")) +
  base_theme
ggsave("post2_chart_pulse.png", p1, width = png_width, height = png_height, dpi = png_dpi)
cat("chart 1 saved\n")

## ---- 2. Chart 2: timing by state -------------------------------------------
st <- fread("post2_site_timing.csv")
st[, com_date := as.Date(com_date)]
st[, peak_date := as.Date(peak_date)]
st20 <- st[n_years >= 20 & !is.na(state)]
bystate <- st20[, .(sites = .N,
                    com_med = median(com_date),
                    aprjul = median(aprjul_med)), by = state][order(com_med)]
bystate[, state := factor(state, levels = rev(state))]

rho <- round(cor(st20[!is.na(lat), .(lat, com = as.numeric(com_date))],
                 method = "spearman")[1, 2], 2)

p2 <- ggplot(bystate, aes(x = com_med, y = state, color = aprjul, size = sites)) +
  geom_point() +
  geom_text(aes(label = format(com_med, "%b %d")), hjust = -0.55, size = 3.2,
            color = "grey25", show.legend = FALSE) +
  scale_color_gradient(low = soft, high = ink,
                       name = "Apr-Jul share\nof annual flow") +
  scale_size_continuous(range = c(2.5, 6.5), name = "Sites (20+ yrs)",
                        breaks = c(5, 20, 53)) +
  scale_x_date(date_breaks = "1 week", date_labels = "%b %d",
               limits = as.Date(c("2024-03-20", "2024-06-08"))) +
  labs(title = "The pulse moves with the basin, not the map",
       subtitle = paste0("Median center-of-mass date of annual flow, sites with 20+ years.\n",
                         "Latitude barely predicts it (Spearman rho = ", rho, "); the mountains do."),
       x = "Median center-of-mass date (any year, shown 2024)", y = NULL,
       caption = paste0(cap_base, " Center of mass: day half the year's flow has passed. Chart: Quantitative Quill.")) +
  base_theme +
  theme(axis.text.y = element_text(size = 12))
ggsave("post2_chart_timing.png", p2, width = png_width, height = png_height, dpi = png_dpi)
cat("chart 2 saved\n")

## ---- 3. Chart 3: seasonal fingerprints by class ----------------------------
cls <- st[n_years >= 20, .(locationId, parameterId, sourceCode, flow_class)]
cj <- merge(clim, cls, by = c("locationId", "parameterId", "sourceCode"))
cj[, q_rel := q_median / mean(q_median, na.rm = TRUE),
   by = .(locationId, parameterId, sourceCode)]
fp <- cj[, .(q_rel_med = median(q_rel, na.rm = TRUE),
             n_sites = uniqueN(locationId)),
         by = .(flow_class, doy_cal)]
fp[, flow_class := factor(flow_class,
                          levels = c("snowmelt-dominated", "mixed", "winter-dominated"))]
cls_cols <- c("snowmelt-dominated" = ink, "mixed" = mid, "winter-dominated" = accent)

p3 <- ggplot(fp, aes(x = doy_cal, y = q_rel_med, color = flow_class)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "grey70", linewidth = 0.4) +
  geom_line(linewidth = 1.0) +
  scale_x_continuous(breaks = month_starts, labels = month_labs,
                     expand = expansion(mult = c(0.01, 0.01))) +
  scale_color_manual(values = cls_cols, name = NULL) +
  labs(title = "Three seasonal personalities",
       subtitle = paste0("Median seasonal curve across sites with 20+ years, each site's flow\n",
                         "divided by its own average. Snowmelt sites: 120. Mixed: 56. Winter: 3."),
       x = NULL, y = "Flow relative to the site's year-round average",
       caption = paste0(cap_base, " Class rule: Apr-Jul share of annual flow, 0.50 / 0.30 cutoffs. Chart: Quantitative Quill.")) +
  base_theme
ggsave("post2_chart_fingerprints.png", p3, width = png_width, height = png_height, dpi = png_dpi)
cat("chart 3 saved\n")

## ---- 4. Chart 4: the classification rule -----------------------------------
s20 <- st[n_years >= 20 & !is.na(aprjul_med) & !is.na(djf_med)]
s20[, flow_class := factor(flow_class,
                           levels = c("snowmelt-dominated", "mixed", "winter-dominated"))]
p4 <- ggplot(s20, aes(x = aprjul_med, y = djf_med, color = flow_class)) +
  geom_vline(xintercept = c(0.30, 0.50), linetype = "dashed", color = "grey70",
             linewidth = 0.4) +
  geom_point(size = 2.2, alpha = 0.85) +
  scale_color_manual(values = cls_cols, name = NULL) +
  annotate("text", x = 0.40, y = max(s20$djf_med) * 1.02,
           label = "the mixed band", color = "grey45", size = 3.6) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0.02, 0.04))) +
  scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0.02, 0.10))) +
  labs(title = "How to tell a snow river from a rain river",
       subtitle = paste0("Each point is one site with 20+ years. Horizontal: share of annual flow\n",
                         "arriving April-July. Vertical: share arriving December-February."),
       x = "April-July share of annual flow",
       y = "December-February share of annual flow",
       caption = paste0(cap_base, " Dashed lines: the 0.50 and 0.30 cutoffs. Chart: Quantitative Quill.")) +
  base_theme
ggsave("post2_chart_class.png", p4, width = png_width, height = png_height, dpi = png_dpi)
cat("chart 4 saved\n")

cat("\n=== DONE ===\n")
cat("run finished:", format(Sys.time()), "\n")
