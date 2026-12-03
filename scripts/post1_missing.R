# post1_missing.R -- Post 1 missingness first look: how complete is the batch?
# Column-level NA/blank counts, then by source system and top parameters.
# (Amelia::missmap needs the full matrix in memory; at 28.5M rows the same
# picture is computed exactly here with data.table and charted with ggplot.)
# Outputs: post1_missing_results.txt, post1_missing_cols.csv,
#          post1_missing_source.csv, post1_missing_params.csv,
#          post1_chart_missing_source.png, post1_chart_missing_params.png

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

setwd("C:/Users/qanit/Documents/R Programming/doi-data")

con <- file("post1_missing_results.txt", open = "wt")
sink(con, split = TRUE)
on.exit({ sink(); close(con) }, add = TRUE)

cat("=== POST 1 MISSINGNESS FIRST LOOK ===\n")
cat("run started:", format(Sys.time()), "\n\n")

cat("Loading usbr_nov26.csv (selected columns) ...\n")
cols <- c("locationId", "parameterId", "sourceCode", "dateTime",
          "result", "result_num", "status", "createDate", "updateDate")
dt <- fread("usbr_nov26.csv", select = cols)
cat("rows:", format(nrow(dt), big.mark = ","), "\n\n")

## ---- 1. Column-level completeness -----------------------------------------
blank_or_na <- function(x) sum(is.na(x)) + sum(!is.na(x) & trimws(x) == "")
col_tab <- data.table(
  column = names(dt),
  missing = vapply(dt, blank_or_na, integer(1))
)
col_tab[, pct := round(100 * missing / nrow(dt), 2)]
col_tab <- col_tab[order(-pct)]
fwrite(col_tab, "post1_missing_cols.csv")
cat("== Column-level missing/blank ==\n")
print(col_tab)

## ---- 2. By source system ---------------------------------------------------
src <- dt[, .(
  rows = .N,
  missing_result_num = sum(is.na(result_num)),
  blank_result = sum(is.na(result) | trimws(result) == ""),
  blank_status = sum(is.na(status) | trimws(status) == ""),
  provisional = sum(!is.na(status) & grepl("provisional", status, ignore.case = TRUE))
), by = sourceCode][order(-rows)]
src[, `:=`(
  pct_missing_num = round(100 * missing_result_num / rows, 1),
  pct_blank_status = round(100 * blank_status / rows, 1),
  pct_provisional = round(100 * provisional / rows, 1)
)]
fwrite(src, "post1_missing_source.csv")
cat("\n== By source system ==\n")
print(src)

cat("\nDistinct status values (top 10):\n")
print(dt[, .N, by = status][order(-N)][1:10])

## ---- 3. By parameter (top 10 by records) ----------------------------------
ptop <- dt[, .N, by = parameterId][order(-N)][1:10]
prm <- dt[parameterId %in% ptop$parameterId,
          .(rows = .N, missing_result_num = sum(is.na(result_num))),
          by = parameterId]
prm[, pct_missing := round(100 * missing_result_num / rows, 1)]
setorder(prm, -rows)
fwrite(prm, "post1_missing_params.csv")
cat("\n== Missing result_num by top-10 parameters ==\n")
print(prm)

## ---- 4. Charts -------------------------------------------------------------
cap <- "Data: USBR RISE via data.gov, batch published Nov 26, 2026. Chart: Quantitative Quill."
base_theme <- theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 17),
        plot.subtitle = element_text(color = "grey30", size = 13),
        plot.caption = element_text(color = "grey40", size = 10, hjust = 0),
        plot.title.position = "plot",
        plot.margin = margin(14, 16, 10, 12))
ink <- "#1f3a5f"; accent <- "#c4472e"; soft <- "#9db8cc"

# Chart A: completeness profile by source system (grouped percentages)
sm <- melt(src[, .(sourceCode, rows,
                   `Missing result_num` = pct_missing_num,
                   `Blank status` = pct_blank_status,
                   `Provisional` = pct_provisional)],
           id.vars = c("sourceCode", "rows"),
           variable.name = "measure", value.name = "pct")
sm[, sourceCode := factor(sourceCode, levels = rev(src$sourceCode))]
sm[, measure := factor(measure, levels = c("Missing result_num", "Blank status", "Provisional"))]
pal <- c("Missing result_num" = accent, "Blank status" = soft, "Provisional" = ink)
pA <- ggplot(sm, aes(x = sourceCode, y = pct, fill = measure)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.68) +
  geom_text(aes(label = paste0(pct, "%")),
            position = position_dodge(width = 0.7), hjust = -0.15, size = 3.2, color = "grey20") +
  scale_fill_manual(values = pal, name = NULL) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(title = "How complete each source system is",
       subtitle = "Share of rows by source: numeric value missing, status left blank, or flagged provisional",
       x = NULL, y = "Percent of rows",
       caption = cap) +
  base_theme +
  theme(legend.position = "top")
ggsave("post1_chart_missing_source.png", pA, width = 10, height = 5.6, dpi = 200)

# Chart B: missing result_num by top-10 parameters
plab <- fread("post1_parameters2.csv")
prm <- merge(prm, plab[, .(parameterId, par_phrase)], by = "parameterId", all.x = TRUE)
prm[, par_phrase := gsub("\\b(\\w+) \\1\\b", "\\1", par_phrase)]
prm[is.na(par_phrase), par_phrase := paste0("parameter ", parameterId)]
prm[, par_phrase := factor(par_phrase, levels = rev(prm$par_phrase))]
pB <- ggplot(prm, aes(x = par_phrase, y = pct_missing)) +
  geom_col(fill = ink, width = 0.68) +
  geom_text(aes(label = paste0(pct_missing, "%")),
            hjust = -0.15, size = 3.4, color = "grey20") +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(title = "Where the numeric values are missing",
       subtitle = "Rows with no result_num, among the 10 largest parameters by records",
       x = NULL, y = "Percent of rows missing result_num",
       caption = cap) +
  base_theme +
  theme(axis.text.y = element_text(size = 12))
ggsave("post1_chart_missing_params.png", pB, width = 10, height = 5.6, dpi = 200)

cat("\n=== DONE ===\n")
cat("run finished:", format(Sys.time()), "\n")
