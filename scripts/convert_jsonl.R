# convert_jsonl.R: combine all item_*.jsonl into one tidy CSV
# Run: Rscript convert_jsonl.R
library(jsonlite)
library(data.table)

dir <- "C:/Users/qanit/Documents/R Programming/doi-data"
raw <- file.path(dir, "raw")
out <- file.path(dir, "usbr_nov26.csv")

files <- list.files(raw, pattern = "^item_.*\\.jsonl$", full.names = TRUE)
cat("Files found:", length(files), "\n")

t0 <- Sys.time()
header_written <- file.exists(out)
nrow_total <- 0

for (i in seq_along(files)) {
  item_id <- as.integer(sub("^item_|\\.jsonl$", "", basename(files[i])))
  con <- file(files[i], open = "r")
  dt <- stream_in(con, verbose = FALSE)
  close(con)

  if (is.null(dt) || nrow(dt) == 0) next
  setDT(dt)
  dt[, itemId := item_id]  # authoritative id from the filename

  # keep the useful columns, tolerant of missing ones
  keep <- intersect(c("itemId", "locationId", "parameterId", "sourceCode",
                      "dateTime", "result", "status", "createDate", "updateDate"),
                    names(dt))
  dt <- dt[, keep, with = FALSE]
  dt[, result_num := suppressWarnings(as.numeric(result))]

  fwrite(dt, out, append = header_written)
  header_written <- TRUE
  nrow_total <- nrow_total + nrow(dt)
  if (i %% 100 == 0) {
    cat(sprintf("%d / %d files, %d rows, %.1f min elapsed\n",
                i, length(files), nrow_total, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
}

cat(sprintf("DONE: %d rows written to %s in %.1f min\n",
            nrow_total, out, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
