options(stringsAsFactors = FALSE)
files <- c("usbr","nps","fws","blm","bia","boem","bsee","onrr","doios","osmre","usgs")
dir <- "C:/Users/qanit/Documents/R Programming/doi-data"
results <- data.frame(bureau=character(), datasets=numeric(), modified_1126=numeric())
for (b in files) {
  f <- file.path(dir, paste0(b, "-data.json"))
  txt <- paste(readLines(f, warn=FALSE, encoding="UTF-8"), collapse=" ")
  n_ds <- sum(gregexpr('"accessLevel"', txt, perl=TRUE)[[1]] > 0)
  n_mod <- sum(gregexpr('"modified"\\s*:\\s*"2026-11-26', txt, perl=TRUE)[[1]] > 0)
  results <- rbind(results, data.frame(bureau=b, datasets=n_ds, modified_1126=n_mod))
}
print(results, row.names=FALSE)
cat("TOTAL datasets:", sum(results$datasets), "\n")
cat("TOTAL modified on 2026-11-26:", sum(results$modified_1126), "\n")
cat("\nUSBR modified-by-day, Nov 18-28:\n")
usbr <- paste(readLines(file.path(dir, "usbr-data.json"), warn=FALSE, encoding="UTF-8"), collapse=" ")
for (d in 18:28) {
  day <- sprintf("2026-11-%02d", d)
  n <- sum(gregexpr(paste0('"modified"\\s*:\\s*"', day), usbr, perl=TRUE)[[1]] > 0)
  cat(day, n, "\n")
}
