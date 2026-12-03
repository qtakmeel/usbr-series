# usbr-series

Code, derived data, and charts for the Quantitative Quill USBR water-data series (December 2026 through May 2027): 26 Wednesday question-posts and 12 Friday R tutorials built on the Bureau of Reclamation's RISE time-series catalog, as republished on November 26, 2026.

## Layout

- `scripts/` - one R script per analysis, named by post (`post1_*` = the November 26 anatomy post, `post2_*` = seasonality I), plus the download pipeline (`convert_jsonl.R`, `count_nov26.R`).
- `data/` - derived CSVs and the printed result logs each post cites. The raw batch (`usbr_nov26.csv`, 28.5 million rows, 2.8 GB) is not in this repo; pull it from RISE (see below).
- `charts/` - the published PNGs.

## Reproducing

1. Download the November 26, 2026 time-series batch from [RISE](https://data.usbr.gov/) (or via data.gov's catalog) and convert the item JSONL to one CSV with `convert_jsonl.R`.
2. Run the post's scripts in order with R 4.4.1 and data.table, e.g. for post 2: `post2_seasonality.R`, then `post2_site_timing_build.R`, then `post2_charts.R` and `post2_numbers.R`.
3. Scripts assume the batch CSV and the catalog JSON sit in the working directory; paths are set at the top of each script.

## Posts

- Post 1 (Dec 2, 2026): What is this USBR data, and what changed on November 26?
- Post 2 (Dec 9, 2026): When does the snow melt? The annual pulse in USBR flow data.

The full series calendar lives with the blog.
