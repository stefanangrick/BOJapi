# BOJapi

An unofficial, early-stage R implementation of the [Bank of Japan Time-Series Data Search API](https://www.boj.or.jp/en/statistics/outline/notice_2026/not260218a.htm), introduced by the BOJ in February 2026.

> **Work in progress.** This is a bare-bones script, not a package. Expect
> breaking changes, missing features, and rough edges.

## Dependencies

```r
install.packages(c("httr", "jsonlite"))
```

## Usage

Source the file directly, then call any of the three endpoint wrappers.

```r
source("BOJapi.R")

# Retrieve series by code
result <- get_data_code(
  code       = c("TK99F1000601GCQ01000", "TK99F2000601GCQ01000"),
  db         = "CO",
  start_date = "202401",
  end_date   = "202504"
)

# Parse the JSON response into a tidy data frame
df <- extract_series(result)

# Retrieve series by hierarchical layer
layer_result <- get_data_layer(
  db        = "BP01",
  frequency = "M",
  layer     = c(1, 1, 1),
  start_date = "202504",
  end_date   = "202509"
)

# Retrieve metadata for a database
meta <- get_metadata(db = "FM08", format = "csv")
```

For full details refer to the [BOJ API User Manual](https://www.stat-search.boj.or.jp/info/api_manual_en.pdf) and the inline documentation in `BOJapi.R`.

## Note

This project is not officially related to or endorsed by the Bank of Japan.
Data retrieved through this script is subject to the [BOJ API terms of use](https://www.stat-search.boj.or.jp/info/api_notice_en.pdf).
