#' Send a request to the BOJ Time-Series Data Search API
#'
#' Core function that constructs and dispatches a GET request to a given API
#' endpoint, then parses the response into either an R list (JSON) or a data
#' frame (CSV).
#'
#' @param endpoint Character. The API endpoint to call. One of
#'   \code{"getDataCode"}, \code{"getDataLayer"}, or \code{"getMetadata"}.
#' @param params Named list of query parameters to include in the request.
#'   \code{NULL} values are dropped automatically.
#' @param base_url Character. The base URL of the API. Defaults to
#'   \code{"https://www.stat-search.boj.or.jp/api/v1"} and should not normally
#'   need to be changed.
#'
#' @return For JSON responses, a nested R list as produced by
#'   \code{\link[jsonlite]{fromJSON}}. For CSV responses, a data frame as
#'   produced by \code{\link{read.csv}}, with \code{header = FALSE} because the
#'   BOJ CSV format contains metadata rows above the column header row.
#'
#' @keywords internal
boj_request <- function(endpoint, params,
                        base_url = "https://www.stat-search.boj.or.jp/api/v1") {
  # Strip out invalid parameters
  params       <- params[!sapply(params, is.null)]

  # Build the full URL and execute a GET request with the clean parameters
  response     <- httr::GET(paste0(base_url, "/", endpoint), query = params)

  # Extract the Content-Type header
  content_type <- response$headers$`content-type`

  # Determine if API returned JSON or CSV
  if (grepl("json", content_type)) {
    # Convert JSON to R lists
    result <- jsonlite::fromJSON(txt = rawToChar(response$content),
                                 simplifyVector = FALSE)
  } else {
    # Convert CSV to data frame
    result <- read.csv(text = rawToChar(response$content),
                       header = FALSE,
                       stringsAsFactors = FALSE)
  }

  return(result)
}

#' Retrieve time-series data by series code
#'
#' Calls the \code{/getDataCode} endpoint to retrieve one or more time-series
#' by their series codes. All series codes supplied in a single call must share
#' the same frequency. If the response exceeds the API's limit of 250 series
#' or 60,000 data points per request, use \code{start_position} to paginate
#' through the remaining results using the \code{NEXTPOSITION} value returned
#' in the previous response.
#'
#' @param code Character vector of series codes to retrieve. Do not prefix codes
#'   with the database name. All codes must belong to the same frequency.
#' @param db Character. The database name containing the requested series.
#' @param format Character. Output format, either \code{"json"} (default) or
#'   \code{"csv"}.
#' @param lang Character. Response language, either \code{"en"} for English
#'   (default) or \code{"jp"} for Japanese.
#' @param start_date Character or \code{NULL}. Start of the requested date
#'   range. The format depends on the series frequency: \code{"YYYY"} for
#'   annual, \code{"YYYYHH"} for half-yearly, \code{"YYYYQQ"} for quarterly,
#'   and \code{"YYYYMM"} for monthly, weekly, and daily series. If \code{NULL}
#'   (default), data is returned from the earliest recorded date.
#' @param end_date Character or \code{NULL}. End of the requested date range,
#'   in the same format as \code{start_date}. If \code{NULL} (default), data
#'   is returned up to the latest recorded date.
#' @param start_position Integer or \code{NULL}. The position from which to
#'   resume a search that exceeded the per-request limit. Supply the value
#'   returned in the \code{NEXTPOSITION} field of the previous response. If
#'   \code{NULL} (default), the search starts from the beginning.
#'
#' @return A nested R list (JSON) or data frame (CSV) as returned by
#'   \code{\link{boj_request}}.
#'
#' @seealso \code{\link{get_data_layer}}, \code{\link{get_metadata}},
#'   \code{\link{extract_series}}
#'
#' @examples
#' \dontrun{
#' # Retrieve two TANKAN series for 2024 Q1 through 2025 Q4
#' result <- get_data_code(
#'   code       = c("TK99F1000601GCQ01000", "TK99F2000601GCQ01000"),
#'   db         = "CO",
#'   start_date = "202401",
#'   end_date   = "202504"
#' )
#' }
get_data_code <- function(code, db, format = "json", lang = "en",
                          start_date = NULL, end_date = NULL,
                          start_position = NULL) {
  boj_request("getDataCode", list(
    format        = format,
    lang          = lang,
    db            = db,
    code          = paste(code, collapse = ","),
    startDate     = start_date,
    endDate       = end_date,
    startPosition = start_position
  ))
}

#' Retrieve time-series data by layer
#'
#' Calls the \code{/getDataLayer} endpoint to retrieve time-series data for
#' all series that match a given hierarchical layer specification within a
#' database. Layers organise series in a five-level tree structure; specifying
#' Layer 1 is mandatory, while Layers 2 to 5 are optional. Use a wildcard
#' \code{"*"} to match all items at a given level. If the number of matching
#' series exceeds 1,250, the API returns an error; narrow the layer
#' specification or split the request across multiple calls. If the response
#' exceeds 250 series or 60,000 data points, use \code{start_position} to
#' paginate using the \code{NEXTPOSITION} value from the previous response.
#'
#' @param db Character. The database name to search within.
#' @param frequency Character. The frequency abbreviation for the series to
#'   retrieve. One of \code{"CY"} (calendar year), \code{"FY"} (fiscal year),
#'   \code{"CH"} (calendar half-year), \code{"FH"} (fiscal half-year),
#'   \code{"Q"} (quarterly), \code{"M"} (monthly), \code{"W"} (weekly), or
#'   \code{"D"} (daily). All series in a single request must share the same
#'   frequency.
#' @param layer Integer or character vector specifying the layer values to
#'   filter by. Supply one value per layer level required, e.g.
#'   \code{c(1, 1, 1)} to filter to Layer 1 = 1, Layer 2 = 1, Layer 3 = 1.
#'   Use \code{"*"} as a wildcard to include all items at a level. Layer 1 is
#'   mandatory; Layers 2 to 5 are optional.
#' @param format Character. Output format, either \code{"json"} (default) or
#'   \code{"csv"}.
#' @param lang Character. Response language, either \code{"en"} for English
#'   (default) or \code{"jp"} for Japanese.
#' @param start_date Character or \code{NULL}. Start of the requested date
#'   range. See \code{\link{get_data_code}} for format details by frequency.
#'   If \code{NULL} (default), data is returned from the earliest recorded
#'   date.
#' @param end_date Character or \code{NULL}. End of the requested date range,
#'   in the same format as \code{start_date}. If \code{NULL} (default), data
#'   is returned up to the latest recorded date.
#' @param start_position Integer or \code{NULL}. The position from which to
#'   resume a paginated search. Unlike \code{\link{get_data_code}}, position
#'   here is based on the global sequence number of series within the database
#'   (sorted by Layer 1 through Layer 5), not the order of codes in the
#'   request. Supply the value from \code{NEXTPOSITION} in the previous
#'   response. If \code{NULL} (default), the search starts from the beginning.
#'
#' @return A nested R list (JSON) or data frame (CSV) as returned by
#'   \code{\link{boj_request}}.
#'
#' @seealso \code{\link{get_data_code}}, \code{\link{get_metadata}},
#'   \code{\link{extract_series}}
#'
#' @examples
#' \dontrun{
#' # Retrieve monthly Balance of Payments series at layer 1,1,1
#' result <- get_data_layer(
#'   db         = "BP01",
#'   frequency  = "M",
#'   layer      = c(1, 1, 1),
#'   format     = "csv",
#'   start_date = "202504",
#'   end_date   = "202509"
#' )
#' }
get_data_layer <- function(db, frequency, layer, format = "json", lang = "en",
                           start_date = NULL, end_date = NULL,
                           start_position = NULL) {
  boj_request("getDataLayer", list(
    format        = format,
    lang          = lang,
    db            = db,
    frequency     = frequency,
    layer         = paste(layer, collapse = ","),
    startDate     = start_date,
    endDate       = end_date,
    startPosition = start_position
  ))
}

#' Retrieve metadata for a database
#'
#' Calls the \code{/getMetadata} endpoint to retrieve metadata for all series
#' in a given database. Metadata includes series codes, series names,
#' frequency, statistical category, layer information, recorded start and end
#' dates, and notes. Metadata files are updated daily by the BOJ. This
#' function is particularly useful for discovering series codes and layer
#' structures before constructing calls to \code{\link{get_data_code}} or
#' \code{\link{get_data_layer}}.
#'
#' @param db Character. The database name for which to retrieve metadata.
#' @param format Character. Output format, either \code{"json"} (default) or
#'   \code{"csv"}.
#' @param lang Character. Response language, either \code{"en"} for English
#'   (default) or \code{"jp"} for Japanese.
#'
#' @return A nested R list (JSON) or data frame (CSV) as returned by
#'   \code{\link{boj_request}}.
#'
#' @seealso \code{\link{get_data_code}}, \code{\link{get_data_layer}}
#'
#' @examples
#' \dontrun{
#' # Retrieve metadata for the Foreign Exchange Rates database as CSV
#' meta <- get_metadata(db = "FM08", format = "csv")
#' }
get_metadata <- function(db, format = "json", lang = "en") {
  boj_request("getMetadata", list(
    format = format,
    lang   = lang,
    db     = db
  ))
}

#' Helper function to extract a tidy data frame from a JSON response
#'
#' Parses the \code{RESULTSET} of a JSON response from
#' \code{\link{get_data_code}} or \code{\link{get_data_layer}} into a tidy
#' data frame with one row per observation. Raises an error immediately if the
#' API returned a non-200 status code.
#'
#' @param response A nested R list as returned by \code{\link{get_data_code}}
#'   or \code{\link{get_data_layer}} when \code{format = "json"}. Must contain
#'   top-level fields \code{STATUS}, \code{MESSAGE}, and \code{RESULTSET}.
#'
#' @return A data frame with one row per observation and the following columns:
#'   \describe{
#'     \item{series_code}{Character. The unique series identifier, without the
#'       database name prefix.}
#'     \item{name}{Character. The English name of the time series.}
#'     \item{unit}{Character. The unit of measurement (e.g.
#'       \code{"100 million yen"}, \code{"% points"}).}
#'     \item{frequency}{Character. The data frequency as returned by the API
#'       (e.g. \code{"QUARTERLY"}, \code{"MONTHLY"}).}
#'     \item{date}{Character. The observation period in the API's period format
#'       (e.g. \code{"202401"} for Q1 2024 or January 2024).}
#'     \item{value}{Numeric. The observation value. \code{NULL} entries
#'       returned by the API for missing observations become \code{NA}.}
#'   }
#'
#' @seealso \code{\link{get_data_code}}, \code{\link{get_data_layer}}
#'
#' @examples
#' \dontrun{
#' response <- get_data_code(
#'   code       = c("TK99F1000601GCQ01000", "TK99F2000601GCQ01000"),
#'   db         = "CO",
#'   start_date = "202401",
#'   end_date   = "202504"
#' )
#' df <- extract_series(response)
#' }
extract_series <- function(response) {
  # Check if API returned a success status code
  if (response$STATUS != 200) {
    # If not, halt execution with the API's error message
    stop(paste("API error:", response$MESSAGE))
  }

  # Iterate over each series and row-bind the results into a single data frame
  do.call(rbind, lapply(response$RESULTSET, function(s) {
    data.frame(
      series_code = s$SERIES_CODE,
      name        = s$NAME_OF_TIME_SERIES,
      unit        = s$UNIT,
      frequency   = s$FREQUENCY,
      date        = unlist(s$VALUES$SURVEY_DATES),
      value       = as.numeric(unlist(s$VALUES$VALUES)),
      stringsAsFactors = FALSE
    )
  }))
}
