default_base_url <- "https://microdata.gov.in/NADA/index.php/api"

base_url <- function() getOption("mospiunitdata.base_url", default_base_url)

#' Get your MoSPI API key
#'
#' Reads the key from the `MOSPI_API_KEY` environment variable, so that it does
#' not have to appear in your scripts. All other functions use this by default.
#'
#' To get a key, sign in at <https://microdata.gov.in>, open your profile and
#' generate one. Then put `MOSPI_API_KEY=your-key` in your `.Renviron` file and
#' restart R.
#'
#' @return The API key, as a string. An error if it is not set.
#' @export
#' @examples
#' \dontrun{
#' Sys.setenv(MOSPI_API_KEY = "your-key")
#' mospi_key()
#' }
mospi_key <- function() {
  key <- Sys.getenv("MOSPI_API_KEY")
  if (!nzchar(key)) {
    stop("No API key found. Set the MOSPI_API_KEY environment variable or ",
         "pass `api_key`. Get a key at https://microdata.gov.in.",
         call. = FALSE)
  }
  key
}

check_string <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop("`", name, "` must be a single non-empty string.", call. = FALSE)
  }
  invisible(x)
}

# The portal sometimes answers 401 to a valid key, so 401 is retried too.
retry_statuses <- c(401L, 429L, 500L, 502L, 503L, 504L)

api_request <- function(path, api_key, query = list(), base = base_url()) {
  if (!is.null(api_key)) check_string(api_key, "api_key")
  delay <- getOption("mospiunitdata.retry_delay", 3)
  req <- httr2::request(paste0(base, "/", path))
  if (!is.null(api_key)) {
    req <- httr2::req_headers(req, `X-API-KEY` = api_key,
                              .redact = "X-API-KEY")
  }
  req <- httr2::req_user_agent(req, "mospiunitdata (R package)")
  req <- httr2::req_options(req, connecttimeout = 30)
  req <- httr2::req_retry(
    req,
    max_tries = 4,
    is_transient = function(resp) httr2::resp_status(resp) %in% retry_statuses,
    backoff = function(attempt) delay * attempt
  )
  req <- httr2::req_error(req, body = error_hint)
  do.call(httr2::req_url_query, c(list(req), query))
}

error_hint <- function(resp) {
  if (httr2::resp_status(resp) %in% c(401L, 403L)) {
    "The portal did not accept the request. Check your API key."
  }
}

api_json <- function(path, api_key, query = list()) {
  resp <- httr2::req_perform(api_request(path, api_key, query))
  # check_type = FALSE: do not depend on the Content-Type the portal sends.
  tryCatch(
    httr2::resp_body_json(resp, check_type = FALSE),
    error = function(e) {
      stop("The portal did not return valid JSON.", call. = FALSE)
    }
  )
}

# Turn a list of records into a data frame. Fields may be missing or null in
# some records; fields that hold nested values become list columns.
records_to_df <- function(records) {
  fields <- unique(unlist(lapply(records, names)))
  cols <- lapply(fields, function(field) {
    values <- lapply(records, function(r) {
      if (length(r[[field]]) == 0L) NA else r[[field]]
    })
    simple <- all(vapply(values, function(v) is.atomic(v) && length(v) == 1L,
                         logical(1)))
    if (simple) unlist(values) else I(values)
  })
  names(cols) <- fields
  out <- structure(cols, class = "data.frame",
                   row.names = seq_along(records))
  if (is.null(fields)) names(out) <- character()
  out
}
