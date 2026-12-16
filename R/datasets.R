fetch_page <- function(page, api_key) {
  result <- api_json("listdatasets", api_key, list(page = page))$result
  if (is.null(result$rows)) {
    stop("Unexpected reply from the portal: no dataset list in it.",
         call. = FALSE)
  }
  result
}

page_count <- function(result) {
  ceiling(as.numeric(result$total) / as.numeric(result$limit))
}

cache <- new.env(parent = emptyenv())

all_datasets <- function(api_key, refresh = FALSE) {
  force(api_key)
  slot <- base_url()
  if (refresh || is.null(cache[[slot]])) {
    first <- fetch_page(1, api_key)
    rows <- first$rows
    for (p in seq_len(page_count(first))[-1]) {
      rows <- c(rows, fetch_page(p, api_key)$rows)
    }
    cache[[slot]] <- records_to_df(rows)
  }
  cache[[slot]]
}

#' List datasets
#'
#' @param query Optional text to look for in dataset titles. Case is ignored.
#'   The match is done on your computer, after the list is fetched.
#' @param page Page number to fetch. `NULL`, the default, fetches all pages.
#' @param api_key Your API key. See [mospi_key()].
#' @param refresh Fetch the full list again? It is otherwise kept for the rest
#'   of the R session, so repeated searches are fast.
#' @return A data frame with one row per dataset. The `idno` column holds the
#'   ID that the other functions take as `dataset_id`.
#' @export
#' @examples
#' \dontrun{
#' datasets <- list_datasets(query = "labour force")
#' datasets[, c("id", "idno", "title")]
#' }
list_datasets <- function(query = NULL, page = NULL, api_key = mospi_key(),
                          refresh = FALSE) {
  if (!is.null(query)) check_string(query, "query")
  if (!is.null(page) &&
      (!is.numeric(page) || length(page) != 1L || is.na(page) || page < 1)) {
    stop("`page` must be a single positive number.", call. = FALSE)
  }

  out <- if (is.null(page)) {
    all_datasets(api_key, refresh)
  } else {
    records_to_df(fetch_page(page, api_key)$rows)
  }
  if (!is.null(query) && nrow(out) > 0) {
    hit <- grepl(tolower(query), tolower(out$title), fixed = TRUE)
    out <- out[hit, , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}

#' List the files in a dataset
#'
#' @param dataset_id The dataset's `idno`, such as `"DDI-IND-NSO-ASI-2020-21"`.
#' @inheritParams list_datasets
#' @return A data frame with one row per file, including its `name`.
#' @export
#' @examples
#' \dontrun{
#' list_files("DDI-IND-NSO-ASI-2020-21")
#' }
list_files <- function(dataset_id, api_key = mospi_key()) {
  check_string(dataset_id, "dataset_id")
  path <- paste0("datasets/", utils::URLencode(dataset_id), "/fileslist")
  records_to_df(api_json(path, api_key)$files)
}
