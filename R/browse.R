ask <- function(prompt) trimws(readline(prompt))

#' Browse and download datasets interactively
#'
#' Shows the datasets page by page and downloads the one you pick.
#'
#' @inheritParams download_file
#' @return The paths of the downloaded files, invisibly.
#' @export
#' @examples
#' \dontrun{
#' browse_datasets("data")
#' }
browse_datasets <- function(folder_path, api_key = mospi_key()) {
  if (!is_interactive()) {
    stop("`browse_datasets()` needs an interactive R session. ",
         "Use `download_dataset()` in scripts.", call. = FALSE)
  }
  page <- 1
  repeat {
    result <- fetch_page(page, api_key)
    rows <- records_to_df(result$rows)
    pages <- page_count(result)
    cat(sprintf("%s: %s\n", rows$id, rows$title), sep = "")
    answer <- ask(sprintf(
      "Page %d of %d. Dataset number, n for next page, q to quit: ",
      as.integer(page), as.integer(pages)
    ))
    if (tolower(answer) == "q") return(invisible(character()))
    if (tolower(answer) == "n") {
      if (page >= pages) {
        message("This is the last page.")
      } else {
        page <- page + 1
      }
      next
    }
    i <- match(answer, as.character(rows$id))
    if (is.na(i)) {
      message("'", answer, "' is not a dataset number on this page.")
      next
    }
    return(invisible(
      download_dataset(rows$idno[[i]], folder_path, api_key = api_key)
    ))
  }
}

is_interactive <- function() interactive()
