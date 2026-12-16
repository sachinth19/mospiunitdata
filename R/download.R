# File names come from the server, so keep only the last part of the path.
safe_name <- function(name) {
  out <- basename(gsub("\\", "/", name, fixed = TRUE))
  if (out %in% c("", ".", "..")) {
    stop("The portal gave an unusable file name: '", name, "'.", call. = FALSE)
  }
  out
}

fetch_file <- function(dataset_id, name, token, folder_path, overwrite,
                       api_key) {
  dest <- file.path(folder_path, safe_name(name))
  if (file.exists(dest) && !overwrite) {
    message("Already there, skipped: ", dest)
    return(dest)
  }
  # Stream to a temporary name, so a broken download never looks complete.
  part <- paste0(dest, ".part")
  on.exit(unlink(part))
  path <- paste0("fileslist/download/", utils::URLencode(dataset_id), "/",
                 token)
  req <- api_request(path, api_key)
  if (interactive()) req <- httr2::req_progress(req)
  httr2::req_perform(req, path = part)
  if (file.exists(dest)) unlink(dest)
  if (!file.rename(part, dest)) {
    stop("Could not write '", dest, "'.", call. = FALSE)
  }
  record_download(dataset_id, dest)
  message("Downloaded: ", dest)
  dest
}

make_folder <- function(folder_path) {
  check_string(folder_path, "folder_path")
  dir.create(folder_path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(folder_path)) {
    stop("Could not create folder '", folder_path, "'.", call. = FALSE)
  }
}

#' Download one file from a dataset
#'
#' @inheritParams list_files
#' @param file_name Name of the file, as given by [list_files()].
#' @param folder_path Folder to save into. Created if it does not exist.
#' @param overwrite Download again if the file is already in the folder?
#' @return The path of the file, invisibly.
#' @export
#' @examples
#' \dontrun{
#' download_file("DDI-IND-NSO-ASI-2020-21", "ASI_DATA_2020_21_CSV.zip", "data")
#' }
download_file <- function(dataset_id, file_name, folder_path,
                          overwrite = FALSE, api_key = mospi_key()) {
  check_string(file_name, "file_name")
  files <- list_files(dataset_id, api_key)
  i <- match(file_name, files$name)
  if (is.na(i)) {
    stop("No file '", file_name, "' in dataset '", dataset_id,
         "'. Available files: ", paste(files$name, collapse = ", "),
         call. = FALSE)
  }
  make_folder(folder_path)
  invisible(fetch_file(dataset_id, file_name, files$base64[[i]], folder_path,
                       overwrite, api_key))
}

#' Download all files in a dataset
#'
#' If one file fails, the function gives a warning and goes on to the next.
#' Run it again to fetch only the files that are missing.
#'
#' @inheritParams download_file
#' @param overwrite Download again the files that are already in the folder?
#' @return The paths of the files that are now in the folder, invisibly.
#' @export
#' @examples
#' \dontrun{
#' download_dataset("DDI-IND-NSO-ASI-2020-21", "data")
#' }
download_dataset <- function(dataset_id, folder_path, overwrite = FALSE,
                             api_key = mospi_key()) {
  files <- list_files(dataset_id, api_key)
  if (nrow(files) == 0) {
    message("No files found for dataset '", dataset_id, "'.")
    return(invisible(character()))
  }
  make_folder(folder_path)
  paths <- lapply(seq_len(nrow(files)), function(i) {
    tryCatch(
      fetch_file(dataset_id, files$name[[i]], files$base64[[i]], folder_path,
                 overwrite, api_key),
      error = function(e) {
        warning("Could not download '", files$name[[i]], "': ",
                conditionMessage(e), call. = FALSE)
        NULL
      }
    )
  })
  invisible(as.character(unlist(paths)))
}
