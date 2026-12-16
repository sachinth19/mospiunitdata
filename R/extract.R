#' Extract a downloaded archive
#'
#' Zip files need nothing extra. Other types, such as `.rar` and `.7z`, need the
#' 'archive' package.
#'
#' @param path Path of the archive.
#' @param folder_path Folder to extract into. By default, a folder next to the
#'   archive with the same name, without the extension.
#' @return The paths of the extracted files, invisibly.
#' @export
#' @examples
#' \dontrun{
#' files <- extract_files("data/ASI_DATA_2020_21_CSV.zip")
#' }
extract_files <- function(path, folder_path = tools::file_path_sans_ext(path)) {
  check_string(path, "path")
  if (!file.exists(path)) stop("No file '", path, "'.", call. = FALSE)
  is_zip <- tolower(tools::file_ext(path)) == "zip"
  if (!is_zip && !requireNamespace("archive", quietly = TRUE)) {
    stop("This file type needs the 'archive' package: ",
         "install.packages(\"archive\")", call. = FALSE)
  }
  inside <- if (is_zip) {
    utils::unzip(path, list = TRUE)$Name
  } else {
    archive::archive(path)$path
  }
  # Refuse entries that would be written outside the folder.
  if (any(grepl("(^|[/\\\\])\\.\\.([/\\\\]|$)|^[/\\\\]|^[A-Za-z]:", inside))) {
    stop("'", path, "' holds unsafe file paths, so it was not extracted.",
         call. = FALSE)
  }
  make_folder(folder_path)
  if (is_zip) {
    utils::unzip(path, exdir = folder_path)
  } else {
    archive::archive_extract(path, dir = folder_path)
  }
  out <- file.path(folder_path, inside)
  invisible(out[file.exists(out) & !dir.exists(out)])
}
