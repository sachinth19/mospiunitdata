manifest_name <- "mospi-manifest.csv"

read_manifest <- function(folder_path) {
  utils::read.csv(file.path(folder_path, manifest_name),
                  colClasses = c(bytes = "numeric"),
                  stringsAsFactors = FALSE)
}

record_download <- function(dataset_id, path) {
  folder <- dirname(path)
  entry <- data.frame(
    dataset_id = dataset_id,
    file = basename(path),
    bytes = file.size(path),
    md5 = unname(tools::md5sum(path)),
    downloaded_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    stringsAsFactors = FALSE
  )
  if (file.exists(file.path(folder, manifest_name))) {
    old <- read_manifest(folder)
    entry <- rbind(old[old$file != entry$file, , drop = FALSE], entry)
  }
  utils::write.csv(entry, file.path(folder, manifest_name), row.names = FALSE)
}

#' Check that downloaded files have not changed
#'
#' Each download is recorded in `mospi-manifest.csv` in the same folder: the
#' dataset, file name, size, MD5 checksum and time. This function compares the
#' files with that record. Share the manifest with your analysis so that others
#' can confirm they work from the same data.
#'
#' @param folder_path A folder that you downloaded files into.
#' @return The manifest as a data frame, with a `status` column: `"ok"`,
#'   `"changed"` or `"missing"`.
#' @export
#' @examples
#' \dontrun{
#' verify_downloads("data")
#' }
verify_downloads <- function(folder_path) {
  check_string(folder_path, "folder_path")
  if (!file.exists(file.path(folder_path, manifest_name))) {
    stop("No ", manifest_name, " in '", folder_path, "'.", call. = FALSE)
  }
  out <- read_manifest(folder_path)
  now <- unname(tools::md5sum(file.path(folder_path, out$file)))
  out$status <- ifelse(is.na(now), "missing",
                       ifelse(now == out$md5, "ok", "changed"))
  out
}
