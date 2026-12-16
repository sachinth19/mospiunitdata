#' Read a fixed-width unit-level data file
#'
#' Many MoSPI surveys come as text files with no separators, where each variable
#' has a fixed position on the line. This reads such a file using the positions
#' in a codebook, or a layout that you type in from the survey's layout
#' document.
#'
#' Columns that the codebook marks as continuous are converted to numbers. All
#' others stay text, so codes keep their leading zeros. Check the survey's
#' documentation before you use weights: some files store them without the
#' decimal point.
#'
#' @param path Path of the text file.
#' @param codebook A codebook from [get_codebook()]. Not needed with `layout`.
#' @param file Which of the codebook's data files this is: its name or ID. Not
#'   needed if the codebook has only one.
#' @param layout A data frame to use instead of a codebook, with columns `name`,
#'   `start` and `end`, and optionally `numeric` (`TRUE` or `FALSE`).
#' @param columns Names of the variables to read. `NULL`, the default, reads all.
#' @param n_max The most lines to read. Use a small number to check a layout.
#' @param encoding Encoding of the file.
#' @return A data frame.
#' @export
#' @examples
#' cb <- read_codebook(
#'   system.file("examples/sample-ddi.xml", package = "mospiunitdata")
#' )
#' path <- system.file("examples/sample-data.txt", package = "mospiunitdata")
#' people <- read_unit_data(path, cb, file = "persons")
#' label_values(people, cb, file = "persons")
#'
#' # Without a codebook
#' layout <- data.frame(name = c("state", "age"), start = c(1, 4),
#'                      end = c(2, 6), numeric = c(FALSE, TRUE))
#' read_unit_data(path, layout = layout)
read_unit_data <- function(path, codebook = NULL, file = NULL, layout = NULL,
                           columns = NULL, n_max = Inf, encoding = "UTF-8") {
  check_string(path, "path")
  if (!file.exists(path)) stop("No file '", path, "'.", call. = FALSE)
  if (is.null(layout) == is.null(codebook)) {
    stop("Give either `codebook` or `layout`.", call. = FALSE)
  }
  if (is.null(layout)) {
    id <- pick_file(codebook, file)
    v <- codebook$variables
    v <- v[v$file_id %in% id, , drop = FALSE]
    if (nrow(v) == 0L || anyNA(v$start) || anyNA(v$end) ||
        any(v$start < 1L) || any(v$end < v$start)) {
      stop("The codebook has no usable column positions for this file. ",
           "Give a `layout` from the survey's layout document.",
           call. = FALSE)
    }
    layout <- data.frame(name = v$name, start = v$start, end = v$end,
                         numeric = v$interval %in% "contin" &
                           !v$type %in% "character",
                         stringsAsFactors = FALSE)
  }
  layout <- check_layout(layout)
  if (!is.null(columns)) {
    unknown <- setdiff(columns, layout$name)
    if (length(unknown)) {
      stop("Not in the layout: ", paste(unknown, collapse = ", "),
           call. = FALSE)
    }
    layout <- layout[match(columns, layout$name), , drop = FALSE]
  }

  con <- file(path, encoding = encoding)
  on.exit(close(con))
  lines <- readLines(con, n = if (is.finite(n_max)) n_max else -1L,
                     warn = FALSE)
  lines <- lines[nzchar(trimws(lines))]
  short <- sum(nchar(lines) < max(layout$end))
  if (short > 0) {
    warning(short, " of ", length(lines), " lines are shorter than the ",
            "layout. Check that the layout belongs to this file.",
            call. = FALSE)
  }

  out <- lapply(seq_len(nrow(layout)), function(i) {
    x <- trimws(substr(lines, layout$start[i], layout$end[i]))
    x[!nzchar(x)] <- NA
    if (!layout$numeric[i]) return(x)
    num <- suppressWarnings(as.numeric(x))
    bad <- sum(is.na(num) & !is.na(x))
    if (bad > 0) {
      warning("Column '", layout$name[i], "' kept as text: ", bad,
              " values are not numbers.", call. = FALSE)
      return(x)
    }
    num
  })
  names(out) <- layout$name
  structure(out, class = "data.frame", row.names = seq_along(lines))
}

check_layout <- function(layout) {
  if (!is.data.frame(layout) ||
      !all(c("name", "start", "end") %in% names(layout))) {
    stop("`layout` must be a data frame with columns name, start and end.",
         call. = FALSE)
  }
  if (is.null(layout$numeric)) layout$numeric <- FALSE
  ok <- nrow(layout) > 0 && !anyNA(layout[c("name", "start", "end", "numeric")])
  ok <- ok && all(layout$start >= 1 & layout$end >= layout$start)
  if (!ok) {
    stop("`layout` has missing or impossible positions.", call. = FALSE)
  }
  if (anyDuplicated(layout$name)) {
    stop("`layout` has repeated names: ",
         paste(unique(layout$name[duplicated(layout$name)]), collapse = ", "),
         call. = FALSE)
  }
  layout
}

# "01", "1", "1.0" and 1 are the same code.
clean_code <- function(x) {
  x <- trimws(as.character(x))
  is_num <- grepl("^[0-9]+(\\.0+)?$", x)
  x[is_num] <- sub("^0+(?=[0-9])", "", sub("\\.0+$", "", x[is_num]),
                   perl = TRUE)
  x
}

#' Replace codes with their labels
#'
#' Turns coded columns into factors, using the value labels in a codebook. So a
#' `sex` column of 1s and 2s becomes "Male" and "Female". Columns are matched by
#' name, ignoring case, so this also works on data read from CSV, Stata or SPSS
#' files.
#'
#' @param data A data frame.
#' @inheritParams read_unit_data
#' @param columns Names of the columns to label. `NULL`, the default, labels
#'   every column that has labels in the codebook.
#' @return `data`, with the labelled columns as factors. A code that has no label
#'   is kept as its own level.
#' @export
#' @inherit read_unit_data examples
label_values <- function(data, codebook, file = NULL, columns = NULL) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  id <- pick_file(codebook, file)
  values <- codebook$values
  values <- values[values$file_id %in% id, , drop = FALSE]
  known <- tolower(values$name)
  if (!is.null(columns)) {
    unknown <- setdiff(columns, names(data))
    if (length(unknown)) {
      stop("Not in `data`: ", paste(unknown, collapse = ", "), call. = FALSE)
    }
  }
  for (col in if (is.null(columns)) names(data) else columns) {
    map <- values[known == tolower(col), , drop = FALSE]
    if (nrow(map) == 0L) next
    codes <- clean_code(data[[col]])
    label <- map$label[match(codes, clean_code(map$value))]
    unlabelled <- is.na(label) & !is.na(codes)
    label[unlabelled] <- codes[unlabelled]
    data[[col]] <- factor(
      label, levels = unique(c(map$label, sort(unique(codes[unlabelled]))))
    )
  }
  data
}
