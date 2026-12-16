#' Get the codebook of a dataset
#'
#' Codebooks describe every variable in a dataset: its name, label, position in
#' the raw file and the meaning of its codes. The portal publishes them as
#' DDI-Codebook XML files.
#'
#' `get_codebook()` fetches one from the portal. `read_codebook()` reads a DDI
#' XML file that you already have. How complete a codebook is depends on what
#' MoSPI published for that survey.
#'
#' @param dataset_id The dataset's number on the portal (`id` in
#'   [list_datasets()], or the number in its web address), or its `idno`. With a
#'   number, no API key is needed.
#' @param api_key Your API key, used only to look up an `idno`.
#' @param path Path of a DDI XML file.
#' @return A `mospi_codebook` object: a list of three data frames.
#'   * `files`: `file_id`, `file`, `cases`, `variables`
#'   * `variables`: `file_id`, `file`, `name`, `label`, `question`, `type`,
#'     `interval`, `start`, `end`, `width`, `decimals`
#'   * `values`: `file_id`, `file`, `name`, `value`, `label`
#' @export
#' @examples
#' cb <- read_codebook(
#'   system.file("examples/sample-ddi.xml", package = "mospiunitdata")
#' )
#' cb
#' cb$variables[, c("name", "label", "start", "end")]
#' \dontrun{
#' plfs <- get_codebook(206)
#' search_variables(plfs, "education")
#' }
get_codebook <- function(dataset_id, api_key = mospi_key()) {
  if (length(dataset_id) != 1L || is.na(dataset_id)) {
    stop("`dataset_id` must be a single value.", call. = FALSE)
  }
  id <- if (is.numeric(dataset_id)) {
    format(dataset_id, scientific = FALSE, trim = TRUE)
  } else {
    as.character(dataset_id)
  }
  if (!grepl("^[0-9]+$", id)) {
    datasets <- all_datasets(api_key)
    i <- match(id, datasets$idno)
    if (is.na(i)) stop("No dataset '", id, "' on the portal.", call. = FALSE)
    id <- as.character(datasets$id[[i]])
  }
  tmp <- tempfile(fileext = ".xml")
  on.exit(unlink(tmp))
  req <- api_request(paste0("metadata/export/", id, "/ddi"), api_key = NULL,
                     base = sub("/api/?$", "", base_url()))
  httr2::req_perform(req, path = tmp)
  read_codebook(tmp)
}

#' @rdname get_codebook
#' @export
read_codebook <- function(path) {
  doc <- tryCatch(xml2::read_xml(path, options = c("NOBLANKS", "HUGE")),
                  error = function(e) NULL)
  if (is.null(doc)) {
    stop("This is not a readable DDI XML file.", call. = FALSE)
  }
  xml2::xml_ns_strip(doc)
  if (xml2::xml_name(doc) != "codeBook") {
    stop("This XML file is not a DDI codebook.", call. = FALSE)
  }

  text <- function(nodes, xpath) {
    trimws(xml2::xml_text(xml2::xml_find_first(nodes, xpath)))
  }
  int <- function(x) suppressWarnings(as.integer(x))

  f <- xml2::xml_find_all(doc, "./fileDscr")
  files <- data.frame(
    file_id = xml2::xml_attr(f, "ID"),
    file = sub("\\.NSDstat$", "", text(f, "./fileTxt/fileName"),
               ignore.case = TRUE),
    cases = int(text(f, "./fileTxt/dimensns/caseQnty")),
    variables = int(text(f, "./fileTxt/dimensns/varQnty")),
    stringsAsFactors = FALSE
  )

  v <- xml2::xml_find_all(doc, "./dataDscr/var")
  loc <- xml2::xml_find_first(v, "./location")
  file_id <- xml2::xml_attr(v, "files")
  name <- xml2::xml_attr(v, "name")
  start <- int(xml2::xml_attr(loc, "StartPos"))
  end <- int(xml2::xml_attr(loc, "EndPos"))
  width <- int(xml2::xml_attr(loc, "width"))
  end <- ifelse(is.na(end), start + width - 1L, end)
  width <- ifelse(is.na(width), end - start + 1L, width)
  variables <- data.frame(
    file_id = file_id,
    file = files$file[match(file_id, files$file_id)],
    name = name,
    label = text(v, "./labl"),
    question = text(v, "./qstn/qstnLit"),
    type = xml2::xml_attr(xml2::xml_find_first(v, "./varFormat"), "type"),
    interval = xml2::xml_attr(v, "intrvl"),
    start = start,
    end = end,
    width = width,
    decimals = int(xml2::xml_attr(v, "dcml")),
    stringsAsFactors = FALSE
  )

  # Categories, found in one pass; then matched back to their variables.
  n_cat <- as.integer(xml2::xml_find_num(v, "count(./catgry)"))
  cat_nodes <- xml2::xml_find_all(doc, "./dataDscr/var/catgry")
  owner <- rep(seq_along(v), n_cat)
  values <- data.frame(
    file_id = file_id[owner],
    file = variables$file[owner],
    name = name[owner],
    value = text(cat_nodes, "./catValu"),
    label = text(cat_nodes, "./labl"),
    stringsAsFactors = FALSE
  )
  values <- values[!is.na(values$value) & !is.na(values$label) &
                     nzchar(values$label), , drop = FALSE]
  rownames(values) <- NULL

  structure(
    list(title = text(doc, "./stdyDscr/citation/titlStmt/titl"),
         files = files, variables = variables, values = values),
    class = "mospi_codebook"
  )
}

#' @export
print.mospi_codebook <- function(x, ...) {
  cat("<MoSPI codebook> ", x$title, "\n", sep = "")
  cat(nrow(x$files), " files, ", nrow(x$variables), " variables, ",
      nrow(x$values), " value labels\n", sep = "")
  if (nrow(x$files)) print(x$files, row.names = FALSE)
  invisible(x)
}

check_codebook <- function(x) {
  if (!inherits(x, "mospi_codebook")) {
    stop("`codebook` must come from get_codebook() or read_codebook().",
         call. = FALSE)
  }
}

# Pick one data file of a codebook, by name or ID.
pick_file <- function(codebook, file) {
  check_codebook(codebook)
  files <- codebook$files
  choices <- paste0(files$file, " (", files$file_id, ")", collapse = ", ")
  if (is.null(file)) {
    if (nrow(files) != 1L) {
      stop("Set `file` to one of: ", choices, call. = FALSE)
    }
    return(files$file_id)
  }
  i <- which(tolower(files$file) == tolower(file) | files$file_id == file)
  if (length(i) != 1L) {
    stop("`file` must be one of: ", choices, call. = FALSE)
  }
  files$file_id[i]
}

#' Search variables in one or more codebooks
#'
#' Looks in variable names, labels and question texts. Give a named list of
#' codebooks to find how a variable was recorded in different survey rounds.
#'
#' @param codebook A codebook from [get_codebook()], or a list of them.
#' @param query Text to look for. Case is ignored.
#' @return A data frame with one row per matching variable. For a list of
#'   codebooks, the first column, `codebook`, says which one it is in.
#' @export
#' @examples
#' cb <- read_codebook(
#'   system.file("examples/sample-ddi.xml", package = "mospiunitdata")
#' )
#' search_variables(cb, "sex")
#' search_variables(list(round1 = cb, round2 = cb), "sex")
search_variables <- function(codebook, query) {
  check_string(query, "query")
  if (!inherits(codebook, "mospi_codebook")) {
    if (!is.list(codebook) || length(codebook) == 0L) check_codebook(codebook)
    labels <- names(codebook)
    if (is.null(labels)) labels <- rep("", length(codebook))
    labels <- ifelse(nzchar(labels), labels, as.character(seq_along(labels)))
    found <- lapply(seq_along(codebook), function(i) {
      hits <- search_variables(codebook[[i]], query)
      cbind(codebook = rep(labels[i], nrow(hits)), hits)
    })
    return(do.call(rbind, found))
  }
  v <- codebook$variables
  text <- tolower(paste(v$name, v$label, v$question, sep = "\n"))
  out <- v[grepl(tolower(query), text, fixed = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}
