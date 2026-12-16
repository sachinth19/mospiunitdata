# A small local copy of the portal's API, so tests need no key or network.
fake_portal <- function(env = parent.frame()) {
  testthat::skip_if_not_installed("webfakes")
  testthat::skip_if_not_installed("withr")
  app <- webfakes::new_app()
  app$locals$flaky <- 0
  app$locals$ddi <- paste(readLines(test_path("sample-ddi.xml")),
                          collapse = "\n")

  app$use(function(req, res) {
    # Codebooks are public.
    if (startsWith(req$path, "/metadata/")) return("next")
    if (!identical(req$get_header("X-API-KEY"), "good-key")) {
      return(res$set_status(401)$send_json(list(message = "bad key"),
                                           auto_unbox = TRUE))
    }
    "next"
  })
  app$get("/listdatasets", function(req, res) {
    all <- lapply(1:5, function(i) {
      list(id = as.character(i), idno = paste0("DDI-", i),
           title = paste(if (i %% 2) "Labour Force" else "Industries", i),
           nation = if (i == 2) NULL else "India")
    })
    page <- as.integer(req$query$page)
    rows <- all[seq_along(all) > (page - 1) * 2 & seq_along(all) <= page * 2]
    res$send_json(list(result = list(rows = rows, total = "5", limit = 2)),
                  auto_unbox = TRUE)
  })
  app$get("/datasets/:id/fileslist", function(req, res) {
    files <- switch(req$params$id,
      "DDI-EMPTY" = list(),
      "DDI-EVIL" = list(list(name = "../../evil.txt", base64 = "YQ==")),
      list(list(name = "a b.zip", base64 = "YQ==", size = "1 KB"),
           list(name = "broken.zip", base64 = "YnJva2Vu", size = "2 KB"),
           list(name = "c.csv", base64 = "Yw==")))
    res$send_json(list(files = files), auto_unbox = TRUE)
  })
  app$get("/metadata/export/:id/ddi", function(req, res) {
    res$set_type("application/xml")$send(req$app$locals$ddi)
  })
  # A pattern, as webfakes' :name parts do not match "=".
  app$get(webfakes::new_regexp("^/fileslist/download/"), function(req, res) {
    if (grepl("YnJva2Vu$", req$path)) {
      return(res$set_status(404)$send("missing"))
    }
    res$send(as.raw(c(0, 1, 255, 10, 13, 0)))
  })
  app$get("/flaky", function(req, res) {
    req$app$locals$flaky <- req$app$locals$flaky + 1
    if (req$app$locals$flaky < 3) return(res$set_status(503)$send("busy"))
    res$send_json(list(ok = TRUE), auto_unbox = TRUE)
  })

  server <- webfakes::new_app_process(app)
  withr::defer(server$stop(), envir = env)
  withr::local_options(
    mospiunitdata.base_url = sub("/$", "", server$url()),
    mospiunitdata.retry_delay = 0,
    .local_envir = env
  )
  withr::local_envvar(MOSPI_API_KEY = "good-key", .local_envir = env)
  server
}
