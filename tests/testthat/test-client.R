test_that("list_datasets() reads every page into one data frame", {
  fake_portal()
  out <- list_datasets()
  expect_equal(out$id, as.character(1:5))
  expect_equal(out$nation, c("India", NA, "India", "India", "India"))
  expect_equal(list_datasets(page = 2)$idno, c("DDI-3", "DDI-4"))
})

test_that("list_datasets() searches titles, ignoring case", {
  fake_portal()
  expect_equal(list_datasets("labour FORCE")$id, c("1", "3", "5"))
  expect_equal(nrow(list_datasets("no such survey")), 0)
})

test_that("list_files() returns files, or no rows for an empty dataset", {
  fake_portal()
  files <- list_files("DDI-1")
  expect_equal(files$name, c("a b.zip", "broken.zip", "c.csv"))
  expect_equal(files$size, c("1 KB", "2 KB", NA))
  expect_equal(nrow(list_files("DDI-EMPTY")), 0)
})

test_that("download_file() saves the exact bytes", {
  fake_portal()
  dir <- file.path(withr::local_tempdir(), "new", "folder")
  path <- suppressMessages(download_file("DDI-1", "a b.zip", dir))
  expect_equal(readBin(path, "raw", 100), as.raw(c(0, 1, 255, 10, 13, 0)))
  expect_setequal(list.files(dir), c("a b.zip", "mospi-manifest.csv"))
})

test_that("existing files are kept unless overwrite = TRUE", {
  fake_portal()
  dir <- withr::local_tempdir()
  path <- file.path(dir, "c.csv")
  writeLines("mine", path)
  expect_message(download_file("DDI-1", "c.csv", dir), "skipped")
  expect_equal(readLines(path), "mine")
  suppressMessages(download_file("DDI-1", "c.csv", dir, overwrite = TRUE))
  expect_equal(file.size(path), 6)
})

test_that("a failed download leaves no file behind", {
  fake_portal()
  dir <- withr::local_tempdir()
  expect_error(download_file("DDI-1", "broken.zip", dir), "404")
  expect_equal(list.files(dir), character())
  expect_error(download_file("DDI-1", "nope.zip", dir), "Available files")
})

test_that("download_dataset() warns about a failed file and continues", {
  fake_portal()
  dir <- withr::local_tempdir()
  expect_warning(
    paths <- suppressMessages(download_dataset("DDI-1", dir)), "broken.zip"
  )
  expect_equal(basename(paths), c("a b.zip", "c.csv"))
  expect_equal(suppressMessages(download_dataset("DDI-EMPTY", dir)),
               character())
})

test_that("file names from the server cannot leave the folder", {
  fake_portal()
  dir <- withr::local_tempdir()
  paths <- suppressMessages(download_dataset("DDI-EVIL", dir))
  expect_equal(paths, file.path(dir, "evil.txt"))
  expect_error(safe_name(".."), "unusable")
})

test_that("temporary errors are retried", {
  fake_portal()
  expect_true(api_json("flaky", "good-key")$ok)
})

test_that("a bad or missing key gives a clear error", {
  fake_portal()
  expect_error(list_datasets(api_key = "wrong"), "Check your API key")
  withr::local_envvar(MOSPI_API_KEY = "")
  expect_error(list_datasets(), "No API key found")
})

test_that("the key is not shown when a request is printed", {
  out <- utils::capture.output(print(api_request("x", "secret-key")),
                               type = "output")
  msg <- testthat::capture_messages(print(api_request("x", "secret-key")))
  expect_false(any(grepl("secret-key", c(out, msg))))
})

test_that("browse_datasets() pages through and downloads the choice", {
  fake_portal()
  answers <- c("n", "99", "3")
  local_mocked_bindings(
    is_interactive = function() TRUE,
    ask = function(prompt) {
      out <- answers[1]
      answers <<- answers[-1]
      out
    }
  )
  dir <- withr::local_tempdir()
  utils::capture.output(suppressMessages(suppressWarnings(
    paths <- browse_datasets(dir)
  )))
  expect_equal(basename(paths), c("a b.zip", "c.csv"))
})
