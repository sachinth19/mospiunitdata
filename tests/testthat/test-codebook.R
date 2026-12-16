sample_cb <- function() read_codebook(test_path("sample-ddi.xml"))
sample_txt <- function() {
  system.file("examples/sample-data.txt", package = "mospiunitdata")
}

test_that("read_codebook() reads files, positions and value labels", {
  cb <- sample_cb()
  expect_equal(cb$title, "Made-up sample survey")
  expect_equal(cb$files$file, c("persons", "households"))
  expect_equal(cb$files$cases, c(4L, 2L))
  # End is worked out from start and width when it is missing.
  expect_equal(cb$variables$end, c(2L, 3L, 6L, 12L, NA))
  expect_equal(cb$variables$question[2], "Sex of the person")
  expect_equal(cb$values$label, c("Male", "Female"))
  expect_output(print(cb), "2 files, 5 variables, 2 value labels")
})

test_that("read_codebook() refuses other files", {
  path <- withr::local_tempfile(lines = "<html><body/></html>")
  expect_error(read_codebook(path), "not a DDI")
  writeLines("not xml", path)
  expect_error(read_codebook(path), "not a readable")
})

test_that("get_codebook() needs a key only for an idno", {
  fake_portal()
  expect_equal(get_codebook("DDI-2")$files$file_id, c("F1", "F2"))
  expect_error(get_codebook("DDI-99"), "No dataset")
  withr::local_envvar(MOSPI_API_KEY = "")
  expect_s3_class(get_codebook(206), "mospi_codebook")
})

test_that("search_variables() looks in labels and questions", {
  cb <- sample_cb()
  expect_equal(search_variables(cb, "PERSON")$name, "sex")
  expect_equal(nrow(search_variables(cb, "zzz")), 0)
  both <- search_variables(list(a = cb, b = cb), "age in")
  expect_equal(both$codebook, c("a", "b"))
})

test_that("read_unit_data() and label_values() work together", {
  cb <- sample_cb()
  out <- read_unit_data(sample_txt(), cb, "persons")
  expect_equal(out$state, c("09", "09", "27", "27"))
  expect_equal(out$sex, c("1", "2", "3", NA))
  expect_equal(out$age, c(34, 7, 61, 45))
  expect_equal(out$weight, c(120.5, 98.25, 110, 130.75))
  lab <- label_values(out, cb, "F1")
  expect_equal(as.character(lab$sex), c("Male", "Female", "3", NA))
  expect_equal(lab$age, out$age)
  # Zero-padded and numeric codes, and other letter case.
  expect_equal(
    as.character(label_values(data.frame(SEX = "01"), cb, "persons")$SEX),
    "Male"
  )
  expect_equal(
    as.character(label_values(data.frame(sex = 2), cb, "persons")$sex),
    "Female"
  )
})

test_that("read_unit_data() takes columns, n_max and a layout", {
  cb <- sample_cb()
  out <- read_unit_data(sample_txt(), cb, "persons",
                        columns = c("age", "state"), n_max = 2)
  expect_equal(dim(out), c(2L, 2L))
  expect_named(out, c("age", "state"))
  layout <- data.frame(name = "age", start = 4, end = 6)
  expect_equal(read_unit_data(sample_txt(), layout = layout)$age[2], "7")
})

test_that("read_unit_data() explains what is wrong", {
  cb <- sample_cb()
  expect_error(read_unit_data(sample_txt(), cb), "persons \\(F1\\)")
  expect_error(read_unit_data(sample_txt(), cb, "households"),
               "no usable column positions")
  long <- data.frame(name = "x", start = 1, end = 50)
  expect_warning(read_unit_data(sample_txt(), layout = long), "4 of 4 lines")
  text <- data.frame(name = "x", start = 1, end = 6, numeric = TRUE)
  expect_warning(read_unit_data(sample_txt(), layout = text), "kept as text")
})
