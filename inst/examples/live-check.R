# Checks the package against the real portal. Needs MOSPI_API_KEY.
# Run: source(system.file("examples/live-check.R", package = "mospiunitdata"))
library(mospiunitdata)

cat("1. Datasets\n")
d <- list_datasets(page = 1)
print(utils::head(d[, intersect(c("id", "idno", "title"), names(d))], 3))

cat("\n2. Files in the first dataset\n")
print(list_files(d$idno[[1]])$name)

cat("\n3. Codebook of PLFS 2020-21\n")
cb <- get_codebook(206)
print(cb)
with_positions <- sum(!is.na(cb$variables$start) & !is.na(cb$variables$end))
cat(with_positions, "of", nrow(cb$variables), "variables have positions\n")
print(utils::head(search_variables(cb, "education")[, c("file", "name", "label")]))
