# mospiunitdata

An R client for the [MoSPI Microdata Portal](https://microdata.gov.in). Search, list and download unit-level survey data (PLFS, ASI, NSS rounds and more) from R.

It finds and downloads surveys, reads their codebooks and fixed-width files, and turns codes into labels. It is not affiliated with or endorsed by MoSPI.

## Installation

```r
# install.packages("remotes")
remotes::install_github("sachinth19/mospiunitdata")
```

## API key

1. Create an account at [microdata.gov.in](https://microdata.gov.in) and verify your email.
2. Open your profile and generate an API key.
3. Add it to your `.Renviron` file (`usethis::edit_r_environ()` opens it), then restart R:

```
MOSPI_API_KEY=your-key
```

Never commit your key. You can also pass it to any function as `api_key`.

## Usage

```r
library(mospiunitdata)

# Find a dataset
datasets <- list_datasets("labour force")
datasets[, c("id", "idno", "title")]

# See its files
list_files("DDI-IND-NSO-ASI-2020-21")

# Download one file, or all of them
download_file("DDI-IND-NSO-ASI-2020-21", "ASI_DATA_2020_21_CSV.zip", "data")
download_dataset("DDI-IND-NSO-ASI-2020-21", "data")

# Or pick from a menu
browse_datasets("data")
```

### From download to labelled data

Many MoSPI surveys are text files with no separators, where `1` might mean "Male" and a variable is just "columns 41 to 42". The portal publishes a codebook for its studies, and this package can use it:

```r
# 206 is PLFS July 2020 - June 2021: the number in its web address.
# Codebooks need no API key when you use the number.
plfs <- get_codebook(206)
plfs

# Find a variable by name, label or question text
search_variables(plfs, "education")

# ...or across survey rounds
search_variables(list(round1 = plfs, round2 = get_codebook(ANOTHER_ID)), "education")

# Unzip, read by position, and replace codes with labels
files  <- extract_files("data/SOME_FILE.zip")
people <- read_unit_data(files[1], plfs, file = "perv1")
people <- label_values(people, plfs, file = "perv1")
```

How complete a codebook is depends on what MoSPI published for that survey. If it has no column positions, type them in from the layout document:

```r
layout <- data.frame(name = c("state", "age"), start = c(1, 4), end = c(2, 6),
                     numeric = c(FALSE, TRUE))
read_unit_data("data/file.txt", layout = layout, n_max = 10)
```

Always check a few totals against the published report before you rely on a layout. Some surveys also store weights without the decimal point.

### Reproducible downloads

Every download is logged in `mospi-manifest.csv` with its size, MD5 checksum and time. `verify_downloads("data")` tells you if a file has changed or gone missing since.

## Functions

| Function | What it does |
|---|---|
| `list_datasets(query, page)` | Datasets as a data frame; all pages unless you give one |
| `list_files(dataset_id)` | Files in a dataset, as a data frame |
| `download_file(dataset_id, file_name, folder_path)` | Download one file |
| `download_dataset(dataset_id, folder_path)` | Download every file |
| `browse_datasets(folder_path)` | Interactive menu |
| `get_codebook(dataset_id)`, `read_codebook(path)` | Files, variables and value labels of a survey |
| `search_variables(codebook, query)` | Find variables in one or more codebooks |
| `extract_files(path)` | Unpack a zip; `.rar` and `.7z` with the 'archive' package |
| `read_unit_data(path, codebook, file)` | Read a fixed-width file |
| `label_values(data, codebook, file)` | Replace codes with labels |
| `verify_downloads(folder_path)` | Check files against their recorded checksums |
| `mospi_key()` | Read your key from `MOSPI_API_KEY` |

## Good to know

- `api_key` is read from `MOSPI_API_KEY` by default.
- If one file fails, `download_dataset()` warns you and carries on with the rest.
- Files already in the folder are skipped unless you set `overwrite = TRUE`.
- Files are streamed to disk, so a large one does not have to fit in memory.

## License

MIT. See [LICENSE.md](LICENSE.md). Use of the data is subject to the portal's own terms.
