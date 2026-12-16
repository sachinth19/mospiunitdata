# Set your key first: Sys.setenv(MOSPI_API_KEY = "your-key")
library(mospiunitdata)

# First page of datasets
list_datasets(page = 1)[, c("id", "idno", "title")]

# Search by keyword
list_datasets("labour force")[, c("id", "idno", "title")]

# Files in one dataset
list_files("DDI-IND-NSO-ASI-2020-21")

# One file, then everything
download_file("DDI-IND-NSO-ASI-2020-21", "ASI_DATA_2020_21_CSV.zip", "data")
download_dataset("DDI-IND-NSO-ASI-2020-21", "data")
