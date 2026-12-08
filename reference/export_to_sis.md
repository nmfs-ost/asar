# Export key quantities to SIS via Google Drive

Submit completed stock assessment data to the Species Information System
(SIS) via a Google Drive folder.

## Usage

``` r
export_to_sis(sis_data_dir = getwd())
```

## Arguments

- sis_data_dir:

  Location of the sis_assmt_template.csv and sis_ts_template.csv files,
  both of which are required.

  Default: The working directory.

## Details

This function requires `sis_assmt_template.csv` and
`sis_ts_template.csv` to be present and completed in `sis_data_dir`. You
can generate these templates using either:

- [`asar::create_blank_sis()`](nmfs-ost.github.io/asar/reference/create_blank_sis.md)
  for blank templates, or

- [`stockplotr::extract_sis_data()`](https://rdrr.io/pkg/stockplotr/man/extract_sis_data.html)
  for partially populated templates (see the [Automating data extraction
  for
  SIS](https://nmfs-ost.github.io/stockplotr/articles/extract-sis-data.html)
  vignette for details).

After you populate the templates according to the requirements in [their
metadata](https://nmfs-ost.github.io/stockplotr/articles/extract-sis-data.html#sis_assmt_template-csv)
and the [OST Species Information System (SIS) User
Guide](https://docs.google.com/document/d/1ic9A1aMJKvqKGgq_5h8IcFB7tFLeGChXW3tLT7kOAX0/edit?tab=t.0),
`export_to_sis()` performs the following steps:

1.  Reads in the CSV files and validates required fields, character
    limits, and "Primary" time series designations.

2.  Formats and exports the combined data as a JSON file named using the
    assessment ID, entity ID, and optional model identifier.

3.  Prompts you to log in with valid NOAA credentials and confirm before
    uploading the JSON file to the designated Google Drive folder for
    SIS administrators.

Note that if you have created figures and tables using a subset of data,
and your rda and key_quantities.csv files represent that subsetted data,
the data extracted with this function will also be subsetted. To extract
data from the full dataset, create new figures and tables, then rerun
[`stockplotr::extract_sis_data()`](https://rdrr.io/pkg/stockplotr/man/extract_sis_data.html)
and/or this function as needed.

## Examples

``` r
if (FALSE) { # \dontrun{
stockplotr::plot_biomass(
  stockplotr::example_data,
  module = "TIME_SERIES",
  make_rda = TRUE
)

stockplotr::plot_fishing_mortality(
  stockplotr::example_data,
  make_rda = TRUE
)

stockplotr::extract_sis_data()

# Populate the sis_assmt_template.csv where necessary:
## -Fill every row where Optional == "NO" and Value is blank/NA with placeholder test values
## -Add ASSESSMENT_ID and ENTITY_ID values to ensure output filename is valid for SIS upload
assmt_path <- file.path("sis_assmt_template.csv")
sis_assmt <- read.csv(assmt_path, stringsAsFactors = FALSE) |>
  dplyr::mutate(
    Value = dplyr::case_when(
      Variable == "ASSESSMENT_ID" ~ "12345",
      Variable == "ENTITY_ID" ~ "67890",
      Optional == "NO" & (is.na(Value) | Value == "") ~ "TEST_VALUE",
      TRUE ~ as.character(Value)
    )
  ) |>
  write.csv(assmt_path, row.names = FALSE)

# Modify the sis_assmt_template.csv as necessary:
ts_path <- file.path("sis_ts_template.csv")
sis_ts <- read.csv(ts_path, stringsAsFactors = FALSE) |>
  dplyr::filter(Year < 2020) |>
  dplyr::mutate(
    Unit = dplyr::if_else(
      Category == "Biomass",
      "kg",
      "Apical F"
    )
  ) |>
  write.csv(ts_path, row.names = FALSE)

export_to_sis(
  sis_data_dir = getwd()
)
} # }
```
