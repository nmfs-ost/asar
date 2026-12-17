# Copy and then update a previous stock assessment report

Copy and then update a previous stock assessment report

## Usage

``` r
update_report(
  file_dir = getwd(),
  previous_file_dir,
  authors = NULL,
  model_results = NULL,
  year = format(as.POSIXct(Sys.Date(), format = "%YYYY-%mm-%dd"), "%Y"),
  format = "pdf",
  region = NULL,
  custom_sections = TRUE,
  new_section = NULL,
  section_location = NULL,
  figures_dir = getwd(),
  tables_dir = getwd(),
  reset_tables_and_figures = FALSE,
  reset_authors = FALSE
)
```

## Arguments

- file_dir:

  Path. Directory where the new report folder and files should be
  located.

  Default: getwd()

- previous_file_dir:

  Path. Directory containing the previous report. Required.

- authors:

  String. A character vector of author names and affiliations. For
  example, a Jane Doe at the NWFSC Seattle, Washington office would have
  an entry of c("Jane Doe"="NWFSC-SWA"). Information on NOAA offices can
  be found with:
  [`asar::affiliation_info`](nmfs-ost.github.io/asar/reference/affiliation_info.md).
  Keys to the office addresses follow the naming convention of: office
  acronym (ex. NWFSC), a hyphen (-), the first initial of the city, and
  then the two-letter abbreviation for the state the office is located
  in. If the city has two or more words (e.g., Panama City), the first
  initial of each word is used in the key (ex. Panama City, Florida =
  PCFL).

  Default: NULL

  Options: See
  [`asar::affiliation_info`](nmfs-ost.github.io/asar/reference/affiliation_info.md).

- model_results:

  Path. Filepath to the standardized, converted model output .rda file
  generated with
  [`stockplotr::convert_output()`](https://rdrr.io/pkg/stockplotr/man/convert_output.html),
  relative to the skeleton .qmd file that will be created within the
  'report' folder.

  Default: NULL

- year:

  Number. Year the assessment is conducted.

  Default: format(as.POSIXct(Sys.Date(), format = "%YYYY-%mm-%dd"),
  "%Y")

- format:

  String. Report rendering format. Note: "docx" is currently unsupported
  and will default to "pdf".

  Default: "pdf"

  Options: "pdf", "html"

- region:

  String. Full name of the stock's sub-region, if applicable. If the
  region is not specified for your center or species, leave default.
  Example: "US West Coast".

  Default: NULL

- custom_sections:

  Logical. TRUE/FALSE; indicate whether to retain the previous report's
  customized sectioning. If `TRUE`, the outline follows the previous
  report; if `FALSE`, it uses the standard outline and carries over
  custom sections.

  Default: TRUE

- new_section:

  String. Names of section(s) (e.g., "Special Section") or subsection(s)
  (e.g., a section within the introduction) that will be added to the
  document. Please make a short list if \>1 section/subsection will be
  added. The template will be created as a quarto document, added into
  the skeleton, and saved for reference.

  Default: NULL

- section_location:

  String. Where new section(s)/subsection(s) will be added to the
  skeleton template. Please use the notation of 'placement-section'. For
  example, 'in-introduction' signifies that the new content would be
  created as a child document and added into the 02_introduction.qmd. To
  add \>1 (sub)section, make the location a list corresponding to the
  order of (sub)section names listed in the 'new_section' parameter.

  Default: NULL

- figures_dir:

  Path. The location of the "figures" folder, which contains figures
  files

  Default: getwd()

- tables_dir:

  Path. The location of the "tables" folder, which contains tables files

  Default: getwd()

- reset_tables_and_figures:

  Logical. TRUE/FALSE; indicate whether to reset the tables and figures
  Quarto documents.

  Default: FALSE

- reset_authors:

  Logical. TRUE/FALSE; indicate whether to reset report authorship; only
  applies when `authors` is also supplied.

  Default: FALSE

## Value

The result of the final file operation when report documents are reset;
otherwise, `NULL`. The main effect is creating and updating report files
in `file_dir`– i.e., a new folder of pre-filled assessment report files
for the next assessment cycle.

## Details

This function is designed so a report made from
[`asar::create_template()`](nmfs-ost.github.io/asar/reference/create_template.md)
can be called and updated with the following:

- year (`year`)

- model results (`model_results`)

- authorship (`authors`)

- region (`region`)

- custom sections (`custom_sections `)

- new sections (`new_section and section_location`)

- figure and table folder locations (`figures_dir and tables_dir`)

- format (`format`)

- check standard structure against current structure (performed
  automatically)

This function performs three major tasks: (1) copies all files from the
old directory to the new one, (2) updates the skeleton according the the
input arguments using the
[`rerender_skeleton()`](nmfs-ost.github.io/asar/reference/rerender_skeleton.md)
function, and (3) if desired, resets your figures and tables documents.

## See also

[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md),
[`rerender_skeleton()`](nmfs-ost.github.io/asar/reference/rerender_skeleton.md),
[`create_figures_doc()`](nmfs-ost.github.io/asar/reference/create_figures_doc.md),
[`create_tables_doc()`](nmfs-ost.github.io/asar/reference/create_tables_doc.md)

## Examples

``` r
if (FALSE) { # \dontrun{
update_report(
  previous_file_dir = "~/testing/goa_2023/report",
  file_dir = "~/testing/goa_2025",
  model_results = "../new_std_res.rda"
)

update_report(
  previous_file_dir = "report_a",
  file_dir = "report_b",
  year = 2027,
  authors = c("John Doe" = "NEFSC"),
  reset_authors = TRUE
)
} # }
```
