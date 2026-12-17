# Create a YAML header for a Quarto document

Create a YAML header for a Quarto document

## Usage

``` r
create_yaml(
  format = "pdf",
  office = NULL,
  region = NULL,
  species = "species",
  spp_latin = NULL,
  spp_image = NULL,
  year = NULL,
  bib_name = NULL,
  author_list = NULL,
  title = "[TITLE]",
  rerender_skeleton = FALSE,
  prev_skeleton = NULL,
  prev_format = NULL,
  parameters = TRUE,
  custom_params = NULL,
  type = "SAR"
)
```

## Arguments

- format:

  String. Report rendering format. Note: "docx" is currently unsupported
  and will default to "pdf".

  Default: "pdf"

  Options: "pdf", "html"

- office:

  String. Regional Fisheries Science Center producing the report.

  Default: NULL

  Options: "AFSC", "NEFSC", "NWFSC", "PIFSC", "SEFSC", "SWFSC"

- region:

  String. Full name of the stock's sub-region, if applicable. If the
  region is not specified for your center or species, leave default.
  Example: "US West Coast".

  Default: NULL

- species:

  String. Common name of target species. Split multi-word names with
  space and capitalize first letter(s). Example: "Dover sole".

  Default: "species"

- spp_latin:

  String. Latin name of target species. Example: "Pomatomus saltatrix".

  Default: NULL

- spp_image:

  Path. Filepath to a custom species image to be used on the report
  cover. Supported file extension is .png. If empty, searches `asar`
  resources for a matching species name.

  Default: NULL

- year:

  Number or `NULL`. Year of the assessment.

  Default: NULL

- bib_name:

  String or `NULL`. Name of the bibliography file to add to the YAML
  (for example, `"asar.bib"`).

  Default: NULL

- author_list:

  Character vector or `NULL`. Preformatted author names and affiliations
  for the YAML made with
  [`add_authors()`](nmfs-ost.github.io/asar/reference/add_authors.md).

  Default: NULL

- title:

  String. Custom report title superceding the default composed in
  [`asar::create_title()`](nmfs-ost.github.io/asar/reference/create_title.md).
  Example: "Management Track Assessments Spring 2024".

  If species and region are provided, a title will be generated based on
  the report type, species, and region.

  Default: `"[TITLE]"`

- rerender_skeleton:

  Logical. TRUE/FALSE; indicate whether to update the existing skeleton
  YAML and structure (R parameters, preamble, and sectioning). Other
  files, such as `.qmd` child documents, remain unchanged.

  Default: FALSE

- prev_skeleton:

  Character vector or `NULL`. Lines from the existing skeleton file,
  typically read with
  [`readLines()`](https://rdrr.io/r/base/readLines.html).

  Default: NULL

- prev_format:

  String or `NULL`. Format used by the existing skeleton. Inherited from
  [`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md).

  Default: NULL

- parameters:

  Logical. TRUE/FALSE; indicate whether to include parameters in the
  YAML.

  Default: TRUE

- custom_params:

  List. Character vector of additional custom parameter names and values
  to include in the skeleton YAML. For example, a parameter "year2" and
  its value "2026" would have an entry of `c("year2" = "2026")`.
  Parameters automatically included: office, region, species (each of
  which are listed as individual parameters for this function, above).

  Default: NULL

- type:

  String. Report template type.

  Default: "SAR"

## Value

A character string containing the YAML header.

## See also

[`add_authors()`](nmfs-ost.github.io/asar/reference/add_authors.md),
[`format_quarto()`](nmfs-ost.github.io/asar/reference/format_quarto.md),
[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md),
[`rerender_skeleton()`](nmfs-ost.github.io/asar/reference/rerender_skeleton.md)

## Examples

``` r
if (FALSE) { # \dontrun{
my_author_list <- paste(
  "  - name: 'Patrick Star'",
  "    affiliations:",
  "      - name: 'NOAA Fisheries Southeast Fisheries Science Center'",
  "        address: '75 Virginia Beach Drive'",
  "        city: 'Miami'",
  "        state: 'FL'",
  "        postal-code: '33149'",
  sep = "\n"
)
create_yaml(
  rerender_skeleton = FALSE,
  prev_skeleton = NULL,
  title = "My title",
  author_list = my_author_list,
  author = c("Patrick Star" = "SEFSC"),
  office = "SEFSC",
  add_author = NULL,
  spp_image = NULL,
  species = "",
  spp_latin = NULL,
  region = NULL,
  format = "pdf",
  parameters = TRUE,
  custom_params = NULL,
  bib_name = "asar_references.bib",
  year = 2025
)
} # }
```
