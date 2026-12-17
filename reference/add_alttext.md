# Add alternative text to a LaTeX document

**\[deprecated\]**

This function was deprecated because Quarto v1.9 and higher supports
incorporating alternative text in code chunks and in-text for documents.

## Usage

``` r
add_alttext(
  x = list.files(getwd())[grep("skeleton.tex", list.files(getwd()))],
  dir = getwd(),
  alttext_csv = file.path(getwd(), "captions_alt_text.csv"),
  compile = TRUE,
  rename = NULL,
  tagged = TRUE
)
```

## Arguments

- x:

  Path. Name of the `.tex` file to modify.

  Default:
  `list.files(getwd())[grep("skeleton.tex", list.files(getwd()))]`

- dir:

  Path. The directory containing the .tex file.

  Default: getwd()

- alttext_csv:

  Path. CSV file containing alternative text and captions

  Default: file.path(getwd(), "captions_alt_text.csv")

- compile:

  Logical. TRUE/FALSE; indicate whether to render the modified `.tex`
  file to PDF.

  Default: TRUE

- rename:

  String or `NULL`. Optional new name for the modified `.tex` file,
  without the extension. If `NULL`, the original file is overwritten.

  Default: NULL

- tagged:

  Logical. TRUE/FALSE; indicate whether the input `.tex` file has text
  added via the `tagpdf` package to yield tagging in the compiled PDF.

  Default: TRUE

## Value

The PDF compilation result when `compile` is `TRUE`; otherwise, `NULL`.
Modifies the `.tex` file.

## Details

Alternative text is read from the RDA files or `captions_alt_text.csv`
created by exporting `stockplotr` figures/tables. Custom CSV files must
contain `label` and `alt_text` columns, with `label` matching the figure
label in the document. When `compile` is `TRUE`, this format requires
[`add_tagging()`](nmfs-ost.github.io/asar/reference/add_tagging.md)
unless `tagged` is `FALSE`.

## See also

[`add_accessibility()`](nmfs-ost.github.io/asar/reference/add_accessibility.md),
[`add_tagging()`](nmfs-ost.github.io/asar/reference/add_tagging.md)

## Examples

``` r
if (FALSE) { # \dontrun{
create_template(
  new_template = TRUE,
  format = "pdf",
  office = "NWFSC",
  region = "U.S. West Coast",
  species = "Dover sole",
  spp_latin = "Microstomus pacificus",
  year = 2010,
  authors = c("John Snow" = "AFSC", "Danny Phantom" = "NEFSC", "Patrick Star" = "SEFSC-ML"),
  model_results = "Report.sso",
  model = "SS3",
  new_section = "an_additional_section",
  section_location = "after-introduction",
  figures_dir = getwd()
)

quarto::quarto_render(file.path(getwd(), "report", "SAR_USWC_Dover_sole_skeleton.qmd"))

add_alttext(
  x = "SAR_USWC_Dover_sole_skeleton.tex",
  dir = file.path(getwd(), "report"),
  alttext_csv = "my_alttext_file.csv",
  compile = FALSE,
  rename = "SAR_Dover_sole_tagged"
)
} # }
```
