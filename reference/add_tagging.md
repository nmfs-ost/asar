# Add tagging structure to LaTeX documents produced from Quarto

Add tagging structure to LaTeX documents produced from Quarto

## Usage

``` r
add_tagging(
  x = list.files(getwd())[grep("skeleton.tex", list.files(getwd()))],
  dir = getwd(),
  compile = TRUE,
  rename = NULL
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

- compile:

  Logical. TRUE/FALSE; indicate whether to render the modified `.tex`
  file to PDF.

  Default: TRUE

- rename:

  String or `NULL`. Optional new name for the modified `.tex` file,
  without the extension. If `NULL`, the original file is overwritten.

  Default: NULL

## Value

The PDF compilation result when `compile` is `TRUE`; otherwise, `NULL`.
Modifies the `.tex` file.

## Details

This function adds the LaTeX packages and content needed for PDF
tagging. It modifies the rendered `.tex` file because Quarto does not
allow edits before `documentclass`. Flextable-based tables are not
tagged because flextable is not compatible with `tagpdf`. If the .tex
file already contains a `\DocumentMetadata{}` block (written by Quarto
1.8 and later when `pdf-standard` is set in the YAML), the block is kept
and only the additional `\tagpdfsetup{}` options are inserted after it,
since LaTeX does not allow two `\DocumentMetadata` declarations.

## See also

[`add_accessibility()`](nmfs-ost.github.io/asar/reference/add_accessibility.md),
[`add_alttext()`](nmfs-ost.github.io/asar/reference/add_alttext.md)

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
  include_affiliation = TRUE,
  new_section = "an_additional_section",
  section_location = "after-introduction"
)

quarto::quarto_render(file.path(getwd(), "report", "SAR_USWC_Dover_sole_skeleton.qmd"))

add_tagging(
  x = "SAR_USWC_Dover_sole_skeleton.tex",
  dir = file.path(getwd(), "report"),
  compile = TRUE
)
} # }
```
