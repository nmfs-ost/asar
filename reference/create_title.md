# Create a stock assessment report title

Create a stock assessment report title

## Usage

``` r
create_title(
  type = "skeleton",
  office = "",
  species = "species",
  spp_latin = NULL,
  region = NULL,
  year = format(Sys.Date(), "%Y"),
  complex = NULL
)
```

## Arguments

- type:

  String. Report template type.

  Default: "sar"

  Options: "sar" (Stock Assessment Report), "nemt" (Northeast Management
  Track), "pfmc" (Pacific Fishery Management Council), "safe" (Stock
  Assessment and Fishery Evaluation)

- office:

  String. Regional Fisheries Science Center producing the report.

  Default: NULL

  Options: "AFSC", "NEFSC", "NWFSC", "PIFSC", "SEFSC", "SWFSC"

- species:

  String. Common name of target species. Split multi-word names with
  space and capitalize first letter(s). Example: "Dover sole".

  Default: "species"

- spp_latin:

  String. Latin name of target species. Example: "Pomatomus saltatrix".

  Default: NULL

- region:

  String. Full name of the stock's sub-region, if applicable. If the
  region is not specified for your center or species, leave default.
  Example: "US West Coast".

  Default: NULL

- year:

  Number. Year the assessment is conducted.

  Default: format(as.POSIXct(Sys.Date(), format = "%YYYY-%mm-%dd"),
  "%Y")

- complex:

  Logical or `NULL`. TRUE/FALSE; indicate whether the species is a
  species complex.

  Default: NULL

## Value

A character string containing the report title.

## See also

[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md),
[`create_citation()`](nmfs-ost.github.io/asar/reference/create_citation.md)

## Examples

``` r
create_title(
  type = "SAR", office = "SEFSC", species = "Red Snapper",
  spp_latin = "Lutjanus campechanus", region = "South Atlantic",
  year = 2024
)
#> [1] "SEDAR XX Assessment Report for Red Snapper (Lutjanus campechanus) in the South Atlantic in 2024"
```
