# Add formatting arguments to a Quarto YAML header

Add formatting arguments to a Quarto YAML header

## Usage

``` r
format_quarto(format = "pdf", type = "sar")
```

## Arguments

- format:

  String. Report rendering format. Note: "docx" is currently unsupported
  and will default to "pdf".

  Default: "pdf"

  Options: "pdf", "html"

- type:

  String. Report template type.

  Default: "sar"

  Options: "sar" (Stock Assessment Report), "nemt" (Northeast Management
  Track), "pfmc" (Pacific Fishery Management Council), "safe" (Stock
  Assessment and Fishery Evaluation)

## Value

A character string containing YAML formatting options.

## See also

[`create_yaml()`](nmfs-ost.github.io/asar/reference/create_yaml.md),
[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md)

## Examples

``` r
if (FALSE) { # \dontrun{
format_quarto(format = "pdf")
} # }
```
