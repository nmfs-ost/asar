# Create blank templates for SIS data transfer

Create blank templates for SIS data transfer

## Usage

``` r
create_blank_sis(dir = getwd())
```

## Arguments

- dir:

  Path. Directory in which to save the blank SIS templates
  ("sis_assmt_template.csv" and "sis_ts_template.csv") used to hold data
  that will be transmitted to SIS.

  Default: getwd()

## Value

Download status values for any templates created, or `NULL` if both
files already exist. Creates the templates in `dir` when needed.

## See also

[`export_to_sis()`](nmfs-ost.github.io/asar/reference/export_to_sis.md)

## Examples

``` r
if (FALSE) { # \dontrun{
create_blank_sis(getwd())
} # }
```
