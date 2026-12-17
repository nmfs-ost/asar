# Split extra-wide tables into smaller tables and export

Split extra-wide tables into smaller tables and export

## Usage

``` r
export_split_tbls(
  tables_dir = NULL,
  plot_name = NULL,
  essential_columns = NULL
)
```

## Arguments

- tables_dir:

  Path. Directory containing the `tables` folder. Required.

- plot_name:

  String. Name of the RDA file containing the table.

- essential_columns:

  Numeric or character vector. Columns to repeat in each split table,
  specified by column position or name. Pass `NULL` to repeat no
  columns. Columns formatted as a sequence (e.g., 1:2 for columns 1-2,
  or 1 for a single column). Example: for the indices table, this could
  be the year column. This argument is required.

## Value

The number of split tables

## Examples

``` r
if (FALSE) { # \dontrun{
export_split_tbls(
  tables_dir = here::here(),
  plot_name = "bnc_table.rda",
  essential_columns = 5
)

export_split_tbls(
  tables_dir = getwd(),
  plot_name = "indices.abundance_table.rda",
  essential_columns = 1:2
)
} # }
```
