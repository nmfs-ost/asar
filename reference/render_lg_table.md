# Split an extra-wide table into multiple tables

Split an extra-wide table into multiple tables

## Usage

``` r
render_lg_table(report_gt, essential_columns, tables_dir, plot_name)
```

## Arguments

- report_gt:

  `gt_tbl`. The extra-wide table to split.

- essential_columns:

  Numeric or character vector. Columns to repeat in each split table,
  specified by column position or name. Pass `NULL` to repeat no
  columns. Columns formatted as a sequence (e.g., 1:2 for columns 1-2,
  or 1 for a single column). Example: for the indices table, this could
  be the year column. This argument is required.

- tables_dir:

  Path. Directory containing the `tables` folder. Required.

- plot_name:

  String. Name of the RDA file containing the table.

## Value

An integer giving the number of split tables.

## See also

[`create_tables_doc()`](nmfs-ost.github.io/asar/reference/create_tables_doc.md),
[`export_split_tbls()`](nmfs-ost.github.io/asar/reference/export_split_tbls.md),
[`ID_tbl_length_class()`](nmfs-ost.github.io/asar/reference/ID_tbl_length_class.md),
[`ID_tbl_width_class()`](nmfs-ost.github.io/asar/reference/ID_tbl_width_class.md)

## Examples

``` r
if (FALSE) { # \dontrun{
render_lg_table(
  report_gt = indices_table,
  essential_columns = 1,
  tables_dir = here::here(),
  plot_name = "indices.abundance_table.rda"
)

render_lg_table(
  report_gt = important_table,
  essential_columns = 1:3,
  tables_dir = "data",
  plot_name = "bnc_table.rda"
)
} # }
```
