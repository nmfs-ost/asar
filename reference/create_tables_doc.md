# Create a Quarto document of tables

Only tables in an rda format (e.g., my_table.rda) will be imported.
Tables in other formats (e.g., .jpg, .png) are not supported; they lack
text recognition. See [the `asar` custom figures and tables
vignette](https://nmfs-ost.github.io/asar/articles/custom-figs-tabs.html#make-rdas)
for more information about making .rda files with custom tables.

## Usage

``` r
create_tables_doc(subdir = getwd(), tables_dir = getwd())
```

## Arguments

- subdir:

  Path. Directory containing the assessment report template.

  Default: getwd()

- tables_dir:

  Path. Directory containing the `tables` folder.

  Default: getwd()

## Value

`NULL`. Writes or updates the Tables Quarto document in `subdir` with
chunks that load and display tables created with `stockplotr`.

## Details

If your table is too wide to print on a portrait-oriented page, the page
will be rotated to landscape view. If if is too wide to print in
landscape view, it will be split into multiple tables. In this case, a
new rda will be created and is identifiable by the phrase "split" in the
filename (e.g., indices.abundance_table.rda will generate a new
indices.abundance_table_split.rda file), and column 1 will be repeated
across split tables. These tables will share the same caption. To
specify a different repeated column(s), use asar::export_split_tbls with
your preferred essential_columns value.

In the case that the tables document has already been created, a set of
tables has already been added, and then more tables were added to the
tables folder: rerunning `create_tables_doc()` will append the new
tables to the tables document (and will not overwrite it). If a table
already exists in the tables document, it will be skipped and a message
will be printed to the console.

## See also

[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md),
[`create_figures_doc()`](nmfs-ost.github.io/asar/reference/create_figures_doc.md),
[`export_split_tbls()`](nmfs-ost.github.io/asar/reference/export_split_tbls.md)

## Examples

``` r
if (FALSE) { # \dontrun{
create_tables_doc(
  subdir = getwd(),
  tables_dir = here::here()
)
} # }
```
