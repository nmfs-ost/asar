# Create a Quarto document of figures

Create a Quarto document of figures

## Usage

``` r
create_figures_doc(subdir = getwd(), figures_dir = getwd())
```

## Arguments

- subdir:

  Path. Directory containing the assessment report template.

  Default: getwd()

- figures_dir:

  Path. Directory containing the `figures` folder.

  Default: getwd()

## Value

`NULL`. Writes or updates the Figures Quarto document in `subdir` with
chunks that load and display figures created with `stockplotr`.

## Details

In the case that the figures document has already been created, a set of
figures has already been added, and then more figures were added to the
figures folder: rerunning `create_figures_doc()` will append the new
figures to the figures document (and will not overwrite it). If a figure
already exists in the figures document, it will be skipped and a message
will be printed to the console.

## See also

[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md),
[`create_tables_doc()`](nmfs-ost.github.io/asar/reference/create_tables_doc.md)

## Examples

``` r
if (FALSE) { # \dontrun{
create_figures_doc(
  subdir = getwd(),
  figures_dir = here::here()
)
} # }
```
