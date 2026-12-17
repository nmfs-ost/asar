# Create an in-header LaTeX document

Create an in-header LaTeX document

## Usage

``` r
create_inheader_tex(species = NULL, year = NULL, subdir, bib_file = TRUE)
```

## Arguments

- species:

  String or `NULL`. Common species name used in the page header.

  Default: NULL

- year:

  Number or `NULL`. Assessment year. If `NULL`, the current year is
  used.

  Default: NULL

- subdir:

  Path. Directory in which to write the document. Required.

- bib_file:

  Logical. TRUE/FALSE; indicate whether to include the `journals`
  bibliography package.

  Default: TRUE

## Value

`NULL`. Writes `in-header.tex` to `subdir`.

## See also

[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md)
