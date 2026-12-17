# Create a title-page LaTeX document

Create a title-page LaTeX document

## Usage

``` r
create_titlepage_tex(office = "", subdir, species = "")
```

## Arguments

- office:

  String. Primary science center writing the document.

  Default: ""

- subdir:

  Path. Directory in which to write the document. Required.

- species:

  String. Target species for the assessment.

  Default: ""

## Value

`NULL`. Writes `_titlepage.tex`, which contains formatting options for a
cover page, to `subdir`.

## See also

[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md)
