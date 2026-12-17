# Write an R chunk to include a child document

Write an R chunk to include a child document

## Usage

``` r
add_child(x, label = NULL)
```

## Arguments

- x:

  Path. One or more `.qmd` child-document paths to include in the
  template. Options for additional sections are in the 'skeleton'
  folder. Appropriate files are .qmd files and are formatted as such:
  XX_section.qmd (i.e., not a, b, c... subfiles).

- label:

  String or `NULL`. Short label for each child document (one or two
  words maximum).

  Default: NULL

## Value

A character string containing an R chunk that includes the child
document.

## See also

[`add_section()`](nmfs-ost.github.io/asar/reference/add_section.md),
[`add_chunk()`](nmfs-ost.github.io/asar/reference/add_chunk.md)

## Examples

``` r
add_child("test_quarto.qmd", label = "test_doc")
#> [1] "\n {{< pagebreak >}} \n\n```{r, results='asis'}\n#| label: 'test_doc'\n#| eval: true\n#| echo: false\n#| warning: false\na <- knitr::knit_child('test_quarto.qmd', quiet = TRUE)\ncat(a, sep = '\\n')\n```\n"
```
