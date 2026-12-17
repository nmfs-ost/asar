# Write an R chunk to a template

Write an R chunk to a template

## Usage

``` r
add_chunk(
  x,
  label = NULL,
  add_option = TRUE,
  chunk_option = c("warnings: false", "eval: true"),
  rmark_option = NULL
)
```

## Arguments

- x:

  String. Content to be written within the R chunk. Wrap in quotation
  marks ("").

- label:

  String or `NULL`. Name of the chunk in the `label:` section. Use snake
  case.

  Default: NULL

- add_option:

  Logical. TRUE/FALSE; indicate whether to add chunk options.

  Default: TRUE

- chunk_option:

  Character vector. Chunk options to add when `add_option` is `TRUE`.

  Default: c("warnings: false", "eval: true")

- rmark_option:

  Character vector or `NULL`. Additional options to add to the R chunk
  header.

  Default: NULL

## Value

A character string containing an R code chunk with the code supplied in
`x`.

## Examples

``` r
add_chunk("plot(cars$speed, cars$distance)")
#> [1] "```{r} \n#| warnings: false \n#| eval: true\nplot(cars$speed, cars$distance)\n``` \n"
```
