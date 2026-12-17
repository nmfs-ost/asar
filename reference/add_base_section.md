# Add selected sections to an outline

Add selected sections to an outline

## Usage

``` r
add_base_section(custom_sections = NULL)
```

## Arguments

- custom_sections:

  List of existing sections to include in a custom template (rather than
  the default for stock assessments in your region). If adding a new
  section, also use arguments 'new_section' and 'section_location'.

  Default: NULL

  Options: sections within
  `list.files(system.file("templates", "skeleton", package = "asar"))`.
  The name of the section, rather than the name of the file, can be used
  (e.g., 'abstract' rather than '00_abstract.qmd').

## Value

A list of filenames for the selected sections in the package templates.

## See also

[`add_section()`](nmfs-ost.github.io/asar/reference/add_section.md),
[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md)

## Examples

``` r
add_base_section(c("executive summary", "assessment", "results"))
#> [[1]]
#> [1] "01_executive_summary.qmd"
#> 
#> [[2]]
#> [1] "04a_assessment-configuration.qmd"
#> 
#> [[3]]
#> [1] "04b_assessment-results.qmd"
#> 
#> [[4]]
#> [1] "04c_assessment-sensitivity.qmd"
#> 
#> [[5]]
#> [1] "04d_assessment-benchmarks.qmd"
#> 
#> [[6]]
#> [1] "04e_assessment-projections.qmd"
#> 
#> [[7]]
#> [1] "04b_assessment-results.qmd"
#> 
```
