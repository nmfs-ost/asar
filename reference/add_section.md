# Add a new section or subsection to a template

Add a new section or subsection to a template

## Usage

``` r
add_section(
  subdir = NULL,
  custom_sections = NULL,
  new_section = NULL,
  section_location = NULL
)
```

## Arguments

- subdir:

  Path or `NULL`. Directory where the new section files are saved. In
  create_template, this defaults to the location where the template is
  saved.

  Default: NULL

- custom_sections:

  List of existing sections to include in a custom template (rather than
  the default for stock assessments in your region). If adding a new
  section, also use arguments 'new_section' and 'section_location'.

  Default: NULL

  Options: sections within
  `list.files(system.file("templates", "skeleton", package = "asar"))`.
  The name of the section, rather than the name of the file, can be used
  (e.g., 'abstract' rather than '00_abstract.qmd').

- new_section:

  String. Names of section(s) (e.g., "Special Section") or subsection(s)
  (e.g., a section within the introduction) that will be added to the
  document. Please make a short list if \>1 section/subsection will be
  added. The template will be created as a quarto document, added into
  the skeleton, and saved for reference.

  Default: NULL

- section_location:

  String. Where new section(s)/subsection(s) will be added to the
  skeleton template. Please use the notation of 'placement-section'. For
  example, 'in-introduction' signifies that the new content would be
  created as a child document and added into the 02_introduction.qmd. To
  add \>1 (sub)section, make the location a list corresponding to the
  order of (sub)section names listed in the 'new_section' parameter.

  Default: NULL

## Value

The updated section list when `custom_sections` is supplied; otherwise,
`NULL`.

## Details

New sections can be placed before ("before-") or after ("after-") an
existing section, or within ("in-") a section as a child document. The
function creates the files and section list used by
[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md).

## See also

[`create_template()`](nmfs-ost.github.io/asar/reference/create_template.md),
[`add_base_section()`](nmfs-ost.github.io/asar/reference/add_base_section.md),
[`add_child()`](nmfs-ost.github.io/asar/reference/add_child.md)

## Examples

``` r
add_section(
  new_section = "Ecosystem Considerations", section_location = "after-discussion",
  custom_sections = c("introduction.qmd", "model.qmd", "results.qmd", "discussion.qmd"),
  subdir = tempdir()
)
#> [1] "introduction.qmd"             "model.qmd"                   
#> [3] "results.qmd"                  "discussion.qmd"              
#> [5] "ecosystem_considerations.qmd"
```
