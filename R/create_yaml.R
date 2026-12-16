#' Create string for yml header in quarto file
#'
#' @inheritParams create_template
#' @param rerender_skeleton TRUE/FALSE; Update the skeleton YAML and structure
#' (R parameters, preamble, and skeleton sectioning) if relevant or indicated.
#' All files in your folder, such as the `.qmd` child docs, will remain as is.
#'
#' Default: FALSE
#' @param parameters Logical indicating whether to include parameters
#' in the yaml. Default is TRUE.
#' @param author_list A vector of strings containing pre-formatted author names
#' and affiliations that would be found in the format in a yaml of a quarto
#' file when using base R function `cat()`.
#' @param bib_name String. Name of a bib file being added into the yaml. For example,
#' "asar.bib".
#' @param prev_skeleton List. Vector of strings containing all the lines of the
#' previous skeleton file. File is read in using the function readLines from
#' base R.
#' @param prev_format String. Format that the previous skeleton was directed to
#' render to. Parameter is inherited from create_template.
#'
#' @return Create a string indicating the important formatting pieces for a
#' quarto file for a stock assessment report.
#' @export
#'
#' @examples
#' \dontrun{
#' my_author_list <- paste(
#'   "  - name: 'Patrick Star'",
#'   "    affiliations:",
#'   "      - name: 'NOAA Fisheries Southeast Fisheries Science Center'",
#'   "        address: '75 Virginia Beach Drive'",
#'   "        city: 'Miami'",
#'   "        state: 'FL'",
#'   "        postal-code: '33149'",
#'   sep = "\n"
#' )
#' create_yaml(
#'   rerender_skeleton = FALSE,
#'   prev_skeleton = NULL,
#'   title = "My title",
#'   author_list = my_author_list,
#'   author = c("Patrick Star" = "SEFSC"),
#'   office = "SEFSC",
#'   add_author = NULL,
#'   spp_image = NULL,
#'   species = "",
#'   spp_latin = NULL,
#'   region = NULL,
#'   format = "pdf",
#'   parameters = TRUE,
#'   custom_params = NULL,
#'   bib_name = "asar_references.bib",
#'   year = 2025
#' )
#' }
create_yaml <- function(
  format = "pdf",
  office = NULL,
  region = NULL,
  species = "species",
  spp_latin = NULL,
  spp_image = NULL,
  year = NULL,
  bib_name = NULL,
  author_list = NULL,
  title = "[TITLE]",
  rerender_skeleton = FALSE,
  prev_skeleton = NULL,
  prev_format = NULL,
  parameters = TRUE,
  custom_params = NULL,
  type = "SAR"
) {
  param_names <- custom_params |> names()
  param_values <- custom_params |> unname()

  # new accessibility-related additions
  lang_line <- "lang: en"
  knitr_line <- paste0(
    "knitr:", "\n",
    "  ", "opts_chunk:", "\n",
    "    ", "dev: 'cairo_pdf'"
  )
  ua_line <- paste0("  ", "  ", "pdf-standard: ua-2")

  # check first if want to rerender current skeleton
  if (rerender_skeleton) {
    # Extract yaml from current template
    yaml_lines <- grep("---", prev_skeleton)
    yaml <- unlist(prev_skeleton[yaml_lines[1]:yaml_lines[2]])
    # Change format if different
    # find format line
    if (prev_format == "pdf" & format == "html") {
      new_format <- unlist(stringr::str_split(format_quarto("html"), "\n"))
      # cat(new_format)
      yaml <- yaml[-(grep("pdf-engine:", yaml):(grep("output-file:", yaml) - 1))]
      yaml <- append(yaml, new_format[-length(new_format)], after = grep("cover:", yaml))
    }

    # add authors
    # if (any(!is.null(author))) {
    # add_authors <- NULL
    # for (i in seq_along(author_list)) {
    #   toad <- paste(author_list[[i]], sep = ",")
    #   add_authors <- paste0(add_authors, toad) # -> add_authors
    # }
    add_authors <- unlist(stringr::str_split(author_list, "\n"))
    # remove trailing \n from each author entry
    add_authors <- gsub("\n", "", add_authors)
    if (length(add_authors) > 0) {
      # check if the template was blank before
      author_line <- grep("author:", yaml)
      # Replacing the empty author if template was made before adding any authors
      if (grepl("- name: 'FIRST LAST'", yaml[author_line + 1])) {
        yaml <- yaml[-((author_line + 1):(author_line + 8))]
        yaml <- append(yaml, add_authors, after = utils::tail(grep("author:", yaml), n = 1))
      } else {
        yaml <- append(yaml, add_authors, after = utils::tail(grep("postal-code:", yaml), n = 1))
      }
    }

    # replace title
    # DOES NOT WORK when latin latex notation is in the title
    # TODO: replace {} in the latex notation
    yaml <- stringr::str_replace(yaml, yaml[grep("title:", yaml)], paste("title: ", title, sep = ""))

    # add accessibility-related lines
    if (!any(grepl("lang: en", yaml))) {
      yaml <- append(yaml, lang_line, after = grep("date:", yaml))
    }
    if (!any(grepl("cairo_pdf", yaml))) {
      yaml <- append(yaml, knitr_line, after = grep("echo:", yaml))
    }
    if (format == "pdf" & !any(grepl("pdf-standard: ua-2", yaml))) {
      yaml <- append(yaml, ua_line, after = grep("  pdf:", yaml))
    }

    # add in spp image/replace if specific
    if (!is.null(spp_image)) {
      yaml <- stringr::str_replace(yaml, yaml[grep("cover:", yaml)], paste("cover: ", spp_image, sep = ""))
    }

    # Replace output-file name
    out_name <- glue::glue("{tolower(gsub(' ', '_', species))}_{ifelse(type=='skeleton', 'SAR', type)}_{year}")
    yaml <- stringr::str_replace(yaml, yaml[grep("output-file: ", yaml)], paste("output-file: ", out_name, sep = ""))

    # Parameters
    # office, region, and species are default parameters
    if (parameters) {
      # check if params is already in yaml, if not then add in params: following with the other lines
      if (!grep("params:", yaml)) {
        yaml <- append(yaml, "params:", after = grep("output-file:", yaml))
      }
      # if species, office, and latin are updated - replace in space
      if (is.null(species)) {} else if (species == "species") {
        yaml <- stringr::str_replace(yaml, "species: '.*'", "species: ''")
      } else if (any(grepl("species: '.*'", yaml))) {
        yaml <- stringr::str_replace(yaml, "species: '.*'", paste0("species: '", species, "'"))
      }
      if (length(office) == 1 && !is.null(office) && any(grepl("office: '.*'", yaml))) {
        yaml <- stringr::str_replace(
          yaml,
          "office: '.*'",
          paste0("office: '\\gls{", tolower(office), "}'")
        )
      }
      if (!is.null(spp_latin) & any(grepl("spp_latin: '.*'", yaml))) {
        yaml <- stringr::str_replace(
          yaml,
          "spp_latin: '.*'",
          paste0("spp_latin: '", spp_latin, "'")
        )
      }
      if (is.na(region)) {
        region <- NULL
      }
      if (!is.null(region) && any(grepl("region: '.*'", yaml))) {
        yaml <- stringr::str_replace(
          yaml,
          "region: '.*'",
          paste0("region: '", region, "'")
        )
      }
      # if params are not entered - use previous ones else change
      # TODO: add check for params not being replicated of default
      if (!is.null(param_names) | !is.null(param_values)) {
        if (length(param_names) != length(param_values)) {
          print("Please define ALL parameter names and values in `custom_params`.")
        } else {
          add_params <- NULL
          for (i in seq_along(param_names)) {
            toad <- paste("  ", " ", param_names[i], ": ", "'", param_values[i], "'", sep = "")
            add_params <- c(add_params, toad)
          } # close loop
          # add params into yaml
          yaml <- append(yaml, add_params, after = grep("params:", yaml))
        } # close check
      } # close if adding add'l params
    } # close if params to be included in template

    # add bib file name
    if (!is.null(bib_name)) {
      bib_format <- paste("-  bibliography_files/", bib_name, sep = "")
      # add to yaml
      yaml <- append(yaml, bib_format, after = grep("bibliography:", yaml))
    }

    yaml <- paste(yaml, collapse = " \n")
  } else { # not rerendering skeleton
    # Creating YAML
    yaml <- paste0(
      # start YAML notation
      "---", "\n",

      # Tile
      "title: ", title, "\n",

      # Author
      "author:", "\n"
    )
    # Add authors
    add_authors <- NULL
    for (i in seq_along(author_list)) {
      toad <- paste(author_list[[i]], sep = ",")
      add_authors <- paste0(add_authors, toad) # -> add_authors
    }
    yaml <- paste0(yaml, add_authors)

    # Add other parts
    yaml <- paste0(
      yaml,
      # Date
      "date: today", "\n",
      knitr_line, "\n",
      lang_line, "\n",
      "keep-tex: true \n",
      # "mainfont: 'Latin Modern Sans' \n",
      "tbl-pos: 't' \n",
      "echo: false \n"
    )

    # Add species image on title page
    if (species == "species") {
      yaml <- paste0(
        yaml,
        "cover: ", "\n"
      )
    } else if (is.null(spp_image)) {
      yaml <- paste0(
        yaml,
        # image as pulled in from above
        "cover: ", spp_image, "\n"
      )
    } else {
      yaml <- paste0(
        yaml,
        # image as pulled in from above
        "cover: support_files/", gsub(" ", "_", species), ".png", "\n"
      )
    }

    # Add lualatex engine
    if (format == "pdf") {
      yaml <- paste0(
        yaml,
        "pdf-engine: lualatex", "\n"
      )
    }
    # Add quarto format
    # quarto_formatting <- format_quarto(format = format)

    # Formatting
    yaml <- paste0(
      yaml,
      format_quarto(
        format = format,
        type = type
      ),
      # Add in output file name (Rendered name of pdf)
      "output-file: '", stringr::str_replace_all(species, " ", "_"), ifelse(is.null(species), "SAR_", "_SAR_"), year, "'", " \n",
      if (!is.null(type) && tolower(type) == "isc") {
        paste0(
          "crossref:\n",
          "  custom:\n",
          "    - kind: float\n",
          "      key: supptbl\n",
          "      latex-env: supptbl\n",
          "      reference-prefix: Table S\n",
          "      space-before-numbering: false\n",
          "      latex-list-of-description: Executive Summary Table\n",
          "    - kind: float\n",
          "      key: suppfig\n",
          "      latex-env: suppfig\n",
          "      reference-prefix: Figure S\n",
          "      space-before-numbering: false\n",
          "      latex-list-of-description: Executive Summary Figure\n"
        )
      }
    )

    # Add lua filters for compliance
    # PLACEHOLDER: Uncomment once .lua text is built

    # yaml <- paste0(yaml,
    #                # "contributes:", "\n",
    #                "filters:", "\n",
    #                "  ", "  ", "- acronyms.lua", "\n",
    #                "  ", "  ", "- accessibility.lua", "\n")

    # Parameters
    # office, region, and species are default parameters
    if (parameters) {
      office_val <- ifelse(is.null(office) || office == "", "", paste0("\\gls{", tolower(office), "}"))
      yaml <- paste0(
        yaml, "params:", "\n",
        "  ", " ", "office: ", "'", office_val, "'", "\n",
        "  ", " ", "species: ", "'", species, "'", "\n",
        "  ", " ", "spp_latin: ", "'", spp_latin, "'", "\n",
        "  ", " ", "region: ", "'", region, "'", "\n"
      )

      # Add more parameters if indicated
      if (!is.null(param_names) & !is.null(param_values)) {
        # check there are the same number of names and values
        if (length(param_names) != length(param_values)) {
          print("Please define ALL parameter names and values in `custom_params`.")
        } else {
          add_params <- NULL
          for (i in seq_along(param_names)) {
            toad <- paste("  ", " ", param_names[i], ": ", "'", param_values[i], "'", "\n", sep = "")
            add_params <- paste0(add_params, toad)
          } # close loop
        } # close check
        yaml <- paste0(yaml, add_params)
      } # close if adding add'l params
    } # close if params to be included in template

    # Add style guide
    # create_style_css(species = species, savedir = subdir)

    # yaml <- paste0(
    #   yaml,
    #   "css: styles.css", "\n"
    # )

    # Add option for bib file
    bib <- glue::glue(
      "bibliography: ", "\n"
    )
    bib_all <- paste0("  ", "- ", paste0("bibliography_files/", bib_name), "\n", collapse = "")
    bib <- glue::glue("{bib} \n {bib_all}")
    yaml <- paste(yaml, bib, sep = "")
    # add citation style
    yaml <- paste0(
      yaml,
      "csl: support_files/cjfas.csl\n"
    )
    # }

    # Close yaml
    yaml <- glue::glue("{yaml}---\n")
  }
  # return finished yaml string
  yaml
}
