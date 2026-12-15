#' Add tagging structure to LaTeX documents produced from Quarto
#'
#' @inheritParams add_accessibility
#'
#' @returns The PDF compilation result when `compile` is `TRUE`; otherwise,
#'   `NULL`. Modifies the `.tex` file.
#'
#' @details This function adds the LaTeX packages and content needed for PDF
#'   tagging. It modifies the rendered `.tex` file because Quarto does not allow
#'   edits before `documentclass`. Flextable-based tables are not tagged because
#'   flextable is not compatible with `tagpdf`.
#'   If the .tex file already contains a `\DocumentMetadata{}` block (written
#'   by Quarto 1.8 and later when `pdf-standard` is set in the YAML), the block is
#'   kept and only the additional `\tagpdfsetup{}` options are inserted after it,
#'   since LaTeX does not allow two `\DocumentMetadata` declarations.
#'
#' @seealso [add_accessibility()], [add_alttext()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#' create_template(
#'   new_template = TRUE,
#'   format = "pdf",
#'   office = "NWFSC",
#'   region = "U.S. West Coast",
#'   species = "Dover sole",
#'   spp_latin = "Microstomus pacificus",
#'   year = 2010,
#'   authors = c("John Snow" = "AFSC", "Danny Phantom" = "NEFSC", "Patrick Star" = "SEFSC-ML"),
#'   include_affiliation = TRUE,
#'   new_section = "an_additional_section",
#'   section_location = "after-introduction"
#' )
#'
#' quarto::quarto_render(file.path(getwd(), "report", "SAR_USWC_Dover_sole_skeleton.qmd"))
#'
#' add_tagging(
#'   x = "SAR_USWC_Dover_sole_skeleton.tex",
#'   dir = file.path(getwd(), "report"),
#'   compile = TRUE
#' )
#' }
#'
add_tagging <- function(
  x = list.files(getwd())[grep("skeleton.tex", list.files(getwd()))],
  dir = getwd(),
  compile = TRUE,
  rename = NULL
) {
  if (length(x) == 0) {
    cli::cli_abort(c(
      message = "Report .tex file not found.",
      "i" = "`x` entered as an empty character",
      "i" = "`dir` entered as {dir}"
    ))
  }
  # Read latex file
  tex_file <- readLines(fs::path(dir, x))

  # Identify line where the new accessibility content should be added after
  line_after <- grep("\\PassOptionsToPackage\\{dvipsnames\\,svgnames\\,x11names\\}\\{xcolor\\}", tex_file)
  
  # Quarto v1.8+ writes its own \DocumentMetadata{} block when
  # `pdf-standard` is in the YAML. LaTeX aborts on a second declaration,
  # so detect it and only add \tagpdfsetup{} options after that block instead.
  
  # Find the first DocumentMetadata block, written by Quarto when pdf-standard is
  # set or provided elsewhere in the TeX file
  start <- grep("^\\s*\\\\DocumentMetadata\\s*\\{", tex_file)
  if (length(start) == 0) {
    metadata_end <- 0L
  } else {
    start <- start[1]
    depth <- 0L

    # Count braces because DocumentMetadata may span more than one line.
    metadata_end <- 0L
    for (i in seq(start, length(tex_file))) {
      opens <- lengths(regmatches(tex_file[i], gregexpr("\\{", tex_file[i])))
      closes <- lengths(regmatches(tex_file[i], gregexpr("\\}", tex_file[i])))
      depth <- depth + opens - closes

      if (depth <= 0L) {
        metadata_end <- i
        break
      }
    }

    if (metadata_end == 0L) {
      cli::cli_abort(
        "Unbalanced braces in existing {.code \\DocumentMetadata} block."
      )
    }
  }  
  has_metadata <- metadata_end > 0
  # Acessibility additions before /documentclass
  line_to_add <- "\\input{accessibility.tex}"
 # Add line into file (top of file unless a metadata block already exists)
  tex_file <- append(tex_file, line_to_add, after = metadata_end)
  # Add in . from default quarto issue
  # \hypersetup{linkcolor=}
  issue_color <- grep("\\hypersetup\\{linkcolor=\\}", tex_file)
  if (length(issue_color) > 1) {
    cli::cli_alert_warning("Failed to solve ~ ! LaTeX Error: Unknown color ''.")
  } else {
    tex_file[issue_color] <- gsub(
      "(linkcolor=)",
      "\\1.",
      tex_file[issue_color]
    )
  }
  # Comment out microtype package
  microtype_line1 <- grep("\\IfFileExists\\{microtype.sty\\}\\{\\% use microtype if available", tex_file)
  microtype_chunk <- paste0(
    "% ", tex_file[microtype_line1:(microtype_line1 + 3)]
  )
  tex_file[microtype_line1:(microtype_line1 + 3)] <- microtype_chunk

  # add in tagpdf notation for tables if tables exist
  tex_file <- id_num_headers(tex_file)

  # Export file
  write(tex_file, file = file.path(dir, ifelse(!is.null(rename), glue::glue("{rename}.tex"), x)))

  # Add accessibility.tex to directory
  if (has_metadata) {
    # Metadata already declared upstream; only pass on the tagpdf options
    accessibility <- "\\tagpdfsetup{activate, page/tabsorder=structure, math/setup=mathml-SE}\n"
  } else {
    accessibility <- paste0(
      "\\DocumentMetadata{%", "\n",
      "  ", "lang = en-us,", "\n",
      # "  ", "testphase={phase-III,math,table,title},", "\n",
      "  ", "pdfversion = 2.0,", "\n",
      "  ", "pdfstandard = ua-2,", "\n",
      "  ", "tagging = on,", "\n",
      "  ", "tagging-setup = {math/setup=mathml-SE}", "\n",
      # "  ", "pdfstandard=a-4f", "\n",

      # "  ", "% testphase={phase-II, tabular, graphic}%", "\n",
      # "  ", "% testphase={phase-II,math, tabular, graphic}% TOC Does not work", "\n",
      # "  ", "% testphase={phase-III,math}% TOC works", "\n",
      "}", "\n",
      "\\tagpdfsetup{activate, page/tabsorder=structure}", "\n",
      "% Use the following to fix bug in November 2023 download of LaTeX", "\n",
      "% \\ExplSyntaxOn", "\n",
      "% \\cs_generate_variant:Nn__tag_prop_gput:Nnn{cnx}", "\n",
      "% \\ExplSyntaxOff", "\n",
      "%", "\n"
    )
  }

  # Save accessibility partial
  utils::capture.output(cat(accessibility), file = file.path(dir, "accessibility.tex"), append = FALSE)
  cli::cli_alert_success("______Tagging structure added to tex file.______")
  if (compile) {
    # Find name for the previously rendered report
    # prev_report_name <- list.files(dir, pattern = ".pdf")
    # if (length(prev_report_name) > 1) {
    #   cli::cli_alert_info("______Multiple pdfs found in directory, defaulting to the tex file name______")
    #   pdf_report_name <- NULL
    # }
    # pdf_report_name <- ifelse(is.null(rename), prev_report_name, glue::glue("{rename}.pdf"))
    # if (length(prev_report_name) == 0) {
    #   cli::cli_alert_info("______No previous report found, defaulting to the tex file name______")
    #   pdf_report_name <- NULL
    # }
    # Render the report
    cli::cli_alert_info("______Compiling in progress - This can take a while...______")
    # test if this can be done when skeleton is in different folder than the wd
    # tinytex::lualatex(
    #   file = file.path(dir, ifelse(!is.null(rename), glue::glue("{rename}.tex"), x)),
    #   pdf_file = pdf_report_name
    # )
    withr::with_dir(
      # changes the working directory only for rendering the tex file
      dir,
      tinytex::lualatex(file.path(ifelse(
        !is.null(rename),
        glue::glue("{rename}.tex"),
        x
      )))
    )
    cli::cli_alert_success("______Compiling finished______")
  }
    }
