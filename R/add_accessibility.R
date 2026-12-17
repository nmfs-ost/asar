#' Add accessibility features to a LaTeX document
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `add_alttext()` is being deprecated, but will be
#' available until October 1, 2027. In response, this function will
#' not be necessary after that date and will be deprecated as well.
#'
#' Previously modifies a LaTeX report file to improve document accessibility. This function
#' automates the process of adding PDF tagging and integrating alternative text
#' for figures and tables.
#'
#' @param x Path. Name of the `.tex` file to modify.
#'
#' Default: \verb{`r paste(deparse(formals(add_accessibility)[["x"]]), collapse = " ")`}
#'
#' @param dir Path. The directory containing the .tex file.
#'
#' Default: `r paste(deparse(formals(add_accessibility)[["dir"]]), collapse = " ")`
#'
#' @param alttext_csv Path. CSV file containing alternative text and captions
#'
#' Default: `r paste(deparse(formals(add_accessibility)[["alttext_csv"]]), collapse = " ")`
#'
#' @param compile Logical. TRUE/FALSE; indicate whether to render the modified
#'   `.tex` file to PDF.
#'
#' Default: `r paste(deparse(formals(add_accessibility)[["compile"]]), collapse = " ")`
#'
#' @param rename String or `NULL`. Optional new name for the modified `.tex`
#'   file, without the extension. If `NULL`, the original file is overwritten.
#'
#' Default: `r paste(deparse(formals(add_accessibility)[["rename"]]), collapse = " ")`
#'
#' @details
#' This function acts as a wrapper for the asar package's accessibility
#' workflow. It first applies document tagging via \link[asar]{add_tagging} and then
#' injects alternative text using \link[asar]{add_alttext}.
#'
#' @returns No return value. Modifies files on disk and optionally renders a .pdf.
#'
#' @seealso [add_alttext()], [add_tagging()]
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
#'   author = c("John Snow" = "AFSC", "Danny Phantom" = "NWFSC", "Patrick Star" = "SEFSC-ML"),
#'   model_results = output,
#'   model = "SS3",
#'   new_section = "an_additional_section",
#'   section_location = "after-introduction"
#' )
#'
#' quarto::quarto_render(file.path(getwd(), "report", "SAR_USWC_Dover_sole_skeleton.qmd"))
#'
#' add_accessibility(
#'   x = "SAR_USWC_Dover_sole_skeleton.tex",
#'   dir = file.path(getwd(), "report"),
#'   alttext_csv = file.path(getwd(), "captions_alt_text.csv"),
#'   compile = TRUE
#' )
#' }
#'
add_accessibility <- function(
  x = list.files(getwd())[grep("skeleton.tex", list.files(getwd()))],
  dir = getwd(),
  alttext_csv = file.path(getwd(), "captions_alt_text.csv"),
  compile = TRUE,
  rename = NULL
) {
  # Add tagpdf pkg to template and create accessibility.tex
  add_tagging(
    x = x,
    dir = dir,
    compile = FALSE,
    rename = rename
  )
  # add alternative text to template
  add_alttext(
    x = ifelse(is.null(rename), x, glue::glue("{rename}.tex")),
    dir = dir,
    compile = compile,
    tagged = TRUE,
    rename = NULL,
    alttext_csv = alttext_csv
  )
}
