#' Write an R chunk to include a child document
#'
#' @param x Path. One or more `.qmd` child-document paths to include in the
#'   template. Options for
#' additional sections are in the 'skeleton' folder. Appropriate files are .qmd
#' files and are formatted as such: XX_section.qmd (i.e., not a, b, c... subfiles).
#' @param label String or `NULL`. Short label for each child document (one or
#'   two words maximum).
#'
#' Default: `r paste(deparse(formals(add_child)[["label"]]), collapse = " ")`
#'
#' @returns A character string containing an R chunk that includes the child
#'   document.
#'
#' @seealso [add_section()], [add_chunk()]
#' @export
#'
#' @examples add_child("test_quarto.qmd", label = "test_doc")
add_child <- function(x,
                      label = NULL) {
  if (is.null(x)) cli::cli_abort("Child document selection (`x`) is NULL.")

  child <- c()
  for (i in seq_along(x)) {
    sec_num <- x[i]
    child_loop <- paste0(
      "\n",
      "```{r, results='asis'}", "\n",
      "#| label: ", "'",
      ifelse(is.null(label), NA, label[i]), "'", "\n",
      "#| eval: true", "\n",
      "#| echo: false", "\n",
      "#| warning: false", "\n",
      "a <- knitr::knit_child(", "'", sec_num, "'", ", quiet = TRUE)", "\n",
      "cat(a, sep = '\\n')", "\n",
      # ifelse checks for the 'tables' label and injects the extra code/comment
      ifelse(label[i] == "tables",
        "# Force LaTeX to render all floating tables before moving to the next section\ncat('\\n\\\\clearpage\\n')\n",
        ""
      ),
      "```", "\n"
    )
    child <- paste(child, child_loop, sep = "\n {{< pagebreak >}} \n")
  }
  child
}
