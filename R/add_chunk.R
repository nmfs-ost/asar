#' Write an R chunk to a template
#'
#' @param x String. Content to be written within the R chunk. Wrap in quotation marks ("").
#' @param label String or `NULL`. Name of the chunk in the `label:` section.
#'   Use snake case.
#'
#' Default: `r paste(deparse(formals(add_chunk)[["label"]]), collapse = " ")`
#'
#' @param add_option Logical. TRUE/FALSE; indicate whether to add chunk options.
#'
#' Default: `r paste(deparse(formals(add_chunk)[["add_option"]]), collapse = " ")`
#'
#' @param chunk_option Character vector. Chunk options to add when `add_option`
#'   is `TRUE`.
#'
#' Default: `r paste(deparse(formals(add_chunk)[["chunk_option"]]), collapse = " ")`
#'
#' @param rmark_option Character vector or `NULL`. Additional options to add to
#'   the R chunk header.
#'
#' Default: `r paste(deparse(formals(add_chunk)[["rmark_option"]]), collapse = " ")`
#'
#' @returns A character string containing an R code chunk with the code supplied
#'   in `x`.
#' @export
#'
#' @examples add_chunk("plot(cars$speed, cars$distance)")
add_chunk <- function(
  x,
  label = NULL,
  add_option = TRUE,
  chunk_option = c("warnings: false", "eval: true"),
  rmark_option = NULL
) {
  chunk <- paste0(
    "```{r", ifelse(add_option, paste0(c("", rmark_option), collapse = ", "), ""), "} \n"
  )
  if (!is.null(label)) {
    chunk <- paste0(
      chunk,
      "#| label: ", "'", label, "'", "\n"
    )
  }
  # Add output options
  chunk <- paste0(
    chunk,
    # "#| echo: ", echo, " \n",
    # "#| warning: ", warnings, " \n",
    # "#| eval: ", eval, " \n",
    ifelse(add_option & !is.null(chunk_option), paste0(paste0("#| ", chunk_option, collapse = " \n"), "\n"), "")
  )
  # if (add_option == TRUE) {
  #   for (i in seq_along(chunk_option)) {
  #     chunk <- paste0(chunk, "#| ", chunk_option[i], " \n")
  #   }
  # }
  paste0(chunk, x, "\n", "``` \n")
}
