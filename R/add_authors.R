#' Format authors for skeleton
#'
#' @inheritParams create_template
#' @param rerender_skeleton Logical. TRUE/FALSE; indicate whether to update the skeleton YAML and structure
#' (R parameters, preamble, and skeleton sectioning) if relevant or indicated.
#' All files in your folder, such as the `.qmd` child docs, will remain as is.
#'
#' Default: `r paste(deparse(formals(add_authors)[["rerender_skeleton"]]), collapse = " ")`
#' @param prev_skeleton A character vector of the previous skeleton file read in through \code{readLines()}
#'
#' @returns A list of authors formatted for a yaml in quarto. Viewable by running the
#' return object inside of cat() for each part of the list.
#' @export
#'
#' @examples
#' \dontrun{
#' add_authors(
#'   authors = c("Danny Phantom" = "SWFSC-LJCA", "John Snow" = "AFSC-ABL", "Jane Doe" = "NWFSC-SWA"),
#'   rerender_skeleton = FALSE
#' )
#' }
add_authors <- function(
    authors,
    rerender_skeleton = FALSE,
    prev_skeleton = NULL,
    type = "sar") {
  # Support corporate / working-group authorship (e.g., "ISC Billfish Working Group") for ISC reports
  if (!is.null(authors) && tolower(type) == "isc" && is.null(names(authors))) {
    authors <- stats::setNames(rep("", length(authors)), authors)
  }

  # Set author into proper format - will get overwritten later if rerender = T
  author_names <- names(authors)

  if (!is.null(authors)) {
    if (any(!nzchar(names(authors))) | is.null(names(authors))) {
      cli::cli_abort(c(
        "x" = "{.var authors} format is incorrect.",
        "i" = "Check that {.var authors} includes names and affiliations for all authors.",
        "i" = "Example: Jane Doe at the NWFSC Seattle, Washington office is formatted as `c('Jane Doe'='NWFSC-SWA')`."
      ))
    }
  }

  # Get authors into readable format for ordering
  authors <- data.frame(name = author_names, office = authors, row.names = NULL)

  # Check if rerender and if authors is already added
  # TODO: add feature to allow removal of authors if there are ones that
  # are repeated from the previous skeleton and those named (not just
  # additions of new names)
  if (rerender_skeleton) {
    if (is.null(prev_skeleton)) {
      # attempt to find the skeleton file
      if (file.exists(file.path(getwd(), list.files(file_dir, pattern = "skeleton.qmd")))) {
        prev_skeleton <- readLines(file.path(getwd(), list.files(file_dir, pattern = "skeleton.qmd")))
      } else {
        cli::cli_abort("No skeleton quarto file found in the working directory.")
      }
    }

    # Pull top-level author names (2-space indent) rather than nested affiliation names
    author_prev <- grep(
      "^\\s{2}- name:\\s*'",
      prev_skeleton,
      value = TRUE
    )
    if (length(author_prev) == 0) {
      author_prev <- grep(
        "\\- name:\\s*'",
        prev_skeleton,
        value = TRUE
      )
      if (length(author_prev) <= 2) {
        author_prev <- author_prev[1]
      } else {
        author_prev <- author_prev[seq(1, length(author_prev), 2)]
      }
    }

    # Remove everything but the name
    author_prev <- sub(
      ".*\\- name:\\s*'([^']+)'.*",
      "\\1",
      author_prev
    )

    author2 <- setdiff(author_names, author_prev)

    # return if null
    if (is.null(author2)) {
      return(NULL) # this line should stop the function here
    } else {
      # Continue if there are authors
      # subset authors with only ones new ones
      authors <- dplyr::filter(authors, name %in% author2)
    }
  }

  # Load in affiliation
  affil <- asar::affiliation_info

  author_list <- list()
  if (any(authors$name != "1")) { # nrow(authors) > 0 |
    # print("inside author==1")
    if (rerender_skeleton) {
      author_lines <- grep(
        "^\\s{2}- name:\\s*'",
        prev_skeleton,
        value = TRUE
      )
      if (length(author_lines) == 0) {
        author_lines <- grep(
          "\\- name:\\s*'",
          prev_skeleton,
          value = TRUE
        )
      }
      authors_prev <- sub(
        ".*\\- name:\\s*'([^']+)'.*",
        "\\1",
        author_lines
      )
      # remove authors previously in skeleton and keep new additions either from author
      author_to_add <- setdiff(authors$name, authors_prev)
      authors <- authors |>
        dplyr::filter(name %in% author_to_add)
    }
    for (i in seq_along(authors$name)) {
      auth <- authors[i, ]
      aff <- affil |>
        dplyr::filter(affiliation == auth$office)
      if (is.na(auth$office) | auth$office == "") {
        if (tolower(type) == "isc") {
          author_list[[i]] <- paste0(
            "  - name: '", auth$name, "'\n"
          )
        } else {
          author_list[[i]] <- paste(
            "  ", "- name: ", "'", auth$name, "'", "\n",
            "  ", "  ", "affiliations:", "\n",
            "  ", "  ", "  ", "- name: '[organization]'", "\n", # "NOAA Fisheries ",
            "  ", "  ", "  ", "  ", "address: '[address]'", "\n",
            "  ", "  ", "  ", "  ", "city: '[city]'", "\n",
            "  ", "  ", "  ", "  ", "state: '[state]'", "\n",
            "  ", "  ", "  ", "  ", "postal-code: '[postal code]'", "\n",
            sep = ""
          )
        }
      } else if (nrow(aff) == 0) {
        # Custom international or external organization string not in asar::affiliation_info
        author_list[[i]] <- paste0(
          "  - name: '", auth$name, "'\n",
          "    affiliations:\n",
          "      - name: '", auth$office, "'\n"
        )
      } else {
        author_list[[i]] <- paste(
          "  ", "- name: ", "'", auth$name, "'", "\n",
          "  ", "  ", "affiliations:", "\n",
          "  ", "  ", "  ", "- name: ", "'", aff$name, "'", "\n", # "NOAA Fisheries ",
          "  ", "  ", "  ", "  ", "address: ", "'", aff$address, "'", "\n",
          # TODO: remove state in the following line when notation is changed in _titlepage.tex
          "  ", "  ", "  ", "  ", "city: ", "'", aff$city, ", ", aff$state, "'", "\n",
          "  ", "  ", "  ", "  ", "state: ", "'", aff$state, "'", "\n",
          "  ", "  ", "  ", "  ", "postal-code: ", "'", aff$postal.code, "'", "\n",
          sep = ""
        )
      }
    }
  } else {
    if (rerender_skeleton) {
      author_list <- NULL
    } else {
      author_list[[1]] <- paste0(
        "  ", "- name: ", "'FIRST LAST'", "\n",
        "  ", "  ", "affiliations: \n",
        "  ", "  ", "  ", "- name: 'NOAA Fisheries' \n",
        "  ", "  ", "  ", "  ", "address: 'ADDRESS' \n",
        "  ", "  ", "  ", "  ", "city: 'CITY' \n",
        "  ", "  ", "  ", "  ", "state: 'STATE' \n",
        "  ", "  ", "  ", "  ", "postal-code: 'POSTAL CODE' \n"
        # sep = " "
      )
    } # close rerender if else statement
  } # close if else statement

  author_list
} # close function
