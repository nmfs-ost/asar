#' Generate a citation for a stock assessment report
#'
#' @inheritParams create_template
#'
#' @returns A character string containing a citation for the report.
#'
#' @details If `authors` is `NULL` or contains an empty value, the returned
#'   citation contains placeholders for the author and publication year. When
#'   `type = "isc"`, generates an International Scientific Committee (ISC)
#'   Plenary Annex citation supporting corporate working-group authorship.
#'
#' @seealso [create_template()], [create_title()]
#' @export
#'
#' @examples
#' \dontrun{
#' create_citation(
#'   title = "SA Report for Jellyfish",
#'   authors = c("Danny Phantom" = "SWFSC-LJCA", "John Snow" = "AFSC-ABL", "Jane Doe" = "NWFSC-SWA"),
#'   year = 2024
#' )
#' }
#'
create_citation <- function(
    authors = NULL,
    title = "[TITLE]",
    year = format(as.POSIXct(Sys.Date(), format = "%YYYY-%mm-%dd"), "%Y"),
    type = "sar") {
  if (!is.null(type) && tolower(type) == "isc") {
    isc_author <- if (!is.null(authors) && length(authors) > 0) {
      if (!is.null(names(authors)) && all(nzchar(names(authors)))) {
        paste(names(authors), collapse = ", ")
      } else {
        paste(authors, collapse = ", ")
      }
    } else {
      "International Scientific Committee for Tuna and Tuna-Like Species in the North Pacific Ocean [ISC]"
    }

    citation <- paste0(
      "\n# Citation {#sec-citation .unnumbered}\n\n",
      "Please cite this document as:\n\n",
      isc_author, ". (", year, "). ", title, ". ",
      "Report of the Plenary Session of the International Scientific Committee for Tuna and Tuna-Like Species in the North Pacific Ocean, [ANNEX XX].\n"
    )
    return(citation)
  }
  # Based on the following bib entry
  # @techreport{bredeck_2026,
  #   type           = {stockassessment}, % CSL maps 'type' in bibtex to 'genre'
  #   title            = {Status of Petrale Sole off the U.S. West Coast},
  #   author       = {Bredeck, Samantha},
  #   institution = {NOAA Fisheries OST},
  #   address     = {Silver Spring, MD},
  #   DOI           = {DOI-123-456}, % or URL
  #   URL           = {https://github.com/nmfs-ost/asar},
  #   year           = {2025},
  #   month       = {Sep}
  # }
  # Authors. Year. Title. Publishing office. # p. Accessible at [URL/DOI].

  # Check if authors is input - improved from previous fxn so did not fail
  if (is.null(authors) | any(authors == "")) {
    cli::cli_alert_warning("Authorship not defined.")
    cli::cli_alert_info("Did you forget to specify `authors`?")
    # Define default citation - needs authors editing
    citation <- paste0(
      "{{< pagebreak >}} \n",
      "\n",
      "Please cite this publication as: \n",
      "\n",
      "[AUTHOR NAME]. [YEAR]. ",
      title, ". National Marine Fisheries Service, ",
      "[CITY], [STATE]. \\pageref*{LastPage}{} pp. Accessible at [URL/DOI]."
    )
  } else {
    author_data_frame <- data.frame(office = authors)

    # Extract location of primary author
    primary_author_office <- asar::affiliation_info |>
      dplyr::filter(affiliation == author_data_frame$office[1])

    # Check
    if (nrow(primary_author_office) < 1) {
      cli::cli_alert_warning("No location found for primary author.")
      cli::cli_alert("Please edit the citation in the 'skeleton.qmd'.")
      cit <- paste0(
        "{{< pagebreak >}} \n",
        "\n",
        "Please cite this publication as: \n",
        "\n",
        "[AUTHOR NAME]. [YEAR]. ",
        title, ". National Marine Fisheries Service, ",
        "[CITY], [STATE]. \\pageref*{LastPage}{} pp."
      )
    } else {
      author_list <- format_citation_authors(names(authors))
    }

    # Authored by Sam Schiano with contributions from Kelli Johnson

    region_specific_part <- switch(primary_author_office[["office"]],
      "AFSC" = "North Pacific Fishery Management Council, Anchorage, AK. \\pageref*{LastPage}{} pp. Available from https://www.npfmc.org/library/safe-reports/",
      "NWFSC" = "Pacific Fishery Management Council, Portland, OR. \\pageref*{LastPage}{} pp. Available from https://www.pcouncil.org/stock-assessments-and-fishery-evaluation-safe-documents/",
      "SEFSC" = "SEDAR, North Charleston SC. \\pageref*{LastPage}{} pp. available online at: http://sedarweb.org/",
      "SWFSC" = "Pacific Fishery Management Council, Portland, OR. \\pageref*{LastPage}{} pp. Available from https://www.pcouncil.org/stock-assessments-and-fishery-evaluation-safe-documents/",
      "PIFSC" = "Pacific Islands Fisheries Science Center. [CITY] [STATE]. \\pageref*{LastPage}{} pp. Available at [URL/DOI]",
      "NEFSC" = {
        paste0(
          primary_author_office[["name"]], ", ",
          primary_author_office[["city"]], ", ",
          primary_author_office[["state"]], ". \\pageref*{LastPage}{} pp. Available at https://apps-nefsc.fisheries.noaa.gov/saw/sasi.php"
        )
      },
      {
        # Default
        paste0(
          "National Marine Fisheries Service, ",
          "[CITY], [STATE]. \\pageref*{LastPage}{} pp. Available at [URL/DOI]"
        )
      }
    )
    # Pull together parts of citation
    citation <- paste0(
      "{{< pagebreak >}} \n",
      "\n",
      "Please cite this publication as: \n",
      "\n",
      author_list,
      " ", year, ". ",
      glue::glue("{title}"), ". ",
      region_specific_part
    )
  }

  # Add citation as .qmd to add into template
  citation
}

#' Insert or refresh the ISC citation section in the acknowledgments document
#'
#' @param subdir Path to the report directory containing `06_acknowledgments.qmd`.
#' @param citation_text Formatted ISC citation string from [create_citation()].
#' @returns Invisibly returns the path to the updated acknowledgments file, or `NULL`.
#' @keywords internal
#' @noRd
update_isc_citation_doc <- function(subdir, citation_text) {
  ack_files <- list.files(subdir, pattern = "acknowledgments\\.qmd$", full.names = TRUE)
  if (length(ack_files) == 0) {
    return(invisible(NULL))
  }
  ack_path <- ack_files[1]
  ack_lines <- readLines(ack_path, warn = FALSE)
  cit_idx <- grep("^#\\s+Citation\\s+\\{#sec-citation", ack_lines)
  cit_lines <- unlist(stringr::str_split(sub("\\n$", "", citation_text), "\n"))

  if (length(cit_idx) > 0) {
    cit_start <- cit_idx[1]
    keep_before_end <- cit_start - 1
    while (keep_before_end > 0 && !nzchar(trimws(ack_lines[keep_before_end]))) {
      keep_before_end <- keep_before_end - 1
    }
    before_lines <- if (keep_before_end > 0) ack_lines[seq_len(keep_before_end)] else character(0)

    next_heading_idx <- which(seq_along(ack_lines) > cit_start & grepl("^#+\\s+", ack_lines))
    if (length(next_heading_idx) > 0) {
      after_start <- next_heading_idx[1]
      after_lines <- c("", ack_lines[after_start:length(ack_lines)])
    } else {
      after_lines <- character(0)
    }
    writeLines(c(before_lines, cit_lines, after_lines), ack_path)
  } else {
    writeLines(c(ack_lines, cit_lines), ack_path)
  }
  invisible(ack_path)
}
