#' Create a Quarto document of figures
#'
#' @param subdir Path. Directory containing the assessment report template.
#'
#' Default: `r paste(deparse(formals(create_figures_doc)[["subdir"]]), collapse = " ")`
#'
#' @param figures_dir Path. Directory containing the `figures` folder.
#'
#' Default: `r paste(deparse(formals(create_figures_doc)[["figures_dir"]]), collapse = " ")`
#'
#' @param type String or `NULL`. Report template type; when `NULL`, detected
#'   automatically from `subdir`.
#'
#' Default: `r paste(deparse(formals(create_figures_doc)[["type"]]), collapse = " ")`
#'
#' @details
#' In the case that the figures document has already been created, a set of figures
#' has already been added, and then more figures were added to the figures folder:
#' rerunning `create_figures_doc()` will append the new figures to the figures
#' document (and will not overwrite it). If a figure already exists in the figures
#' document, it will be skipped and a message will be printed to the console.
#'
#' @returns `NULL`. Writes or updates the Figures Quarto document in `subdir` with chunks that load and display figures created with `stockplotr`.
#'
#' @seealso [create_template()], [create_tables_doc()]
#' @export
#'
#' @examples
#' \dontrun{
#' create_figures_doc(
#'   subdir = getwd(),
#'   figures_dir = here::here()
#' )
#' }
create_figures_doc <- function(subdir = getwd(),
                               figures_dir = getwd(),
                               type = NULL) {
  is_isc <- is_isc_report(subdir = subdir, type = type)
  empty_doc_text <- "Please refer to the `stockplotr` package downloaded from remotes::install_github('nmfs-ost/stockplotr') to add premade figures."

  fig_header <- "# Figures {#sec-figures}\n \n"

  # list all files in figures
  file_list <- list.files(file.path(figures_dir, "figures"))

  # create sublist of only rda figure files
  rda_fig_list <- file_list[grepl("_figure.rda", file_list)]
  # create list of executive summary figures (including ISC `es_*_figure.rda` files)
  exec_sum_fig_list <- unique(c(
    "biomass_figure.rda",
    "fishing_mortality_figure.rda",
    rda_fig_list[grepl("^es_.*_figure\\.rda$", rda_fig_list)]
  ))
  # create list of executive summary figures in the rda figure list
  selected_exec_sum_fig_list <- exec_sum_fig_list[exec_sum_fig_list %in% rda_fig_list]

  # remove exec_sum_fig_list from rda_fig_list
  if (length(selected_exec_sum_fig_list) > 0) {
    cli::cli_alert_success("Found {length(selected_exec_sum_fig_list)} Executive Summary figure{?s} in {fs::path(figures_dir, 'figures')}: {paste(selected_exec_sum_fig_list, collapse = ', ')}")
    rda_fig_list <- rda_fig_list[!rda_fig_list %in% selected_exec_sum_fig_list]
    if (length(rda_fig_list) == 0) {
      rda_fig_list <- NULL
    }
  } else {
    selected_exec_sum_fig_list <- NULL
  }

  # create sublist of only non-rda figure files
  non.rda_fig_list <- file_list[!grepl(".rda", file_list)]

  # append figure-producing code to non-empty figures doc, if it exists, vs. overwriting it
  append <- FALSE
  if (length(file.path(subdir, list.files(subdir, pattern = "figures.qmd"))) == 1) {
    existing_figs_doc <- file.path(subdir, list.files(subdir, pattern = "figures.qmd"))
    figure_content <- readLines(existing_figs_doc) |>
      suppressWarnings()
    if ("# Figures {#sec-figures}" %in% figure_content & !is.null(rda_fig_list)) {
      append <- TRUE
      cli::cli_alert_info("Figures doc will be appended to include figures in `figures_dir`.")

      # remove empty_doc_text
      updated_content <- gsub(empty_doc_text, "", figure_content, fixed = TRUE)
      writeLines(updated_content, existing_figs_doc)
    } else {
      figure_content <- ""
    }
  } else {
    figure_content <- ""
  }

  figures_doc_header <- ifelse(append,
    "",
    fig_header
  )

  # add chunk that creates object as the directory of all rdas
  # check if the current setup already has the setup chunk
  if (!(any(grepl(
    "#| label: 'set-rda-dir-figs'",
    figure_content,
    fixed = TRUE
  )))) {
    figures_dir_tidy <- fs::path_tidy(figures_dir)
    figures_doc_setup <- paste0(
      add_chunk(
        glue::glue("figures_dir <- fs::path('{figures_dir_tidy}', 'figures')"),
        label = "set-rda-dir-figs"
      ),
      "\n"
    )
  } else {
    figures_doc_setup <- ""
  }

  figures_doc <- ""


  # Check if rda or non-rda already exists and remove from list
  new_rda <- FALSE
  new_non.rda <- FALSE
  if (length(file.path(subdir, list.files(subdir, pattern = "figures.qmd"))) == 1) {
    existing_figs_doc <- file.path(subdir, list.files(subdir, pattern = "figures.qmd"))
    figure_content <- readLines(existing_figs_doc) |>
      suppressWarnings()
    # find all instances of figures
    existing_rda_figs <- vapply(rda_fig_list, function(x) {
      any(grepl(x, figure_content, fixed = TRUE))
    }, FUN.VALUE = logical(1))
    rda_fig_list <- rda_fig_list[!existing_rda_figs]
    # add condition for message to add "new" into message
    new_rda <- ifelse(
      length(existing_rda_figs) > 0,
      TRUE,
      FALSE
    )
    # find instances of non-rda and remove
    existing_non.rda_figs <- vapply(non.rda_fig_list, function(x) {
      any(grepl(x, figure_content, fixed = TRUE))
    }, FUN.VALUE = logical(1))
    non.rda_fig_list <- non.rda_fig_list[!existing_non.rda_figs]
    # add condition for message to add "new" into message
    new_non.rda <- ifelse(
      length(existing_non.rda_figs) > 0,
      TRUE,
      FALSE
    )
  }

  # create two-chunk system to plot each rda figure
  create_fig_chunks <- function(fig = NA,
                                figures_dir = getwd(),
                                is_exec_summary = FALSE) {
    fig_shortname <- stringr::str_remove(fig, "_figure.rda")
    use_suppfig <- isTRUE(is_isc) && isTRUE(is_exec_summary)

    ## import plot, caption, alt text
    figures_doc_plot_setup1 <- paste0(
      add_chunk(
        paste0(
          "# load rda
load(file.path(figures_dir, '", fig, "'))\n
# save rda with plot-specific name
", fig_shortname, "_plot_rda <- rda\n
# remove generic rda object
rm(rda)\n
# save figure, caption, and alt text as separate objects
", fig_shortname, "_plot <- ", fig_shortname, "_plot_rda$figure
", fig_shortname, "_cap <- ", fig_shortname, "_plot_rda$caption
", fig_shortname, "_alt_text <- ", fig_shortname, "_plot_rda$alt_text"
        ),
        label = glue::glue("fig-{fig_shortname}-setup")
      ),
      "\n"
    )

    ## make figure chunk (Quarto custom floats require a fenced div rather than chunk label)
    figures_doc_plot_setup2 <- if (use_suppfig) {
      paste0(
        ":::: {#suppfig-", fig_shortname, "}\n\n",
        add_chunk(
          paste0(fig_shortname, "_plot"),
          label = paste0("plot-suppfig-", fig_shortname),
          chunk_option = c(
            "echo: false",
            "warning: false",
            glue::glue(
              "fig-alt: !expr {fig_shortname}_alt_text"
            )
          )
        ),
        "\n`r ", fig_shortname, "_cap`\n\n",
        "::::\n\n"
      )
    } else {
      paste0(
        add_chunk(
          paste0(fig_shortname, "_plot"),
          label = paste0("fig-", fig_shortname),
          chunk_option = c(
            "echo: false",
            "warning: false",
            glue::glue(
              "fig-cap: !expr {fig_shortname}_cap"
            ),
            glue::glue(
              "fig-alt: !expr {fig_shortname}_alt_text"
            )
          )
        ),
        "\n"
      )
    }

    paste0(
      figures_doc_plot_setup1,
      figures_doc_plot_setup2
    )
  }

  if (length(file_list) == 0) {
    if (length(file.path(subdir, list.files(subdir, pattern = "figures.qmd"))) != 1) {
      cli::cli_alert_warning("Found zero figure files in {fs::path(figures_dir, 'figures')}.",
        wrap = TRUE
      )
      cli::cli_alert_info("For `create_figures_doc` to incorporate figures, there must be:",
        wrap = TRUE
      )
      cli::cli_ol(c(
        "a 'figures' folder in {fs::path(figures_dir)}",
        "files in appropriate formats (e.g., .rda, .png, .jpg) in the 'figures' folder"
      ))
      figures_doc <- paste0(
        figures_doc_header,
        empty_doc_text
      )
    } else {
      cli::cli_alert("No new figures detected.")
    }
  } else {
    # paste rda figure code chunks into one object
    if (length(rda_fig_list) > 0) {
      cli::cli_alert_success("Found {length(rda_fig_list)}{ifelse(new_rda, ' new ', ' ')} Figures section figure{?s} in an rda format (i.e., .rda) in {fs::path(figures_dir, 'figures')}.",
        wrap = TRUE
      )
      rda_figures_doc <- ""
      for (i in seq_along(rda_fig_list)) {
        fig_chunk <- create_fig_chunks(
          fig = rda_fig_list[i],
          figures_dir = figures_dir
        )

        rda_figures_doc <- paste0(
          rda_figures_doc, fig_chunk,
          "{{< pagebreak >}} \n\n"
        )
      }
    } else {
      cli::cli_alert_warning("Found zero Figures section figures in an rda format (i.e., .rda) in {fs::path(figures_dir, 'figures')}.",
        wrap = TRUE
      )
    }
    if (length(non.rda_fig_list) > 0) {
      cli::cli_alert_success("Found {length(non.rda_fig_list)}{ifelse(new_non.rda, ' new ', ' ')} Figures section figure{?s} in a non-rda format (e.g., .jpg, .png) in {fs::path(figures_dir, 'figures')}.",
        wrap = TRUE
      )
      non.rda_figures_doc <- ""
      for (i in seq_along(non.rda_fig_list)) {
        # remove file extension
        fig_name <- stringr::str_extract(
          non.rda_fig_list[i],
          "^[^.]+"
        )
        # remove "_figure", if present
        fig_name <- sub("_figure", "", fig_name)
        fig_chunk <- paste0(
          "![Your caption here](", fs::path(
            "figures",
            non.rda_fig_list[i]
          ),
          "){#fig-",
          fig_name,
          "}\n\n",
          "{{< pagebreak >}} \n\n"
        )

        non.rda_figures_doc <- paste0(non.rda_figures_doc, fig_chunk)
      }
    } else {
      cli::cli_alert_warning("Found zero figures in a non-rda format (e.g., .jpg, .png) in {fs::path(figures_dir, 'figures')}.",
        wrap = TRUE
      )
    }

    es_path <- fs::path(subdir, "01_executive_summary.qmd")
    es_content <- if (file.exists(es_path)) {
      readLines(es_path, warn = FALSE)
    } else {
      character(0)
    }

    if (!is.null(selected_exec_sum_fig_list) && length(es_content) > 0) {
      existing_es_figs <- vapply(selected_exec_sum_fig_list, function(x) {
        fig_short <- stringr::str_remove(x, "_figure\\.rda$")
        any(grepl(paste0("'", x, "'"), es_content, fixed = TRUE)) ||
          any(grepl(paste0('"', x, '"'), es_content, fixed = TRUE)) ||
          any(grepl(paste0("^\\s*#\\|\\s*label:\\s*['\"]?fig-", fig_short, "-setup['\"]?\\s*$"), es_content))
      }, FUN.VALUE = logical(1))
      selected_exec_sum_fig_list <- selected_exec_sum_fig_list[!existing_es_figs]
      if (length(selected_exec_sum_fig_list) == 0) {
        selected_exec_sum_fig_list <- NULL
      }
    }

    if (!is.null(selected_exec_sum_fig_list)) {
      es_figures_doc <- ""
      for (i in seq_along(selected_exec_sum_fig_list)) {
        fig_chunk <- create_fig_chunks(
          fig = selected_exec_sum_fig_list[i],
          figures_dir = figures_dir,
          is_exec_summary = TRUE
        )

        es_figures_doc <- paste0(
          es_figures_doc, fig_chunk
          # ,"{{< pagebreak >}} \n\n"
        )
      }
      es_setup_chunk <- if (!any(grepl("#| label: 'set-rda-dir-figs-es'", es_content, fixed = TRUE))) {
        figures_dir_tidy <- fs::path_tidy(figures_dir)
        paste0(
          add_chunk(
            glue::glue("figures_dir <- fs::path('{figures_dir_tidy}', 'figures')"),
            label = "set-rda-dir-figs-es"
          ),
          "\n"
        )
      } else {
        ""
      }
      es_figures_doc <- paste0(
        es_setup_chunk,
        es_figures_doc
      )
    }

    # combine figures_doc setup with figure chunks
    figures_doc <- paste0(
      figures_doc_header,
      figures_doc_setup,
      ifelse(
        exists("rda_figures_doc"),
        rda_figures_doc,
        ""
      ),
      ifelse(
        exists("non.rda_figures_doc"),
        non.rda_figures_doc,
        ""
      )
    )
  }

  doc_info <- migrate_legacy_docs(subdir, doc_type = "figures")

  if (doc_info$using_legacy) {
    cli::cli_alert_info("Detected legacy figure/table document order ({.file {doc_info$legacy_name}}). asar now uses {.file {doc_info$current_name}} to maintain an accurate Table of Contents.")
    cli::cli_alert_info("{.file {doc_info$legacy_name}} will be renamed to {.file {doc_info$current_name}}.")
  }

  figures_doc_name <- if (doc_info$using_legacy) {
    doc_info$legacy_name
  } else {
    doc_info$resolved_name
  }
  # Save figures doc to template folder

  utils::capture.output(cat(figures_doc),
    file = fs::path(subdir, figures_doc_name),
    append = append
  )

  # add exec summary figures to ES qmd
  if (file.exists(fs::path(subdir, "01_executive_summary.qmd")) & !is.null(selected_exec_sum_fig_list)) {
    exec_sum <- readLines(fs::path(subdir, "01_executive_summary.qmd"))
    placeholder_idx <- grep("<!-- Multiple figures and tables designed for", exec_sum, fixed = TRUE)
    assmt_idx <- grep("## Assessment Model {#sec-assessment-model}", exec_sum, fixed = TRUE)
    brp_idx <- grep("## Biological Reference Points {#sec-es-brp}", exec_sum, fixed = TRUE)
    if (length(placeholder_idx) > 0) {
      exec_sum[placeholder_idx[1]] <- es_figures_doc
    } else if (length(assmt_idx) > 0) {
      exec_sum[assmt_idx[1]] <- paste0(es_figures_doc, "## Assessment Model {#sec-assessment-model}")
    } else if (length(brp_idx) > 0) {
      exec_sum[brp_idx[1]] <- paste0(es_figures_doc, "\n## Biological Reference Points {#sec-es-brp}")
    } else {
      exec_sum <- c(exec_sum, "", es_figures_doc)
    }
    writeLines(exec_sum, fs::path(subdir, "01_executive_summary.qmd"))
  }

  if (doc_info$using_legacy) {
    file.rename(
      from = fs::path(subdir, doc_info$legacy_name),
      to   = fs::path(subdir, doc_info$current_name)
    )
  }
  # Read through figures doc and warn about identical labels

  current_figures_doc <- fs::path(subdir, doc_info$resolved_name)

  fix_duplicate_chunks(
    doc_path = current_figures_doc,
    doc_type = "Figures"
  )
}
