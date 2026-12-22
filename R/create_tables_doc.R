#' Create a Quarto document of tables
#'
#' Only tables in an rda format (e.g., my_table.rda) will be imported. Tables in
#' other formats (e.g., .jpg, .png) are not supported; they lack text recognition.
#' See [the `asar` custom figures and tables vignette](https://nmfs-ost.github.io/asar/articles/custom-figs-tabs.html#make-rdas)
#' for more information about making .rda files with custom tables.
#'
#' If your table is too wide to print on a portrait-oriented page,
#' the page will be rotated to landscape view. If if is too wide to print in
#' landscape view, it will be split into multiple tables. In this case, a new rda
#' will be created and is identifiable by the phrase "split" in the filename (e.g.,
#' indices.abundance_table.rda will generate a new indices.abundance_table_split.rda
#' file), and column 1 will be repeated across split tables. These tables will
#' share the same caption. To specify a different repeated column(s), use
#' asar::export_split_tbls with your preferred essential_columns value.
#'
#' @inheritParams create_figures_doc
#' @param tables_dir Path. Directory containing the `tables` folder.
#'
#' Default: `r paste(deparse(formals(create_tables_doc)[["tables_dir"]]), collapse = " ")`
#'
#' @param essential_columns Numeric or character vector or `NULL`. Columns to
#'   repeat across each split sub-table when an extra-wide table is split. If
#'   `NULL`, defaults to column `1` (or columns `1:2` automatically when the
#'   first two columns represent `Year` and `Quarter`/`Season`).
#'
#' Default: `r paste(deparse(formals(create_tables_doc)[["essential_columns"]]), collapse = " ")`
#'
#' @param type String or `NULL`. Report template type; when `NULL`, detected
#'   automatically from `subdir`.
#'
#' Default: `r paste(deparse(formals(create_tables_doc)[["type"]]), collapse = " ")`
#'
#' @details
#' In the case that the tables document has already been created, a set of tables
#' has already been added, and then more tables were added to the tables folder:
#' rerunning `create_tables_doc()` will append the new tables to the tables
#' document (and will not overwrite it). If a table already exists in the tables
#' document, it will be skipped and a message will be printed to the console.
#'
#' @returns `NULL`. Writes or updates the Tables Quarto document in `subdir` with chunks that load and display tables created with `stockplotr`.
#'
#' @seealso [create_template()], [create_figures_doc()], [export_split_tbls()]
#' @export
#'
#' @examples
#' \dontrun{
#' create_tables_doc(
#'   subdir = getwd(),
#'   tables_dir = here::here()
#' )
#' }
create_tables_doc <- function(subdir = getwd(),
                              tables_dir = getwd(),
                              essential_columns = NULL,
                              type = NULL) {
  is_isc <- is_isc_report(subdir = subdir, type = type)
  # NOTE: essential_columns = 1 for all tables split using export_split_tbls() in
  # the code below.
  # To customize essential_columns, the user must run export_split_tbls() manually
  # and specify essential_columns. Then, the split table will be imported into
  # the tables doc as is.
  # Upon adding more tables to stockplotr, the code may need to be altered to
  # specify essential_columns for stockplotr-created tables.

  # set portrait page width (in)
  portrait_pg_width <- 5

  # set landscape page width (in)
  landscape_pg_width <- 8

  empty_doc_text <- "Please refer to the `stockplotr` package downloaded from remotes::install_github('nmfs-ost/stockplotr') to add premade tables."

  tab_header <- "# Tables {#sec-tables}\n \n"

  # list all files in tables
  file_list <- list.files(file.path(tables_dir, "tables"))

  # create sublist of only rda table files
  rda_tab_list <- file_list[grepl(".rda", file_list)]

  if (length(rda_tab_list) == 0) {
    cli::cli_alert_warning("Found zero tables in an rda format (i.e., .rda) in {fs::path(tables_dir, 'tables')}.",
      wrap = TRUE
    )
    cli::cli_alert_info("For `create_tables_doc` to incorporate tables, there must be:",
      wrap = TRUE
    )
    cli::cli_ol(c(
      "a 'tables' folder in {fs::path(tables_dir)}",
      ".rda files in the 'tables' folder"
    ))
  }
  # create list of executive summary tables (including ISC `es_*_table.rda` and split companions)
  exec_sum_tab_list <- unique(c(
    "projections_table.rda",
    "projections_table_split.rda",
    "total_catch_table.rda",
    "total_catch_table_split.rda",
    rda_tab_list[grepl("^es_.*_table(_split)?\\.rda$", rda_tab_list)]
  ))
  # create list of executive summary tables in the rda table list
  selected_exec_sum_tab_list <- exec_sum_tab_list[exec_sum_tab_list %in% rda_tab_list]

  # remove exec_sum_tab_list from rda_tab_list
  if (length(selected_exec_sum_tab_list) > 0) {
    rda_tab_list <- rda_tab_list[!rda_tab_list %in% selected_exec_sum_tab_list]
    if (length(rda_tab_list) == 0) {
      rda_tab_list <- NULL
    }
    es_remove_split <- gsub("_split", "", selected_exec_sum_tab_list)
    es_dup_tab <- es_remove_split[duplicated(es_remove_split) | duplicated(es_remove_split, fromLast = TRUE)]
    selected_exec_sum_tab_list <- selected_exec_sum_tab_list[
      !(es_remove_split %in% es_dup_tab & !grepl("_split", selected_exec_sum_tab_list))
    ]
    cli::cli_alert_success("Found {length(selected_exec_sum_tab_list)} Executive Summary table{?s} in {fs::path(tables_dir, 'tables')}: {paste(selected_exec_sum_tab_list, collapse = ', ')}")
  } else {
    selected_exec_sum_tab_list <- NULL
  }

  # append table-producing code to non-empty tables doc, if it exists, vs. overwriting it
  append <- FALSE
  if (length(file.path(subdir, list.files(subdir, pattern = "tables.qmd"))) == 1) {
    existing_tables_doc <- file.path(subdir, list.files(subdir, pattern = "tables.qmd"))
    table_content <- readLines(existing_tables_doc) |>
      suppressWarnings()

    if ("# Tables {#sec-tables}" %in% table_content & !is.null(rda_tab_list)) {
      append <- TRUE
      cli::cli_alert_info("Tables doc will be appended to include tables in `tables_dir`.")

      # remove empty_doc_text
      updated_content <- gsub(empty_doc_text, "", table_content, fixed = TRUE)
      if (length(updated_content) >= 3 && updated_content[3] == "") {
        updated_content <- updated_content[-3]
      }
      writeLines(updated_content, existing_tables_doc)
    }
  } else {
    table_content <- ""
  }

  # add header
  tables_doc_header <- ifelse(append,
    "",
    tab_header
  )

  # add chunk that creates object as the directory of all rdas
  if (length(rda_tab_list) > 0 && !(any(grepl(
    "#| label: 'set-rda-dir-tbls'",
    table_content,
    fixed = TRUE
  )))) {
    tables_dir_tidy <- fs::path_tidy(tables_dir)
    tables_doc_setup <- paste0(
      add_chunk(
        glue::glue(
          "library(gt)
          tables_dir <- fs::path('{tables_dir_tidy}', 'tables')"
        ),
        label = "set-rda-dir-tbls",
        chunk_option = c(
          "echo: false",
          "warning: false",
          "include: false"
        )
      ),
      "\n"
    )
  } else {
    tables_doc_setup <- ""
  }

  tables_doc <- ""

  # Check if rda already exists and remove from list
  # Check if rda or non-rda already exists and remove from list
  new_rda <- FALSE
  if (length(file.path(subdir, list.files(subdir, pattern = "tables.qmd"))) == 1) {
    existing_tbls_doc <- file.path(subdir, list.files(subdir, pattern = "tables.qmd"))
    table_content <- readLines(existing_tbls_doc) |>
      suppressWarnings()
    # find all instances of figures
    existing_rda_tabs <- vapply(rda_tab_list, function(x) {
      any(grepl(x, table_content, fixed = TRUE))
    }, FUN.VALUE = logical(1))
    rda_tab_list <- rda_tab_list[!existing_rda_tabs]
    # add condition for message to add "new" into message
    new_rda <- ifelse(
      length(existing_rda_tabs) > 0,
      TRUE,
      FALSE
    )
  }

  # remove rda table files that have an associated "split" version
  # remove "_split" from filenames

  remove_split_names <- gsub("_split", "", rda_tab_list)
  # identify duplicates in remove_split_names
  dup_tab <- remove_split_names[duplicated(remove_split_names) | duplicated(remove_split_names, fromLast = TRUE)]
  # remove duplicates in remove_split_names to create final list
  final_rda_tab_list <- rda_tab_list[!(remove_split_names %in% dup_tab & !grepl("_split", rda_tab_list))]

  # create sublist of only non-rda table files
  # non.rda_tab_list <- file_list[!grepl(".rda", file_list)]

  # create two-chunk system to plot each rda table
  create_tab_chunks <- function(tab = NA,
                                tables_dir = getwd(),
                                is_exec_summary = FALSE) {
    # test whether table has been split
    split <- grepl("split", tab)

    tab_shortname <- ifelse(split,
      stringr::str_remove(tab, "_table_split.rda"),
      stringr::str_remove(tab, "_table.rda")
    )
    use_supptbl <- isTRUE(is_isc) && isTRUE(is_exec_summary)

    format_supptbl_div <- function(code_str, tbl_suffix, cap_expr, landscape = FALSE) {
      inner_chunk <- add_chunk(
        code_str,
        label = paste0("render-supptbl-", tbl_suffix),
        add_option = TRUE,
        chunk_option = c(
          "echo: false",
          "warning: false"
        )
      )
      float_div <- paste0(
        ":::: {#supptbl-", tbl_suffix, "}\n\n",
        inner_chunk,
        "\n`r ", cap_expr, "`\n\n",
        "::::\n"
      )
      if (landscape) {
        paste0("::: {.landscape}\n\n", float_div, "\n:::\n")
      } else {
        paste0(float_div, "\n")
      }
    }

    resolve_essential_cols <- function(tbl_path, default_cols = essential_columns) {
      if (!is.null(default_cols)) {
        return(default_cols)
      }
      env <- new.env(parent = emptyenv())
      load(tbl_path, envir = env)
      if (!is.null(env$rda$table[["_data"]])) {
        cnames <- tolower(colnames(env$rda$table[["_data"]]))
        if (length(cnames) >= 2 && cnames[1] %in% c("year", "yr") && cnames[2] %in% c("quarter", "season", "seas")) {
          return(c(1, 2))
        }
      }
      1
    }

    # identify table orientation
    # split tables will always be extra-wide
    tbl_orient <- ifelse(split,
      "extra-wide",
      ID_tbl_width_class(
        plot_name = tab_shortname,
        tables_dir = tables_dir,
        portrait_pg_width = portrait_pg_width
      )
    )

    # identify table length: regular (1 landscape page) or long (>1 landscape page)
    tbl_length <- ID_tbl_length_class(
      plot_name = tab_shortname,
      tables_dir = tables_dir
    )

    table_specs <- list(tbl_orient, tbl_length)

    tbl_class <- dplyr::case_when(
      table_specs[[1]] == "regular" & table_specs[[2]] == "regular" ~ "reg_reg", # 38 rows / portrait
      table_specs[[1]] == "regular" & table_specs[[2]] == "long" ~ "reg_long", # 38 rows, split / portrait
      table_specs[[1]] == "wide" & table_specs[[2]] == "regular" ~ "wide_reg", # 28 rows / landscape
      table_specs[[1]] == "wide" & table_specs[[2]] == "long" ~ "wide_long", # 28 rows, split / landscape
      table_specs[[1]] == "extra-wide" & table_specs[[2]] == "regular" ~ "ewide_reg", # 28 rows, split / landscape
      table_specs[[1]] == "extra-wide" & table_specs[[2]] == "long" ~ "ewide_long", # 28 rows, split / landscape
      TRUE ~ "unknown"
    )

    if (tbl_class == "unknown") {
      cli::cli_abort("Unknown table class. Check table is an acceptable `gt` table.")
    }

    # set max number of rows per table based on orientation
    max_rows <- ifelse(tbl_orient == "regular",
      38, # max rows for portrait
      28
    ) # max rows for landscape

    ## import table, caption
    ## do this for all tables
    tables_doc_plot_setup1 <- paste0(
      add_chunk(
        paste0(
          "# load rda
load(file.path(tables_dir, '", stringr::str_remove(tab, "_split"), "'))\n
# save rda with table-specific name\n",
          tab_shortname, "_table_rda <- rda\n
# save table and caption as separate objects\n",
          tab_shortname, "_table <- ", tab_shortname, "_table_rda$table\n",
          tab_shortname, "_cap <- ", tab_shortname, "_table_rda$caption"
        ),
        label = glue::glue("tab-{tab_shortname}-setup")
      ),
      "\n"
    )

    ## add table if it is intact on a portrait page
    if (tbl_class == "reg_reg") {
      tables_doc_plot_setup2 <- if (use_supptbl) {
        format_supptbl_div(
          code_str = glue::glue(
            "{tab_shortname}_table |>\n",
            "    gt::tab_options(\n",
            "      latex.use_longtable = FALSE\n",
            "    ) |>\n",
            "    gt::cols_width(\n",
            "      everything() ~ pct(20)\n",
            "    ) \n"
          ),
          tbl_suffix = tab_shortname,
          cap_expr = paste0(tab_shortname, "_cap"),
          landscape = FALSE
        )
      } else {
        paste0(
          add_chunk(
            glue::glue(
              "{tab_shortname}_table |>\n",
              "    gt::cols_width(\n",
              "      everything() ~ pct(20)\n",
              "    ) \n"
            ),
            label = paste0("tbl-", tab_shortname),
            chunk_option = c(
              "echo: false",
              "warnings: false",
              glue::glue(
                "tbl-cap: !expr {tab_shortname}_cap"
              ),
              "tbl-pos: 't'"
            )
          ),
          "\n"
        )
      }
    }

    ## add table if it is intact, rotated on a landscape page
    if (tbl_class == "wide_reg") {
      tables_doc_plot_setup2 <- if (use_supptbl) {
        format_supptbl_div(
          code_str = glue::glue(
            "{tab_shortname}_table |>\n",
            "  gt::tab_options(\n",
            "    table.width = pct(100),\n",
            "    table.layout = 'auto',\n",
            "    latex.use_longtable = FALSE\n",
            "  ) |>\n",
            "  gt::cols_width(\n",
            "    everything() ~ pct(20)\n",
            "  ) \n"
          ),
          tbl_suffix = tab_shortname,
          cap_expr = paste0(tab_shortname, "_cap"),
          landscape = TRUE
        )
      } else {
        paste0(
          # add landscape braces before R chunk
          "::: {.landscape}\n\n",
          add_chunk(
            glue::glue(
              "{tab_shortname}_table |>\n",
              "  gt::tab_options(\n",
              "    table.width = pct(100),\n",
              "    table.layout = 'auto'\n",
              "  ) |>\n",
              "  gt::cols_width(\n",
              "    everything() ~ pct(20)\n",
              "  ) \n"
            ),
            label = paste0("tbl-", tab_shortname),
            chunk_option = c(
              "echo: false",
              "warnings: false",
              glue::glue(
                "tbl-cap: !expr {tab_shortname}_cap"
              ),
              "tbl-pos: 't'"
            )
          ),
          "\n",
          # add landscape braces after R chunk
          ":::\n"
        )
      }
    }

    ## add table if it is long enough to be shown on >1 portrait ("reg_long") OR landscape ("wide_long") page
    ### only differences: latter has landscape braces and narrower cols
    if (tbl_class == "reg_long" | tbl_class == "wide_long") {
      # identify number of tables in rda
      load(fs::path(tables_dir, "tables", tab))
      # identify number of tables that each split table must be further split
      # into, with different rows per table
      split_table_rows <- nrow(rda$table[["_data"]])
      split_tables_rowwise <- ceiling(split_table_rows / max_rows)

      # prepare text for chunk that will display split tables
      tables_doc_plot_setup2 <- ""
      for (i in 1:as.numeric(split_tables_rowwise)) {
        if (use_supptbl) {
          tables_doc_plot_setup2 <- paste0(
            tables_doc_plot_setup2,
            format_supptbl_div(
              code_str = paste0(
                "# plot table ", i, "\n",
                tab_shortname, "_table |>\n",
                "  gt::tab_options(\n",
                "    table.width = pct(100),\n",
                "    table.layout = 'auto',\n",
                "    latex.use_longtable = FALSE\n",
                "  ) |>\n",
                "  gt::cols_width(\n",
                "    everything() ~ pct(20)\n",
                "  ) |> \n",
                " asar::gt_split(row_every_n = ", max_rows, ") |>\n",
                " gt::grp_pull(", i, ")\n"
              ),
              tbl_suffix = paste0(tab_shortname, i),
              cap_expr = glue::glue("paste0({tab_shortname}_cap, ' ({i} of {split_tables_rowwise})')"),
              landscape = (tbl_class == "wide_long")
            )
          )
        } else {
          # add a chunk for each table
          tables_doc_plot_setup2 <- paste0(
            tables_doc_plot_setup2,
            # add landscape braces before R chunk if tbl_class == "wide_long"
            ifelse(tbl_class == "wide_long",
              "::: {.landscape}\n\n",
              ""
            ),
            add_chunk(
              paste0(
                "# plot table ", i, "\n",
                tab_shortname, "_table |>\n",
                "  gt::tab_options(\n",
                "    table.width = pct(100),\n",
                "    table.layout = 'auto'\n",
                "  ) |>\n",
                "  gt::cols_width(\n",
                "    everything() ~ pct(20)\n",
                "  ) |> \n",
                " asar::gt_split(row_every_n = ", max_rows, ") |>\n",
                " gt::grp_pull(", i, ")\n"
              ),
              label = paste0("tbl-", tab_shortname, i),
              add_option = TRUE,
              chunk_option = c(
                "echo: false",
                glue::glue(
                  "tbl-cap: !expr paste0({tab_shortname}_cap, ' ({i} of {split_tables_rowwise})')"
                ),
                "tbl-pos: 't'"
              )
            ),
            ifelse(tbl_class == "wide_long",
              ":::\n",
              "\n"
            )
          )
        }
      }
    }

    ## add table if it is wide enough to be rotated and shown on >1 landscape
    if (tbl_class == "ewide_reg") {
      if (split) {
        # identify number of split tables
        load(fs::path(tables_dir, "tables", tab))
        split_tables <- length(table_list)
      } else {
        # split extra-wide tables into smaller tables and export AND
        # identify number of split tables IF not already split
        split_tables <- export_split_tbls(
          tables_dir = tables_dir,
          plot_name = tab,
          essential_columns = resolve_essential_cols(fs::path(tables_dir, "tables", tab))
        )

        # identify number of split tables
        tab <- gsub("table", "table_split", tab)
        load(fs::path(tables_dir, "tables", tab))
        split_tables <- length(table_list)
      }

      # add a chunk to import split tables
      tables_doc_plot_setup2_import <- paste0(
        add_chunk(
          paste0(
            "load(file.path(tables_dir, '", tab, "'))\n
# save rda with plot-specific name\n",
            tab_shortname, "_table_split_rda <- table_list\n
# extract table caption specifiers\n",
            tab_shortname, "_cap_split <- names(", tab_shortname, "_table_split_rda)"
          ),
          label = glue::glue("tbl-{tab_shortname}-labels"),
          chunk_option = c(
            "echo: false",
            "warnings: false",
            glue::glue("include: false")
          )
        ),
        "\n"
      )
      # prepare text for chunk that will display split tables
      tables_doc_plot_setup2_display <- ""
      for (i in 1:as.numeric(split_tables)) {
        if (use_supptbl) {
          tables_doc_plot_setup2_display <- paste0(
            tables_doc_plot_setup2_display,
            format_supptbl_div(
              code_str = paste0(
                "# plot split table ", i, "\n",
                tab_shortname, "_table_split_rda[[", i, "]] |>\n",
                "  gt::tab_options(\n",
                "    table.width = pct(100),\n",
                "    table.layout = 'auto',\n",
                "    latex.use_longtable = FALSE\n",
                "  ) |>\n",
                "  gt::cols_width(\n",
                "    everything() ~ pct(20)\n",
                "  ) \n"
              ),
              tbl_suffix = paste0(tab_shortname, i),
              cap_expr = glue::glue("paste0({tab_shortname}_cap, ' ({i} of {split_tables})')"),
              landscape = TRUE
            )
          )
        } else {
          # add a chunk for each table
          tables_doc_plot_setup2_display <- paste0(
            tables_doc_plot_setup2_display,
            # add landscape braces before R chunk
            "::: {.landscape}\n\n",
            add_chunk(
              paste0(
                "# plot split table ", i, "\n",
                tab_shortname, "_table_split_rda[[", i, "]] |>\n",
                "  gt::tab_options(\n",
                "    table.width = pct(100),\n",
                "    table.layout = 'auto'\n",
                "  ) |>\n",
                "  gt::cols_width(\n",
                "    everything() ~ pct(20)\n",
                "  ) \n"
              ),
              label = paste0("tbl-", tab_shortname, i),
              add_option = TRUE,
              chunk_option = c(
                "echo: false",
                glue::glue(
                  "tbl-cap: !expr paste0({tab_shortname}_cap, ' ({i} of {split_tables})')"
                ),
                "tbl-pos: 't'"
              )
            ),
            "\n",
            # add landscape braces after R chunk
            ":::\n"
          )
        }
      }

      tables_doc_plot_setup2 <- paste0(
        tables_doc_plot_setup2_import,
        tables_doc_plot_setup2_display,
        "{{< pagebreak >}} \n\n"
      )
    }

    ## add table if it is wide and long enough to be rotated and split across >1 landscape pages
    if (tbl_class == "ewide_long") {
      if (split) {
        # identify number of split tables
        load(fs::path(tables_dir, "tables", tab))
        split_tables <- length(table_list)
      } else {
        # split extra-wide tables into smaller tables and export AND
        # identify number of split tables IF not already split
        split_tables <- export_split_tbls(
          tables_dir = tables_dir,
          plot_name = tab,
          essential_columns = resolve_essential_cols(fs::path(tables_dir, "tables", tab))
        )

        # identify number of split tables
        tab <- gsub("table", "table_split", tab)
        load(fs::path(tables_dir, "tables", tab))
        split_tables <- length(table_list)
      }
      # identify number of tables that each split table must be further split
      # into, with different rows per table
      split_table_rows <- nrow(table_list[[1]][["_data"]])
      split_tables_rowwise <- ceiling(split_table_rows / max_rows)

      # add a chunk to import split tables
      tables_doc_plot_setup2_import <- paste0(
        add_chunk(
          paste0(
            "load(file.path(tables_dir, '", tab, "'))\n
# save rda with plot-specific name\n",
            tab_shortname, "_table_split_rda <- table_list\n
# extract table caption specifiers\n",
            tab_shortname, "_cap_split <- names(", tab_shortname, "_table_split_rda)"
          ),
          label = glue::glue("tbl-{tab_shortname}-labels"),
          chunk_option = c(
            "echo: false",
            "warnings: false",
            glue::glue("include: false")
          )
        ),
        "\n"
      )
      # prepare text for chunk that will display split tables
      tables_doc_plot_setup2_display <- ""
      for (i in 1:as.numeric(split_tables)) {
        for (j in 1:as.numeric(split_tables_rowwise)) {
          if (use_supptbl) {
            tables_doc_plot_setup2_display <- paste0(
              tables_doc_plot_setup2_display,
              format_supptbl_div(
                code_str = paste0(
                  "# plot split table ", i, "\n",
                  tab_shortname, "_table_split_rda[[", i, "]] |>\n",
                  "  gt::tab_options(\n",
                  "    table.width = pct(100),\n",
                  "    table.layout = 'auto',\n",
                  "    latex.use_longtable = FALSE\n",
                  "  ) |>\n",
                  "  gt::cols_width(\n",
                  "    everything() ~ pct(20)\n",
                  "  ) |> \n",
                  " asar::gt_split(row_every_n = ", max_rows, ") |>\n",
                  " gt::grp_pull(", j, ")\n"
                ),
                tbl_suffix = paste0(tab_shortname, i, "-", j),
                cap_expr = glue::glue("paste0({tab_shortname}_cap, ' ({i} of {split_tables} tables split by column, {j} of {split_tables_rowwise} tables split by rows)')"),
                landscape = TRUE
              )
            )
          } else {
            # add a chunk for each table
            tables_doc_plot_setup2_display <- paste0(
              tables_doc_plot_setup2_display,
              # add landscape braces before R chunk
              "::: {.landscape}\n\n",
              add_chunk(
                paste0(
                  "# plot split table ", i, "\n",
                  tab_shortname, "_table_split_rda[[", i, "]] |>\n",
                  "  gt::tab_options(\n",
                  "    table.width = pct(100),\n",
                  "    table.layout = 'auto'\n",
                  "  ) |>\n",
                  "  gt::cols_width(\n",
                  "    everything() ~ pct(20)\n",
                  "  ) |> \n",
                  " asar::gt_split(row_every_n = ", max_rows, ") |>\n",
                  " gt::grp_pull(", j, ")\n"
                ),
                label = paste0("tbl-", tab_shortname, i, "-", j),
                add_option = TRUE,
                chunk_option = c(
                  "echo: false",
                  glue::glue(
                    "tbl-cap: !expr paste0({tab_shortname}_cap, ' ({i} of {split_tables} tables split by column, {j} of {split_tables_rowwise} tables split by rows)')"
                  ),
                  "tbl-pos: 't'"
                )
              ),
              "\n",
              # add landscape braces after R chunk
              ":::\n"
            )
          }
        }
      }

      tables_doc_plot_setup2 <- paste0(
        tables_doc_plot_setup2_import,
        tables_doc_plot_setup2_display
      )
    }

    paste0(
      tables_doc_plot_setup1,
      tables_doc_plot_setup2,
      "{{< pagebreak >}} \n\n"
    )
  }

  if (length(rda_tab_list) == 0) {
    if (length(file.path(subdir, list.files(subdir, pattern = "tables.qmd"))) != 1) {
      tables_doc <- paste0(
        tables_doc_header,
        empty_doc_text
      )
    } else {
      cli::cli_alert("No new tables detected.")
    }
  } else {
    cli::cli_alert_success("Found {length(final_rda_tab_list)}{ifelse(new_rda, ' new ', ' ')} Tables section table{?s} in an rda format (i.e., .rda) in {fs::path(tables_dir, 'tables')}.",
      wrap = TRUE
    )
    # paste rda table code chunks into one object
    if (length(final_rda_tab_list) > 0) {
      rda_tables_doc <- ""
      for (i in seq_along(final_rda_tab_list)) {
        tab_chunk <- create_tab_chunks(
          tab = final_rda_tab_list[i],
          tables_dir = tables_dir
        )

        rda_tables_doc <- paste0(rda_tables_doc, tab_chunk)
      }
    }
  }
  es_path <- fs::path(subdir, "01_executive_summary.qmd")
  es_content <- if (file.exists(es_path)) {
    readLines(es_path, warn = FALSE)
  } else {
    character(0)
  }

  if (!is.null(selected_exec_sum_tab_list) && length(es_content) > 0) {
    existing_es_tabs <- vapply(selected_exec_sum_tab_list, function(x) {
      base_x <- gsub("_split", "", x)
      tab_short <- stringr::str_remove(base_x, "_table\\.rda$")
      any(grepl(paste0("'", x, "'"), es_content, fixed = TRUE)) ||
        any(grepl(paste0('"', x, '"'), es_content, fixed = TRUE)) ||
        any(grepl(paste0("'", base_x, "'"), es_content, fixed = TRUE)) ||
        any(grepl(paste0('"', base_x, '"'), es_content, fixed = TRUE)) ||
        any(grepl(paste0("^\\s*#\\|\\s*label:\\s*['\"]?tab-", tab_short, "-setup['\"]?\\s*$"), es_content))
    }, FUN.VALUE = logical(1))
    selected_exec_sum_tab_list <- selected_exec_sum_tab_list[!existing_es_tabs]
    if (length(selected_exec_sum_tab_list) == 0) {
      selected_exec_sum_tab_list <- NULL
    }
  }

  if (!is.null(selected_exec_sum_tab_list)) {
    es_tables_doc <- ""
    for (i in seq_along(selected_exec_sum_tab_list)) {
      tab_chunk <- create_tab_chunks(
        tab = selected_exec_sum_tab_list[i],
        tables_dir = tables_dir,
        is_exec_summary = TRUE
      )

      es_tables_doc <- paste0(
        es_tables_doc, tab_chunk
        # ,"{{< pagebreak >}} \n\n"
      )
    }
    es_setup_chunk <- if (!any(grepl("#| label: 'set-rda-dir-tbls-es'", es_content, fixed = TRUE))) {
      tables_dir_tidy <- fs::path_tidy(tables_dir)
      paste0(
        add_chunk(
          glue::glue(
            "library(gt)
          tables_dir <- fs::path('{tables_dir_tidy}', 'tables')"
          ),
          label = "set-rda-dir-tbls-es",
          chunk_option = c(
            "echo: false",
            "warning: false",
            "include: false"
          )
        ),
        "\n"
      )
    } else {
      ""
    }
    es_tables_doc <- paste0(
      es_setup_chunk,
      es_tables_doc
    )
  }

  # combine tables_doc setup with table chunks (or preserve empty_doc_text)
  if (length(rda_tab_list) == 0 && length(file.path(subdir, list.files(subdir, pattern = "tables.qmd"))) != 1) {
    tables_doc <- paste0(
      tables_doc_header,
      empty_doc_text
    )
  } else {
    tables_doc <- paste0(
      tables_doc_header,
      tables_doc_setup,
      ifelse(exists("rda_tables_doc"),
        rda_tables_doc,
        ""
      )
    )
  }

  # add exec summary tables to ES qmd
  if (file.exists(fs::path(subdir, "01_executive_summary.qmd")) & !is.null(selected_exec_sum_tab_list)) {
    exec_sum <- readLines(fs::path(subdir, "01_executive_summary.qmd"))
    placeholder_idx <- grep("<!-- Multiple figures and tables designed for", exec_sum, fixed = TRUE)
    assmt_idx <- grep("## Assessment Model {#sec-assessment-model}", exec_sum, fixed = TRUE)
    brp_idx <- grep("## Biological Reference Points {#sec-es-brp}", exec_sum, fixed = TRUE)
    if (length(placeholder_idx) > 0) {
      exec_sum[placeholder_idx[1]] <- es_tables_doc
    } else if (length(assmt_idx) > 0) {
      exec_sum[assmt_idx[1]] <- paste0(es_tables_doc, "## Assessment Model {#sec-assessment-model}")
    } else if (length(brp_idx) > 0) {
      exec_sum[brp_idx[1]] <- paste0(es_tables_doc, "\n## Biological Reference Points {#sec-es-brp}")
    } else {
      exec_sum <- c(exec_sum, "", es_tables_doc)
    }
    writeLines(exec_sum, fs::path(subdir, "01_executive_summary.qmd"))
  }

  doc_info <- migrate_legacy_docs(subdir, doc_type = "tables")

  if (doc_info$using_legacy) {
    cli::cli_alert_info("Detected legacy figure/table document order ({.file {doc_info$legacy_name}}). asar now uses {.file {doc_info$current_name}} to maintain an accurate Table of Contents.")
    cli::cli_alert_info("{.file {doc_info$legacy_name}} will be renamed to {.file {doc_info$current_name}}.")
  }

  tables_doc_name <- if (doc_info$using_legacy) {
    doc_info$legacy_name
  } else {
    doc_info$resolved_name
  }
  # Save tables doc to template folder

  utils::capture.output(cat(tables_doc),
    file = fs::path(subdir, tables_doc_name),
    append = append
  )

  if (doc_info$using_legacy) {
    file.rename(
      from = fs::path(subdir, doc_info$legacy_name),
      to   = fs::path(subdir, doc_info$current_name)
    )
  }
  # Read through tables doc and warn about identical labels

  current_tables_doc <- fs::path(subdir, doc_info$resolved_name)

  fix_duplicate_chunks(
    doc_path = current_tables_doc,
    doc_type = "Tables"
  )
}
