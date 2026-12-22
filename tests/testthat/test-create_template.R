test_that("Can trace template files from package", {
  path <- system.file("templates", "skeleton", package = "asar")
  base_temp_files <- c(
    "01_executive_summary.qmd",
    "02_introduction.qmd",
    "03_data.qmd",
    "04a_assessment-configuration.qmd",
    "04b_assessment-results.qmd",
    "04c_assessment-sensitivity.qmd",
    "04d_assessment-benchmarks.qmd",
    "04e_assessment-projections.qmd",
    "05_discussion.qmd",
    "06_acknowledgments.qmd",
    "07_references.qmd",
    # "10_notes.qmd",
    "11_appendix.qmd"
    # "08_figures.qmd",
    # "in-header.tex",
    # "09_tables.qmd",
    # "title.tex"
  )
  expect_equal(list.files(path), base_temp_files)
})

test_that("create_template() uses journals bibliographies by default", {
  on.exit(unlink(fs::path(output_dir, "report"), recursive = TRUE), add = TRUE)
  # Current journals bib files
  # journals_bibs_path <- file.path(getwd(), "journals_bibs")
  # dir.create(journals_bibs_path)
  # journals::download_bibs(journals_bibs_path)
  # journals_bibs <- list.files(journals_bibs_path, full.names = FALSE)
  journals_bibs <- c(
    "aquaculture.bib",
    "asar_citation.bib",
    "canjfishaquatsci.bib",
    "conservation-policy-management.bib",
    "ecology.bib",
    "fish.bib",
    "fishres.bib",
    "icesjmarsci.bib",
    "jfishbiol.bib",
    # "journals-bibnames.sty", # exclude sty
    "oceanography-limnology.bib",
    "transamfishsoc.bib"
  )

  output_dir <- getwd()

  # bib_file = TRUE----
  create_template() |>
    suppressWarnings() |>
    suppressMessages()

  report_dir <- file.path(output_dir, "report")
  bibliography_dir <- file.path(report_dir, "bibliography_files")
  bib_files <- list.files(bibliography_dir, pattern = "\\.bib$")
  skeleton <- readLines(file.path(report_dir, "sar_species_skeleton.qmd"))

  expect_true(dir.exists(bibliography_dir))
  expect_false(file.exists(file.path(report_dir, "asar_references.bib")))

  expected_lines <- paste0("- bibliography_files/", bib_files)
  expect_true(all(expected_lines %in% trimws(skeleton)))

  # don't run on GitHub because files don't reliably download on GitHub Actions, so this test will fail
  skip_on_ci()
  expect_equal(bib_files, journals_bibs)
  expect_true(file.exists(file.path(report_dir, "journals-bibnames.sty")))
})

test_that("create_template() excludes journals bibliographies when false", {
  output_dir <- getwd()
  if (exists(fs::path(output_dir, "report"))) {
    unlink(fs::path(output_dir, "report"), recursive = T)
  }

  create_template(bib_file = FALSE) |>
    suppressWarnings() |>
    suppressMessages()

  report_dir <- file.path(output_dir, "report")
  bib_dir <- file.path(report_dir, "bibliography_files")
  bib_file <- list.files(bib_dir, pattern = "\\.bib$")

  expect_true(dir.exists(bib_dir))
  expect_equal(bib_file, "asar_citation.bib")

  skeleton <- readLines(file.path(report_dir, "sar_species_skeleton.qmd"))
  expected_line <- paste0("- bibliography_files/", bib_file)
  expect_true(expected_line %in% trimws(skeleton))

  unlink(fs::path(output_dir, "report"), recursive = T)
})

test_that("create_template adds asar citation bib only when bib_file = NULL", {
  create_template(bib_file = NULL)
  expect_bib_file <- "@Manual{asar_2026,
  title = {asar: Build NOAA Stock Assessment Report},
  author = {Samantha Schiano and Sophie Breitbart and Steve Saul},
  year = {2026},
  note = {R package version 2.2.0},
  url = {https://github.com/nmfs-ost/asar},
}"
  produced_bib_file <- readLines(file.path(getwd(), "report", "bibliography_files", "asar_citation.bib"))
  expect_equal(expect_bib_file, paste(produced_bib_file, collapse = "\n"))
  unlink(fs::path(getwd(), "report"), recursive = T)
})

test_that("create_template() creates correct files", {
  # Define expected report files
  expect_report_files <- c(
    "01_executive_summary.qmd",
    "02_introduction.qmd",
    "03_data.qmd",
    "04a_assessment-configuration.qmd",
    "04b_assessment-results.qmd",
    "04c_assessment-sensitivity.qmd",
    "04d_assessment-benchmarks.qmd",
    "04e_assessment-projections.qmd",
    "05_discussion.qmd",
    "06_acknowledgments.qmd",
    "07_references.qmd",
    "09_tables.qmd",
    "08_figures.qmd",
    # "10_notes.qmd",
    "11_appendix.qmd",
    "preamble.R",
    "sar_species_skeleton.qmd",
    #   "model_results_metadata.md",
    "report_glossary.tex",
    # "journals-bibnames.sty",
    # "asar_references.bib",
    "bibliography_files",
    "support_files",
    "sis_assmt_template.csv",
    "sis_ts_template.csv"
  )

  # Define expected support files
  expect_support_files <- c(
    "_titlepage.tex",
    "before-body.tex",
    "in-header.tex",
    "us_doc_logo.png",
    "cjfas.csl"
  )

  # Test case 1: Provide no inputs
  path <- getwd()

  create_template(bib_file = FALSE) |> suppressWarnings()

  no_inputs_output_path <- file.path(path, "report")
  object_report_files <- list.files(no_inputs_output_path)
  object_support_files <- list.files(file.path(no_inputs_output_path, "support_files"))

  # Check if all expected report files are created
  expect_true(all(sort(expect_report_files) == sort(object_report_files)))

  # Check if all expected support files are created
  expect_true(all(sort(expect_support_files) == sort(object_support_files)))

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)


  # Test case 2: Provide multiple inputs

  create_template(
    new_template = TRUE,
    format = "pdf",
    office = "NWFSC",
    species = "Dover sole",
    spp_latin = "Pomatomus saltatrix",
    year = 2010,
    authors = c("John Snow" = "AFSC", "Danny Phantom" = "SWFSC", "Patrick Star" = "SEFSC"),
    include_affiliation = TRUE,
    bib_file = FALSE
  ) |>
    suppressWarnings() |>
    suppressMessages()

  long_inputs_output_path <- file.path(path, "report")
  object_report_files <- list.files(long_inputs_output_path)
  object_support_files <- list.files(file.path(long_inputs_output_path, "support_files"))

  # Define expected report files for Dover sole
  expect_report_files <- c(
    "01_executive_summary.qmd",
    "02_introduction.qmd",
    "03_data.qmd",
    "04a_assessment-configuration.qmd",
    "04b_assessment-results.qmd",
    "04c_assessment-sensitivity.qmd",
    "04d_assessment-benchmarks.qmd",
    "04e_assessment-projections.qmd",
    "05_discussion.qmd",
    "06_acknowledgments.qmd",
    "07_references.qmd",
    "09_tables.qmd",
    "08_figures.qmd",
    # "10_notes.qmd",
    "11_appendix.qmd",
    "sar_Dover_sole_skeleton.qmd",
    # "asar_references.bib",
    "preamble.R",
    "report_glossary.tex",
    # "journals-bibnames.sty",
    "bibliography_files",
    "support_files",
    "sis_assmt_template.csv",
    "sis_ts_template.csv"
  )
  # Define expected support files for Dover sole
  expect_dover_sole_support_files <- c(
    "_titlepage.tex",
    "before-body.tex",
    "Dover_sole.png",
    "in-header.tex",
    "us_doc_logo.png",
    "cjfas.csl"
  )

  # Check if all expected report files are created for Dover sole
  expect_true(all(sort(expect_report_files) == sort(object_report_files)))

  # Check if all expected support files are created for Dover sole
  expect_true(all(sort(expect_dover_sole_support_files) == sort(object_support_files)))

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)


  # Test case 3: custom sections
  create_template(
    new_template = TRUE,
    format = "pdf",
    office = "SWFSC",
    species = "Rex sole",
    year = 2010,
    authors = c("John Snow" = "AFSC", "Danny Phantom" = "SWFSC", "Patrick Star" = "SEFSC"),
    include_affiliation = TRUE,
    custom_sections = c("executive_summary", "introduction", "data", "appendix"),
    bib_file = FALSE
  ) |>
    suppressWarnings() |>
    suppressMessages()

  long_inputs_output_path <- file.path(path, "report")
  object_report_files <- list.files(long_inputs_output_path)
  object_support_files <- list.files(file.path(long_inputs_output_path, "support_files"))

  # Define expected report files for Rex sole
  expect_report_files <- c(
    "01_executive_summary.qmd",
    "02_introduction.qmd",
    "03_data.qmd",
    "06_acknowledgments.qmd",
    "07_references.qmd",
    "09_tables.qmd",
    "08_figures.qmd",
    "11_appendix.qmd",
    "sar_Rex_sole_skeleton.qmd",
    # "asar_references.bib",
    "preamble.R",
    "report_glossary.tex",
    # "journals-bibnames.sty",
    "bibliography_files",
    "support_files",
    "sis_assmt_template.csv",
    "sis_ts_template.csv"
  )
  # Define expected support files for Rex sole
  expect_rex_sole_support_files <- c(
    "_titlepage.tex",
    "before-body.tex",
    "Rex_sole.png",
    "in-header.tex",
    "us_doc_logo.png",
    "cjfas.csl"
  )

  # Check if all expected report files are created for Rex sole
  expect_true(all(sort(expect_report_files) == sort(object_report_files)))

  # Check if all expected support files are created for Rex sole
  expect_true(all(sort(expect_rex_sole_support_files) == sort(object_support_files)))

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)
})

test_that("warning is triggered for existing files", {
  create_template(
    new_template = TRUE,
    format = "pdf",
    office = "NWFSC",
    species = "Dover sole",
    spp_latin = "Pomatomus saltatrix",
    year = 2010,
    authors = c("John Snow" = "AFSC", "Danny Phantom" = "SWFSC", "Patrick Star" = "SEFSC"),
    include_affiliation = TRUE,
    parameters = FALSE,
    bib_file = FALSE
  )

  # Test if warning is triggered when there are existing files in the provided location
  # file_path <- tempfile(tmpdir = getwd())
  # on.exit(unlink(file_path), add = TRUE)
  # ifelse(!file.exists(file_path),
  #        file.create(file_path, showWarnings = FALSE),
  #        FALSE
  # )
  expect_message(
    create_template(
      new_template = TRUE,
      format = "pdf",
      office = "NWFSC",
      species = "Dover sole",
      spp_latin = "Pomatomus saltatrix",
      year = 2010,
      authors = c("John Snow" = "AFSC", "Danny Phantom" = "SWFSC", "Patrick Star" = "SEFSC"),
      include_affiliation = TRUE,
      parameters = FALSE,
      bib_file = FALSE
    ),
    regexp = "There are files in this location."
  )

  path <- getwd()

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)
})

test_that("file_dir works", {
  dir <- fs::path(getwd(), "data")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  ifelse(!dir.exists(dir),
    dir.create(dir, showWarnings = FALSE),
    FALSE
  )

  # read in sample dataset
  # dat <- stockplotr::convert_output(
  #   file = fs::path("fixtures", "ss3_models", "models", "Hake_2018", "Report.sso"),
  #   model = "ss3",
  #   save_dir = dir
  # )

  create_template(
    format = "pdf",
    office = "NWFSC",
    species = "Dover sole",
    spp_latin = "Pomatomus saltatrix",
    year = 2010,
    authors = c("John Snow" = "AFSC", "Danny Phantom" = "SWFSC", "Patrick Star" = "SEFSC"),
    include_affiliation = TRUE,
    parameters = FALSE,
    # model_results = file.path(dir, "std_output.rda"),
    file_dir = dir,
    bib_file = FALSE
  )

  file_path <- file.path(dir, "report")
  expect_gt(length(list.files(file_path)), 1)

  expect_gte(length(list.files(dir)), 1)
})

test_that("model_results metadata file created", {
  create_template(
    model_results = "std_output.rda",
    format = "pdf",
    office = "NWFSC",
    species = "Dover sole",
    spp_latin = "Pomatomus saltatrix",
    year = 2010,
    authors = c("John Snow" = "AFSC", "Danny Phantom" = "SWFSC", "Patrick Star" = "SEFSC"),
    bib_file = FALSE
  )

  file_path <- file.path(getwd(), "report")
  expect_true(file.exists(file_path))

  expect_report_files <- c(
    "01_executive_summary.qmd",
    "02_introduction.qmd",
    "03_data.qmd",
    "04a_assessment-configuration.qmd",
    "04b_assessment-results.qmd",
    "04c_assessment-sensitivity.qmd",
    "04d_assessment-benchmarks.qmd",
    "04e_assessment-projections.qmd",
    "05_discussion.qmd",
    "06_acknowledgments.qmd",
    "07_references.qmd",
    "08_figures.qmd",
    "09_tables.qmd",
    # "10_notes.qmd",
    "11_appendix.qmd",
    "sar_Dover_sole_skeleton.qmd",
    "preamble.R",
    "std_output_metadata.md",
    "report_glossary.tex",
    # "asar_references.bib",
    # "journals-bibnames.sty",
    "bibliography_files",
    "support_files",
    "sis_assmt_template.csv",
    "sis_ts_template.csv"
  )

  object_report_files <- list.files(file_path)

  # Check if all expected report files are created
  expect_true(all(sort(expect_report_files) == sort(object_report_files)))

  # erase temporary testing files
  unlink(file_path, recursive = T)
})

test_that("function aborts if `authors` improperly formatted", {
  # multiple authors
  expect_error(
    create_template(
      authors = c("John Snow",
        "Danny Phantom" = "SWFSC",
        "Patrick Star" = "SEFSC"
      ),
      bib_file = FALSE
    ),
    "format is incorrect"
  )

  path <- getwd()

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)


  # one author
  expect_error(
    create_template(
      authors = c("Patrick Star"),
      bib_file = FALSE
    ),
    "format is incorrect"
  )

  path <- getwd()

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)
})

test_that("create_template() supports repeated author names", {
  author_cases <- list(
    c("Jane Doe" = "SWFSC", "Jane Doe" = "SWFSC"),
    c("Jane Doe" = "SWFSC", "Jane Doe" = "AFSC"),
    c("Jane A. Doe" = "SWFSC", "Jane Doe" = "SWFSC")
  )

  for (authors in author_cases) {
    expect_no_error(
      create_template(
        authors = authors,
        bib_file = FALSE
      )
    )

    unlink(fs::path(getwd(), "report"), recursive = TRUE)
  }
})

test_that("Incompatible formats are recognized, produce warnings/errors", {
  path <- getwd()

  expect_message(
    create_template(
      format = "docx",
      bib_file = FALSE
    ),
    "The docx format"
  )

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)


  expect_error(
    create_template(
      format = "other_format",
      bib_file = FALSE
    ),
    "Format not recognized"
  )

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)

  expect_message(
    create_template(
      format = "qpdf",
      bib_file = FALSE
    ),
    "Format not compatible"
  )

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)

  expect_message(
    create_template(
      format = "qhtml",
      bib_file = FALSE
    ),
    "Format not compatible"
  )

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)

  expect_message(
    create_template(
      format = "qdocx",
      bib_file = FALSE
    ),
    "The docx format is not currently"
  )

  # erase temporary testing files
  unlink(fs::path(path, "report"), recursive = T)
})

test_that("Basic report renders", {
  # don't run on GitHub because tinytex isn't installed in the GitHub testing environment, so rendering will fail
  skip_on_ci()

  out_new <- stockplotr::example_data
  save(out_new,
    file = fs::path("out_new.rda")
  )

  create_template(
    office = "NWFSC",
    species = "Dover sole",
    model_results = "out_new.rda",
    year = 2010,
    authors = c("John Snow" = "AFSC", "Danny Phantom" = "SWFSC", "Patrick Star" = "SEFSC"),
    bib_file = FALSE
  )

  # move model results to "report" folder
  file.copy(
    from = "out_new.rda",
    to = fs::path(getwd(), "report", "out_new.rda"),
  )

  file.remove("out_new.rda")

  # add acronym and reference
  exec_sum_path <- fs::path("report", "01_executive_summary.qmd")
  exec_sum <- readLines(exec_sum_path) |>
    suppressWarnings()

  new_text <- append(
    exec_sum,
    paste0(
      "\n",
      "@asar_2026 states that...\n",
      "\\gls{abc} is an acronym for...\n",
      "The end year is `r end_year`.\n",
      "The species is `r params$species`"
    )
  )
  writeLines(new_text, exec_sum_path)

  expect_no_error(
    quarto::quarto_render(
      input = fs::path(getwd(), "report", "sar_Dover_sole_skeleton.qmd")
    )
  )

  # Check report pdf created
  expect_true(file.exists(fs::path(getwd(), "report", "Dover_sole_SAR_2010.pdf")))

  # erase temporary testing files
  unlink(fs::path(getwd(), "report"), recursive = T)
})

test_that("create_template() supports ISC international template (type = 'isc')", {
  path <- getwd()
  on.exit(unlink(fs::path(path, "report"), recursive = TRUE), add = TRUE)

  create_template(
    type = "isc",
    format = "pdf",
    office = "PIFSC",
    region = "Western and Central North Pacific Ocean",
    species = "Striped Marlin",
    spp_latin = "Kajikia audax",
    year = 2023,
    authors = "ISC Billfish Working Group",
    bib_file = FALSE
  ) |>
    suppressWarnings() |>
    suppressMessages()

  report_dir <- fs::path(path, "report")
  report_files <- list.files(report_dir)
  skeleton_path <- fs::path(report_dir, "isc_WACNPO_Striped_Marlin_skeleton.qmd")

  expect_true(file.exists(skeleton_path))
  expect_true("00_abstract.qmd" %in% report_files)
  expect_true("01_executive_summary.qmd" %in% report_files)
  expect_true("09_tables.qmd" %in% report_files)
  expect_true("10_figures.qmd" %in% report_files)
  expect_true("preamble_isc.R" %in% report_files)

  skeleton_lines <- readLines(skeleton_path, warn = FALSE)
  # Disclaimer omitted by default for ISC reports
  expect_false(any(grepl("## Disclaimer", skeleton_lines, fixed = TRUE)))
  # ISC cover page logo and meeting metadata present
  expect_true(any(grepl("cover: support_files/isc_logo.png", skeleton_lines, fixed = TRUE)))
  expect_true(any(grepl("isc-status: 'DRAFT'", skeleton_lines, fixed = TRUE)))
  expect_true(any(grepl("isc-doc-id: 'ISC/23/ANNEX/XX'", skeleton_lines, fixed = TRUE)))
  expect_true(any(grepl("isc-annex: 'ANNEX XX'", skeleton_lines, fixed = TRUE)))
  expect_true(any(grepl("isc-meeting:", skeleton_lines, fixed = TRUE)))
  expect_true(file.exists(fs::path(report_dir, "support_files", "isc_logo.png")))
  # Custom S-table and S-figure cross-references and Lua filter present
  expect_true(any(grepl("reference-prefix: Table S", skeleton_lines, fixed = TRUE)))
  expect_true(any(grepl("reference-prefix: Figure S", skeleton_lines, fixed = TRUE)))
  expect_true(any(grepl("caption-location: top", skeleton_lines, fixed = TRUE)))
  expect_true(any(grepl("support_files/isc_s_floats.lua", skeleton_lines, fixed = TRUE)))
  expect_true(file.exists(fs::path(report_dir, "support_files", "isc_s_floats.lua")))
  # Tables precede Figures in ISC skeleton
  tbl_idx <- grep("09_tables.qmd", skeleton_lines, fixed = TRUE)
  fig_idx <- grep("10_figures.qmd", skeleton_lines, fixed = TRUE)
  expect_lt(tbl_idx, fig_idx)
})

test_that("ISC custom_sections, corporate rerender, update_report, ES reruns, and preamble_isc work cleanly", {
  tmp_root <- withr::local_tempdir()
  dir_custom <- fs::path(tmp_root, "custom_isc")
  dir.create(dir_custom)

  # 1. Mandatory acknowledgments + references selected by filename for custom_sections
  create_template(
    type = "isc",
    file_dir = dir_custom,
    figures_dir = dir_custom,
    tables_dir = dir_custom,
    species = "Striped Marlin",
    year = 2023,
    authors = "ISC Billfish Working Group",
    custom_sections = "introduction",
    bib_file = FALSE
  ) |>
    suppressWarnings() |>
    suppressMessages()

  custom_files <- list.files(fs::path(dir_custom, "report"))
  expect_true("02_introduction.qmd" %in% custom_files)
  expect_true("06_acknowledgments.qmd" %in% custom_files)
  expect_true("07_references.qmd" %in% custom_files)

  # 2. Corporate author rerender without postal-code + citation refresh in 06_acknowledgments.qmd
  rerender_skeleton(
    file_dir = dir_custom,
    year = 2026,
    authors = "ISC Shark Working Group"
  ) |>
    suppressWarnings() |>
    suppressMessages()

  skel_custom <- readLines(fs::path(dir_custom, "report", "isc_Striped_Marlin_skeleton.qmd"), warn = FALSE)
  expect_true(any(grepl("ISC Billfish Working Group", skel_custom, fixed = TRUE)))
  expect_true(any(grepl("ISC Shark Working Group", skel_custom, fixed = TRUE)))

  ack_custom <- readLines(fs::path(dir_custom, "report", "06_acknowledgments.qmd"), warn = FALSE)
  expect_equal(sum(grepl("^# Citation \\{#sec-citation", ack_custom)), 1L)
  expect_true(any(grepl("ISC Billfish Working Group, ISC Shark Working Group. (2026).", ack_custom, fixed = TRUE)))

  # User-written section after # Citation survives subsequent rerender_skeleton() calls
  writeLines(
    c(ack_custom, "", "# Funding {#sec-funding .unnumbered}", "", "Supported by member nations."),
    fs::path(dir_custom, "report", "06_acknowledgments.qmd")
  )
  rerender_skeleton(file_dir = dir_custom, year = 2027) |>
    suppressWarnings() |>
    suppressMessages()
  ack_after_funding <- readLines(fs::path(dir_custom, "report", "06_acknowledgments.qmd"), warn = FALSE)
  expect_true(any(grepl("(2027)", ack_after_funding, fixed = TRUE)))
  expect_true(any(grepl("^# Funding \\{#sec-funding", ack_after_funding)))
  expect_true(any(grepl("Supported by member nations.", ack_after_funding, fixed = TRUE)))

  # 3. update_report() copies preamble_isc.R and refreshes ISC citation
  dir_updated <- fs::path(tmp_root, "updated_isc")
  dir.create(dir_updated)
  update_report(
    file_dir = dir_updated,
    previous_file_dir = fs::path(dir_custom, "report"),
    year = 2028
  ) |>
    suppressWarnings() |>
    suppressMessages()

  expect_true(file.exists(fs::path(dir_updated, "report", "preamble_isc.R")))
  ack_updated <- readLines(fs::path(dir_updated, "report", "06_acknowledgments.qmd"), warn = FALSE)
  expect_true(any(grepl("(2028)", ack_updated, fixed = TRUE)))

  # 4. Executive Summary figures/tables deduplication, split companion routing, and suppfig/supptbl prefixes
  dir_es <- fs::path(tmp_root, "es_isc")
  dir.create(fs::path(dir_es, "figures"), recursive = TRUE)
  dir.create(fs::path(dir_es, "tables"), recursive = TRUE)

  create_template(
    type = "isc",
    file_dir = dir_es,
    figures_dir = dir_es,
    tables_dir = dir_es,
    species = "Striped Marlin",
    year = 2026,
    authors = "ISC Billfish Working Group",
    bib_file = FALSE
  ) |>
    suppressWarnings() |>
    suppressMessages()

  rda <- list(
    figure = ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
      ggplot2::geom_point(),
    caption = "Biomass trajectory.",
    alt_text = "Line plot of biomass."
  )
  # Add es_biomass_figure.rda first to verify it never blocks standard biomass_figure.rda later
  save(rda, file = fs::path(dir_es, "figures", "es_biomass_figure.rda"))
  save(rda, file = fs::path(dir_es, "figures", "es_kobe_figure.rda"))

  wide_df <- as.data.frame(stats::setNames(replicate(14, 1:5, simplify = FALSE), c("Year", "Quarter", paste0("Fleet", 1:12))))
  rda <- list(
    table = gt::gt(wide_df),
    caption = "Wide Executive Summary catch table."
  )
  save(rda, file = fs::path(dir_es, "tables", "es_wide_catch_table.rda"))
  reg_tbl <- list(
    table = gt::gt(data.frame(Year = 2021:2023, Catch = c(100, 110, 120))),
    caption = "Summary total catch."
  )
  rda <- reg_tbl
  save(rda, file = fs::path(dir_es, "tables", "es_total_catch_table.rda"))

  create_figures_doc(subdir = fs::path(dir_es, "report"), figures_dir = dir_es) |>
    suppressWarnings() |>
    suppressMessages()
  rda <- list(
    figure = ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
      ggplot2::geom_point(),
    caption = "Standard biomass.",
    alt_text = "Standard biomass alt."
  )
  save(rda, file = fs::path(dir_es, "figures", "biomass_figure.rda"))
  create_figures_doc(subdir = fs::path(dir_es, "report"), figures_dir = dir_es) |>
    suppressWarnings() |>
    suppressMessages()

  create_tables_doc(subdir = fs::path(dir_es, "report"), tables_dir = dir_es) |>
    suppressWarnings() |>
    suppressMessages()
  rda <- list(
    table = gt::gt(data.frame(Year = 1935:2024, Catch = seq(100, 990, length.out = 90))),
    caption = "Multi-page total catch."
  )
  save(rda, file = fs::path(dir_es, "tables", "total_catch_table.rda"))
  create_tables_doc(subdir = fs::path(dir_es, "report"), tables_dir = dir_es) |>
    suppressWarnings() |>
    suppressMessages()

  es_lines <- readLines(fs::path(dir_es, "report", "01_executive_summary.qmd"), warn = FALSE)
  expect_equal(sum(grepl("label: 'set-rda-dir-figs-es'", es_lines, fixed = TRUE)), 1L)
  expect_equal(sum(grepl("label: 'set-rda-dir-tbls-es'", es_lines, fixed = TRUE)), 1L)
  expect_equal(sum(grepl("^:::: \\{#suppfig-es_biomass\\}$", es_lines)), 1L)
  expect_equal(sum(grepl("^:::: \\{#suppfig-biomass\\}$", es_lines)), 1L)
  expect_equal(sum(grepl("^:::: \\{#suppfig-es_kobe\\}$", es_lines)), 1L)
  expect_equal(sum(grepl("^:::: \\{#supptbl-es_total_catch\\}$", es_lines)), 1L)
  expect_equal(sum(grepl("^:::: \\{#supptbl-total_catch3\\}$", es_lines)), 1L)
  expect_true(any(grepl("^:::: \\{#supptbl-es_wide_catch1\\}$", es_lines)))
  expect_false(any(grepl("label: 'suppfig-", es_lines, fixed = TRUE)))
  expect_false(any(grepl("label: 'supptbl-", es_lines, fixed = TRUE)))

  if (!is.null(quarto::quarto_path()) &&
    any(nzchar(Sys.which(c("pdflatex", "xelatex", "lualatex"))))) {
    writeLines(
      c(
        es_lines,
        "",
        "Refs: @supptbl-es_total_catch, @supptbl-total_catch3, @supptbl-es_wide_catch1, @suppfig-biomass, and @suppfig-es_kobe."
      ),
      fs::path(dir_es, "report", "01_executive_summary.qmd")
    )
    expect_no_error(
      quarto::quarto_render(
        input = fs::path(dir_es, "report", "isc_Striped_Marlin_skeleton.qmd"),
        quiet = TRUE
      )
    )
    expect_true(file.exists(fs::path(dir_es, "report", "Striped_Marlin_SAR_2026.pdf")))
    isc_tex <- readLines(fs::path(dir_es, "report", "isc_Striped_Marlin_skeleton.tex"), warn = FALSE)
    expect_true(any(grepl("isc\\\\?_logo\\.png", isc_tex)))
    expect_true(any(grepl("ISC/26/ANNEX/XX", isc_tex, fixed = TRUE)))
    expect_true(any(grepl("\\\\begin\\{supptbl\\}\\[H\\]", isc_tex)))
    expect_true(any(grepl("\\\\begin\\{suppfig\\}\\[H\\]", isc_tex)))
    expect_true(any(grepl("\\\\quartosupptblref\\{supptbl-total_catch3\\}", isc_tex)))
    expect_true(any(grepl("\\\\quartosupptblref\\{supptbl-es_wide_catch1\\}", isc_tex)))
    expect_true(any(grepl("\\\\quartosuppfigref\\{suppfig-biomass\\}", isc_tex)))
    expect_true(any(grepl("\\\\quartosuppfigref\\{suppfig-es_kobe\\}", isc_tex)))
    expect_false(any(grepl("\\?@supp", isc_tex)))
  }

  main_tbl_lines <- readLines(fs::path(dir_es, "report", "09_tables.qmd"), warn = FALSE)
  expect_false(any(grepl("es_wide_catch", main_tbl_lines, fixed = TRUE)))

  # Domestic reports keep standard fig-/tbl- prefixes even on es_* filenames
  dir_dom <- fs::path(tmp_root, "es_dom")
  dir.create(fs::path(dir_dom, "figures"), recursive = TRUE)
  file.copy(fs::path(dir_es, "figures", "es_kobe_figure.rda"), fs::path(dir_dom, "figures", "es_kobe_figure.rda"))
  create_template(
    file_dir = dir_dom,
    figures_dir = dir_dom,
    tables_dir = dir_dom,
    bib_file = FALSE
  ) |>
    suppressWarnings() |>
    suppressMessages()
  create_figures_doc(subdir = fs::path(dir_dom, "report"), figures_dir = dir_dom) |>
    suppressWarnings() |>
    suppressMessages()
  dom_es_lines <- readLines(fs::path(dir_dom, "report", "01_executive_summary.qmd"), warn = FALSE)
  expect_true(any(grepl("label: 'fig-es_kobe'", dom_es_lines, fixed = TRUE)))
  expect_false(any(grepl("suppfig-", dom_es_lines, fixed = TRUE)))

  # Overwriting an existing SAR directory with ISC copies pfmc.tex, isc_logo.png, isc_s_floats.lua, and shipped ISC glossary entries
  create_template(
    type = "isc",
    file_dir = dir_dom,
    figures_dir = dir_dom,
    tables_dir = dir_dom,
    species = "Opakapaka",
    bib_file = FALSE
  ) |>
    suppressWarnings() |>
    suppressMessages()
  expect_true(file.exists(fs::path(dir_dom, "report", "support_files", "pfmc.tex")))
  expect_true(file.exists(fs::path(dir_dom, "report", "support_files", "isc_logo.png")))
  expect_false(file.exists(fs::path(dir_dom, "report", "support_files", "Opakapaka.png")))
  expect_true(file.exists(fs::path(dir_dom, "report", "support_files", "isc_s_floats.lua")))
  dom_to_isc_skel <- readLines(fs::path(dir_dom, "report", "isc_Opakapaka_skeleton.qmd"), warn = FALSE)
  expect_true(any(grepl("cover: support_files/isc_logo.png", dom_to_isc_skel, fixed = TRUE)))
  glossary_lines <- readLines(fs::path(dir_dom, "report", "report_glossary.tex"), warn = FALSE)
  expect_true(any(grepl("\\\\newacronym\\{billwg\\}", glossary_lines)))
  expect_true(any(grepl("\\\\newacronym\\{albwg\\}", glossary_lines)))

  # 5. preamble_isc.R computes dynamic B0 from configured window/fraction and separates Fmsy from f_target
  isc_env <- new.env(parent = globalenv())
  isc_env$dyn_b0_yrs <- 2
  isc_env$btgt_frac <- 0.20
  isc_env$output <- data.frame(
    label = c(
      "fishing_mortality", "spawning_biomass", "catch",
      "dynamic_biomass_zero", "dynamic_biomass_zero", "dynamic_biomass_zero",
      "fishing_mortality_biomass_target", "fishing_mortality_msy", "spawning_biomass_target"
    ),
    year = c(2023, 2023, 2023, 2021, 2022, 2023, NA, NA, NA),
    era = c("time", "time", "time", "time", "time", "time", NA, NA, NA),
    estimate = c(0.30, 2500, 1800, 5000, 9000, 11000, 0.40, 0.60, 2500),
    uncertainty = NA_real_
  )
  isc_env$output2 <- isc_env$output
  isc_env$SBmsy <- 2000
  isc_env$Ftarg <- c(0.40, 0.60)
  sys.source(system.file("resources", "preamble_isc.R", package = "asar"), envir = isc_env)
  expect_equal(isc_env$SB_dyn_b0, 10000)
  expect_equal(isc_env$SB_dyn_btgt, 2000)
  expect_equal(isc_env$SB_SBdyn_btgt, 1.25)
  expect_equal(isc_env$SB_btgt, 2500)
  expect_equal(isc_env$SB_SBbtgt, 1.0)
  expect_equal(isc_env$F_btgt, 0.40)
  expect_equal(isc_env$F_Fbtgt, 0.75)
  expect_equal(isc_env$Fmsy, 0.60)
  expect_equal(isc_env$F_Fmsy, 0.50)
})
