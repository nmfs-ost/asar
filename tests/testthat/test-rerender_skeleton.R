test_that("rerender updates SAR legacy figures/tables order in skeleton", {
  # don't run on GitHub because can't rename files in the GH testing env
  skip_on_ci()
  # SAR
  create_template(bib_file = FALSE) |> suppressWarnings()

  report_dir <- fs::path(getwd(), "report")
  skeleton_path <- fs::path(report_dir, "sar_species_skeleton.qmd")
  skeleton <- readLines(skeleton_path)
  figures_idx <- grep("08_figures.qmd", skeleton, fixed = TRUE)
  tables_idx <- grep("09_tables.qmd", skeleton, fixed = TRUE)

  skeleton[figures_idx] <- stringr::str_replace(skeleton[figures_idx], "08_figures.qmd", "08_tables.qmd")
  skeleton[tables_idx] <- stringr::str_replace(skeleton[tables_idx], "09_tables.qmd", "09_figures.qmd")
  writeLines(skeleton, skeleton_path)

  file.rename(
    from = fs::path(report_dir, "08_figures.qmd"),
    to = fs::path(report_dir, "09_figures.qmd")
  )
  file.rename(
    from = fs::path(report_dir, "09_tables.qmd"),
    to = fs::path(report_dir, "08_tables.qmd")
  )

  rerender_skeleton(
    file_dir = "report"
  ) |> suppressWarnings()

  updated_skeleton <- readLines(skeleton_path)
  updated_figures_idx <- grep("08_figures.qmd", updated_skeleton, fixed = TRUE)
  updated_tables_idx <- grep("09_tables.qmd", updated_skeleton, fixed = TRUE)

  expect_true(file.exists(fs::path(report_dir, "08_figures.qmd")))
  expect_true(file.exists(fs::path(report_dir, "09_tables.qmd")))
  expect_false(file.exists(fs::path(report_dir, "09_figures.qmd")))
  expect_false(file.exists(fs::path(report_dir, "08_tables.qmd")))
  expect_lt(updated_figures_idx, updated_tables_idx)

  unlink(report_dir, recursive = TRUE)
})

test_that("rerender updates SAFE legacy figures/tables order in skeleton", {
  # don't run on GitHub because can't rename files in the GH testing env
  skip_on_ci()
  # SAFE
  create_template(type = "safe", bib_file = FALSE)

  report_dir <- fs::path(getwd(), "report")
  skeleton_path <- fs::path(report_dir, "safe_species_skeleton.qmd")
  skeleton <- readLines(skeleton_path)
  figures_idx <- grep("11_figures.qmd", skeleton, fixed = TRUE)
  tables_idx <- grep("12_tables.qmd", skeleton, fixed = TRUE)

  skeleton[figures_idx] <- stringr::str_replace(skeleton[figures_idx], "11_figures.qmd", "11_tables.qmd")
  skeleton[tables_idx] <- stringr::str_replace(skeleton[tables_idx], "12_tables.qmd", "12_figures.qmd")
  writeLines(skeleton, skeleton_path)

  file.rename(
    from = fs::path(report_dir, "11_figures.qmd"),
    to = fs::path(report_dir, "12_figures.qmd")
  )
  file.rename(
    from = fs::path(report_dir, "12_tables.qmd"),
    to = fs::path(report_dir, "11_tables.qmd")
  )

  rerender_skeleton(
    type = "safe",
    file_dir = "report"
  ) |> suppressWarnings()

  updated_skeleton <- readLines(skeleton_path)
  updated_figures_idx <- grep("11_figures.qmd", updated_skeleton, fixed = TRUE)
  updated_tables_idx <- grep("12_tables.qmd", updated_skeleton, fixed = TRUE)

  expect_true(file.exists(fs::path(report_dir, "11_figures.qmd")))
  expect_true(file.exists(fs::path(report_dir, "12_tables.qmd")))
  expect_false(file.exists(fs::path(report_dir, "12_figures.qmd")))
  expect_false(file.exists(fs::path(report_dir, "11_tables.qmd")))
  expect_lt(updated_figures_idx, updated_tables_idx)

  unlink(report_dir, recursive = TRUE)
})

test_that("rerender updates NEMT legacy figures/tables order in skeleton", {
  # don't run on GitHub because can't rename files in the GH testing env
  skip_on_ci()
  # NEMT
  create_template(type = "nemt", bib_file = FALSE)

  report_dir <- fs::path(getwd(), "report")
  skeleton_path <- fs::path(report_dir, "nemt_species_skeleton.qmd")
  skeleton <- readLines(skeleton_path)
  figures_idx <- grep("05_figures.qmd", skeleton, fixed = TRUE)
  tables_idx <- grep("06_tables.qmd", skeleton, fixed = TRUE)

  skeleton[figures_idx] <- stringr::str_replace(skeleton[figures_idx], "05_figures.qmd", "05_tables.qmd")
  skeleton[tables_idx] <- stringr::str_replace(skeleton[tables_idx], "06_tables.qmd", "06_figures.qmd")
  writeLines(skeleton, skeleton_path)

  file.rename(
    from = fs::path(report_dir, "05_figures.qmd"),
    to = fs::path(report_dir, "06_figures.qmd")
  )
  file.rename(
    from = fs::path(report_dir, "06_tables.qmd"),
    to = fs::path(report_dir, "05_tables.qmd")
  )

  rerender_skeleton(
    type = "nemt",
    file_dir = "report"
  ) |> suppressWarnings()

  updated_skeleton <- readLines(skeleton_path)
  updated_figures_idx <- grep("05_figures.qmd", updated_skeleton, fixed = TRUE)
  updated_tables_idx <- grep("06_tables.qmd", updated_skeleton, fixed = TRUE)

  expect_true(file.exists(fs::path(report_dir, "05_figures.qmd")))
  expect_true(file.exists(fs::path(report_dir, "06_tables.qmd")))
  expect_false(file.exists(fs::path(report_dir, "06_figures.qmd")))
  expect_false(file.exists(fs::path(report_dir, "05_tables.qmd")))
  expect_lt(updated_figures_idx, updated_tables_idx)

  unlink(report_dir, recursive = TRUE)
})

test_that("species is updated in skeleton.", {
  create_template(bib_file = FALSE)

  report_dir <- fs::path(getwd(), "report")
  file_names <- list.files(report_dir, full.names = FALSE)
  skeleton_name <- file_names[grepl("species_skeleton.qmd", file_names)]
  skeleton <- readLines(fs::path(report_dir, skeleton_name))
  init_species_params <- skeleton[grep("species:", skeleton, fixed = TRUE)]

  # rerender for species
  rerender_skeleton(file_dir = report_dir, species = "Red snapper")

  re_file_names <- list.files(report_dir, full.names = FALSE)
  rerender_skeleton_name <- re_file_names[grepl("_skeleton.qmd", re_file_names)]
  rerender_skeleton <- readLines(fs::path(report_dir, rerender_skeleton_name))
  rerender_species_params <- rerender_skeleton[grep("species:", rerender_skeleton, fixed = TRUE)]

  # species is updated in params
  expect_equal("   species: 'Red snapper' ", rerender_species_params)
  # species is updated in skeleton
  expect_no_match(skeleton_name, rerender_skeleton_name)
  # species changed in params
  expect_no_match(init_species_params, rerender_species_params)

  unlink(report_dir, recursive = TRUE)
})

test_that("office is updated in skeleton", {
  create_template(bib_file = FALSE)

  report_dir <- fs::path(getwd(), "report")
  file_names <- list.files(report_dir, full.names = FALSE)
  skeleton_name <- file_names[grepl("_skeleton.qmd", file_names)]
  skeleton <- readLines(fs::path(report_dir, skeleton_name))
  init_office_params <- skeleton[grep("office:", skeleton, fixed = TRUE)]

  # rerender for office
  rerender_skeleton(file_dir = report_dir, office = "NEFSC")

  re_file_names <- list.files(report_dir, full.names = FALSE)
  rerender_skeleton_name <- re_file_names[grepl("_skeleton.qmd", re_file_names)]
  rerender_skeleton <- readLines(fs::path(report_dir, rerender_skeleton_name))
  rerender_office_params <- rerender_skeleton[grep("office:", rerender_skeleton, fixed = TRUE)]

  # office is updated in params
  expect_equal("   office: 'gls{nefsc}' ", rerender_office_params)
  # office changed in params
  # cannot test bc negative interaction with {}
  # expect_no_match(init_office_params, rerender_office_params)

  unlink(report_dir, recursive = TRUE)
})

test_that("rerender inherits the year from the existing report", {
  report_dir <- fs::path(withr::local_tempdir(), "report")
  year <- if (format(Sys.Date(), "%Y") == "2001") 2002 else 2001
  create_template(file_dir = dirname(report_dir), year = year, bib_file = FALSE)

  rerender_skeleton(file_dir = report_dir, species = "Red snapper")
  rerender_skeleton(file_dir = report_dir, office = "SEFSC", authors = c("Jane Doe" = "SEFSC"))

  skeleton <- readLines(fs::path(report_dir, "sar_Red_snapper_skeleton.qmd"))
  title <- skeleton[grep("^title:", skeleton)]
  output_file <- skeleton[grep("^output-file:", skeleton)]
  citation <- skeleton[grep("Please cite this publication as:", skeleton) + 2]
  in_header <- readLines(fs::path(report_dir, "support_files", "in-header.tex"))

  expect_match(output_file, paste0("_", year, "\\s*$"))
  expect_match(title, as.character(year))
  expect_match(citation, as.character(year))
  expect_true(any(grepl(as.character(year), in_header, fixed = TRUE)))
})

test_that("rerender preserves custom title numbers when inheriting the year", {
  report_dir <- fs::path(withr::local_tempdir(), "report")
  create_template(
    file_dir = dirname(report_dir), year = 2001, bib_file = FALSE,
    title = "Survey 42 assessment"
  )

  rerender_skeleton(file_dir = report_dir, species = "Red snapper")

  skeleton <- readLines(fs::path(report_dir, "sar_Red_snapper_skeleton.qmd"))
  expect_match(skeleton[grep("^title:", skeleton)], "Survey 42 assessment")
  expect_match(skeleton[grep("^output-file:", skeleton)], "_2001\\s*$")
})

test_that("rerender falls back when the output filename has no year", {
  for (title in c("Assessment 2001", "Assessment")) {
    report_dir <- fs::path(withr::local_tempdir(), "report")
    create_template(
      file_dir = dirname(report_dir), year = 2001, bib_file = FALSE,
      title = title
    )
    skeleton_path <- fs::path(report_dir, "sar_species_skeleton.qmd")
    skeleton <- readLines(skeleton_path)
    skeleton[grep("^output-file:", skeleton)] <- "output-file: custom"
    writeLines(skeleton, skeleton_path)

    rerender_skeleton(file_dir = report_dir, species = "Red snapper")

    skeleton <- readLines(fs::path(report_dir, "sar_Red_snapper_skeleton.qmd"))
    expected_year <- if (title == "Assessment") format(Sys.Date(), "%Y") else "2001"
    expect_match(skeleton[grep("^output-file:", skeleton)], paste0("_", expected_year, "\\s*$"))
    expect_match(skeleton[grep("^title:", skeleton)], title)
  }
})

test_that("year is changed throughout document", {
  create_template(
    bib_file = FALSE,
    species = "Red snapper",
    office = "SEFSC",
    region = "South Atlantic",
    authors = c("Jane Doe" = "SEFSC"),
    year = 2023
  )

  report_dir <- fs::path(getwd(), "report")
  rerender_skeleton(file_dir = report_dir, year = 2027)

  # find year in title, citation, output_file, in-header.tex
  skeleton <- readLines(fs::path(report_dir, "sar_SA_Red_snapper_skeleton.qmd"))
  title <- stringr::str_replace(
    skeleton[grep("title: ", skeleton)],
    "title: ",
    ""
  ) |> stringr::str_extract("\\d{4}")
  citation <- stringr::str_extract(
    skeleton[grep("Please cite this publication as: ", skeleton) + 2],
    "\\d{4}"
  )
  output_file <- stringr::str_replace(
    skeleton[grep("output-file: ", skeleton)],
    "output-file: ",
    ""
  ) |> stringr::str_extract("\\d{4}")
  in_header_lines <- readLines(fs::path(report_dir, "support_files", "in-header.tex"))
  in_header <- in_header_lines[grep("\\ohead[]{\\headmark} \\cofoot[\\pagemark]{\\pagemark}", in_header_lines, fixed = TRUE) + 1] |>
    stringr::str_extract("\\d{4}")

  # tests
  expect_all_equal(c(title, citation, output_file, in_header), "2027")

  unlink(report_dir, recursive = TRUE)
})

test_that("Template rerenders with new section", {
  create_template(
    bib_file = FALSE,
    species = "Red snapper",
    office = "SEFSC",
    region = "South Atlantic",
    authors = c("Jane Doe" = "SEFSC")
  )

  report_dir <- fs::path(getwd(), "report")
  rerender_skeleton(
    file_dir = report_dir,
    new_section = "action",
    section_location = "after-introduction"
  )

  # find year in title, citation, output_file, in-header.tex
  skeleton <- readLines(fs::path(report_dir, "sar_SA_Red_snapper_skeleton.qmd"))
  # section in outline after the introduction
  # extract section names and id if new section is after intro
  child_docs <- stringr::str_extract(skeleton[grep("knitr::knit_child", skeleton)], "(?<=knit_child\\(').*?(?=\\')")
  files <- list.files(report_dir)

  # tests
  expect_true(grep("introduction", child_docs) < grep("action", child_docs))
  expect_true("action.qmd" %in% files)

  unlink(report_dir, recursive = TRUE)
})

test_that("new section retained on rerender.", {
  create_template(
    bib_file = FALSE,
    species = "Red snapper",
    office = "SEFSC",
    region = "South Atlantic",
    authors = c("Jane Doe" = "SEFSC"),
    new_section = "action",
    section_location = "before-discussion"
  )

  report_dir <- fs::path(getwd(), "report")
  rerender_skeleton(
    file_dir = report_dir,
    authors = c("John Doe" = "SEFSC")
  )

  # find year in title, citation, output_file, in-header.tex
  skeleton <- readLines(fs::path(report_dir, "sar_SA_Red_snapper_skeleton.qmd"))
  # section in outline after the introduction
  # extract section names and id if new section is after intro
  child_docs <- stringr::str_extract(skeleton[grep("knitr::knit_child", skeleton)], "(?<=knit_child\\(').*?(?=\\')")
  files <- list.files(report_dir)

  # tests
  expect_true("action.qmd" %in% child_docs)
  expect_true("action.qmd" %in% files)

  unlink(report_dir, recursive = TRUE)
})

test_that("Section retained on create_template when another section is added in rerender_skeleton", {
  create_template(
    bib_file = FALSE,
    species = "Red snapper",
    office = "SEFSC",
    region = "South Atlantic",
    authors = c("Jane Doe" = "SEFSC"),
    new_section = "news",
    section_location = "before-discussion"
  )

  report_dir <- fs::path(getwd(), "report")
  rerender_skeleton(
    file_dir = report_dir,
    new_section = "action",
    section_location = "after-introduction"
  )

  # find year in title, citation, output_file, in-header.tex
  skeleton <- readLines(fs::path(report_dir, "sar_SA_Red_snapper_skeleton.qmd"))
  # section in outline after the introduction
  # extract section names and id if new section is after intro
  child_docs <- stringr::str_extract(skeleton[grep("knitr::knit_child", skeleton)], "(?<=knit_child\\(').*?(?=\\')")
  files <- list.files(report_dir)

  # tests
  expect_true(grep("introduction", child_docs) < grep("action", child_docs))
  expect_true(grep("discussion", child_docs) > grep("news", child_docs))
  expect_true("action.qmd" %in% files)
  expect_true("news.qmd" %in% files)

  unlink(report_dir, recursive = TRUE)
})

test_that("custom sections retained on rerender_skeleton()", {
  create_template(
    bib_file = FALSE,
    species = "Red snapper",
    office = "SEFSC",
    region = "South Atlantic",
    authors = c("Jane Doe" = "SEFSC"),
    custom_sections = c("executive_summary", "assessment", "discussion")
  )

  report_dir <- fs::path(getwd(), "report")
  rerender_skeleton(
    file_dir = report_dir,
    authors = c("John Doe" = "SEFSC"),
    new_section = "action",
    section_location = "after-executive_summary"
  )

  # find year in title, citation, output_file, in-header.tex
  skeleton <- readLines(fs::path(report_dir, "sar_SA_Red_snapper_skeleton.qmd"))
  # section in outline after the introduction
  # extract section names and id if new section is after intro
  child_docs <- stringr::str_extract(skeleton[grep("knitr::knit_child", skeleton)], "(?<=knit_child\\(').*?(?=\\')")
  files <- list.files(report_dir)

  # tests
  expect_true("02_introduction.qmd" %notin% files)
  expect_true("02_introduction.qmd" %notin% child_docs)
  expect_all_true(c(
    "01_executive_summary.qmd", "04a_assessment-configuration.qmd",
    "04b_assessment-results.qmd", "04c_assessment-sensitivity.qmd",
    "04d_assessment-benchmarks.qmd", "04e_assessment-projections.qmd",
    "05_discussion.qmd"
  ) %in% child_docs)
  expect_all_true(c(
    "01_executive_summary.qmd", "04a_assessment-configuration.qmd",
    "04b_assessment-results.qmd", "04c_assessment-sensitivity.qmd",
    "04d_assessment-benchmarks.qmd", "04e_assessment-projections.qmd",
    "05_discussion.qmd"
  ) %in% files)
  expect_true("action.qmd" %in% files)
  expect_true("action.qmd" %in% child_docs)
  expect_true(grep("executive_summary", child_docs) < grep("action", child_docs))


  unlink(report_dir, recursive = TRUE)
})
