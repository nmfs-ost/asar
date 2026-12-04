test_that("Creates expected start of nearly empty tables doc", {
  # create tables doc
  create_tables_doc(
    subdir = getwd(),
    tables_dir = getwd()
  )

  # read in tables doc
  table_content <- readLines("09_tables.qmd")
  # extract first line
  head_table_content <- table_content[1]
  tail_table_content <- table_content[3]
  # remove line numbers and collapse
  tc_pasted_head <- paste(head_table_content, collapse = "")
  tc_pasted_tail <- paste(tail_table_content, collapse = "")
  
  expected_head_table_content <- "# Tables {#sec-tables}"
  expected_tail_table_content <- "Please refer to the `stockplotr` package downloaded from remotes::install_github('nmfs-ost/stockplotr') to add premade tables."
  
  # test expectation of start of tables doc
  testthat::expect_equal(
    tc_pasted_head,
    expected_head_table_content
  )
  
  # test expectation of end of tables doc
  testthat::expect_equal(
    tc_pasted_tail,
    expected_tail_table_content
  )

  # erase temporary testing files
  file.remove(fs::path(getwd(), "09_tables.qmd"))
})

test_that("Creates expected start of tables doc with table", {
  stockplotr::table_landings(
    stockplotr::example_data,
    make_rda = TRUE,
    interactive = FALSE
  )

  # create tables doc
  create_tables_doc(
    subdir = getwd(),
    tables_dir = getwd()
  )

  # read in tables doc
  table_content <- readLines("09_tables.qmd")
  # extract first 7 lines
  head_table_content <- head(table_content, 7)
  # remove line numbers and collapse
  fc_pasted <- paste(head_table_content, collapse = "")

  # expected tables doc head
  expected_head_table_content <- "# Tables {#sec-tables} ```{r} #| label: 'set-rda-dir-tbls'#| echo: false #| warning: false #| include: false"

  # test expectation of start of tables doc
  testthat::expect_equal(
    fc_pasted,
    expected_head_table_content
  )

  # erase temporary testing files
  file.remove(fs::path(getwd(), "09_tables.qmd"))
  file.remove(fs::path(getwd(), "captions_alt_text.csv"))
  file.remove(fs::path(getwd(), "key_quantities.csv"))
  unlink(fs::path(getwd(), "tables"), recursive = T)
})

# moot bc new checks account for this
# not sure when this might happen
# test_that("Throws warning if chunks with identical labels", {
#   stockplotr::table_landings(
#     stockplotr::example_data,
#     make_rda = TRUE,
#     interactive = FALSE
#   )
#
#   # create tables doc
#   create_tables_doc(
#     subdir = getwd(),
#     tables_dir = getwd()
#   )
#
#   expect_message(
#     create_tables_doc(
#       subdir = getwd(),
#       tables_dir = getwd()
#     ),
#     "Tables doc contains chunks with identical labels:"
#   )
#
#   # erase temporary testing files
#   file.remove(fs::path(getwd(), "09_tables.qmd"))
#   file.remove(fs::path(getwd(), "captions_alt_text.csv"))
#   file.remove(fs::path(getwd(), "key_quantities.csv"))
#   unlink(fs::path(getwd(), "tables"), recursive = T)
# })

test_that("Formerly empty tables doc renders correctly", {
  # create empty tables doc
  create_template(bib_file = FALSE)

  # create example table
  stockplotr::table_landings(
    dat = stockplotr::example_data,
    interactive = FALSE,
    make_rda = TRUE,
    module = "CATCH"
  )

  # rerender tables doc, appending new table
  create_tables_doc(
    subdir = file.path(getwd(), "report"),
    tables_dir = getwd()
  )

  # read in tables doc
  table_content <- readLines(file.path(getwd(), "report", "09_tables.qmd"))
  # extract first 8 lines
  head_table_content <- head(table_content, 8)
  # remove line numbers and collapse
  fc_pasted <- paste(head_table_content, collapse = "")

  # expected tables doc head
  expected_head_table_content <- "# Tables {#sec-tables} ```{r} #| label: 'set-rda-dir-tbls'#| echo: false #| warning: false #| include: falselibrary(gt)"

  # test expectation of start of tables doc
  expect_equal(
    fc_pasted,
    expected_head_table_content
  )

  # erase temporary testing files
  # file.remove(fs::path(getwd(), "09_tables.qmd"))
  file.remove(fs::path(getwd(), "captions_alt_text.csv"))
  file.remove(fs::path(getwd(), "key_quantities.csv"))
  unlink(fs::path(getwd(), "tables"), recursive = T)
  unlink(fs::path(getwd(), "report"), recursive = T)
})

test_that("Adds new table from tables folder.", {
  # Create one figure
  stockplotr::table_landings(
    dat = stockplotr::example_data,
    make_rda = TRUE,
    module = "CATCH"
  )

  create_template(bib_file = FALSE)

  # Make another table
  # stockplotr::table_index(
  #   dat = stockplotr::example_data,
  #   make_rda = TRUE
  # )
  # temporarily create a copy of landings table
  # add above index table once ready
  file.copy(
    from = file.path(getwd(), "tables", "landings_table.rda"),
    to = file.path(getwd(), "tables", "land_table.rda")
  )

  # rerender figures doc, appending new figure
  create_tables_doc(
    subdir = file.path(getwd(), "report"),
    tables_dir = getwd()
  )

  # read in figures doc
  table_content <- readLines(file.path(getwd(), "report", "09_tables.qmd"))
  # Remove the first lines so test doesn't test path differences
  # Note: you CAN NOT test rendering with this approach
  table_content <- table_content[-c(3:11)]
  # remove line numbers and collapse
  fc_pasted <- paste(table_content, collapse = "\n")

  # test expectation of start of figures doc
  expect_snapshot(
    cat(fc_pasted)
  )

  # erase temporary testing files
  file.remove(fs::path("captions_alt_text.csv"))
  file.remove(fs::path("key_quantities.csv"))
  unlink(fs::path("tables"), recursive = T)
  unlink(fs::path("report"), recursive = T)
})

test_that("Legacy tables doc name is renamed to new order", {
  writeLines("# Tables {#sec-tables}", "08_tables.qmd")

  create_tables_doc(
    subdir = getwd(),
    tables_dir = getwd()
  )

  expect_true(file.exists("09_tables.qmd"))
  expect_false(file.exists("08_tables.qmd"))

  file.remove(fs::path(getwd(), "09_tables.qmd"))
})

test_that("Legacy NEMT tables doc name is renamed to new order", {
  writeLines("# Tables {#sec-tables}", "05_tables.qmd")

  create_tables_doc(
    subdir = getwd(),
    tables_dir = getwd()
  )

  expect_true(file.exists("06_tables.qmd"))
  expect_false(file.exists("05_tables.qmd"))

  file.remove(fs::path(getwd(), "06_tables.qmd"))
})

test_that("Legacy SAFE tables doc name is renamed to new order", {
  writeLines("# Tables {#sec-tables}", "11_tables.qmd")

  create_tables_doc(
    subdir = getwd(),
    tables_dir = getwd()
  )

  expect_true(file.exists("12_tables.qmd"))
  expect_false(file.exists("11_tables.qmd"))

  file.remove(fs::path(getwd(), "12_tables.qmd"))
})
