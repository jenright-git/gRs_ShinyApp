# Smoke tests: does the app still start, and does it still work with the
# installed gRs? gRs's downstream workflow runs these against each new gRs,
# so a gRs change that breaks the app shows up before the app is redeployed.

# Absolute paths, because testServer() runs inside the app folder.
app_dir <- normalizePath(testthat::test_path("..", "..", "gRs_ShinyApp"))
example_file <- normalizePath(
  testthat::test_path("..", "..", "ChemistryList.xlsx"),
  mustWork = FALSE
)

upload <- function(path) {
  data.frame(
    name = basename(path),
    size = file.size(path),
    type = "",
    datapath = normalizePath(path),
    stringsAsFactors = FALSE
  )
}

test_that("the gRs functions the app calls still accept its arguments", {
  ns <- asNamespace("gRs")
  for (f in c("data_processor", "get_plotting_variables",
              "mann_kendall_test", "select_max_concentration")) {
    expect_true(exists(f, envir = ns, inherits = FALSE), info = f)
  }
  expect_true(all(
    c("lor_multiplier", "nd_threshold", "min_detects") %in%
      names(formals(gRs::mann_kendall_test))
  ))
})

test_that("the app reads the example export in both sample modes", {
  skip_if_not(file.exists(example_file), "ChemistryList.xlsx is missing")
  app <- shiny::shinyAppDir(app_dir)

  shiny::testServer(app, {
    session$setInputs(dedupe_check = FALSE, file_input = upload(example_file))
    normal <- processed_file()
    expect_s3_class(normal$data, "data.frame")
    expect_gt(nrow(normal$data), 0)
    expect_true(all(c("chem_name", "concentration", "chem_group") %in%
                      names(normal$data)))

    session$setInputs(dedupe_check = TRUE)
    expect_gt(nrow(processed_file()$data), 0)
  })
})

test_that("a Mann-Kendall test runs on the example export", {
  skip_if_not(file.exists(example_file), "ChemistryList.xlsx is missing")
  data <- gRs::data_processor(example_file)
  result <- gRs::mann_kendall_test(data, lor_multiplier = 0.5)
  expect_s3_class(result, "data.frame")
  expect_gt(nrow(result), 0)
})
