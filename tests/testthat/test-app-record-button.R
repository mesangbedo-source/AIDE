test_that("uploading a coding form enables Record buttons without file.choose and writes the Excel test copy", {
  old_config_dir <- Sys.getenv("R_USER_CONFIG_DIR", unset = NA_character_)
  old_data_dir <- Sys.getenv("R_USER_DATA_DIR", unset = NA_character_)
  config_root <- tempfile("aide_cfg_")
  data_root <- tempfile("aide_data_")
  dir.create(config_root, recursive = TRUE)
  dir.create(data_root, recursive = TRUE)
  Sys.setenv(R_USER_CONFIG_DIR = config_root)
  Sys.setenv(R_USER_DATA_DIR = data_root)
  on.exit({
    if (is.na(old_config_dir)) Sys.unsetenv("R_USER_CONFIG_DIR") else Sys.setenv(R_USER_CONFIG_DIR = old_config_dir)
    if (is.na(old_data_dir)) Sys.unsetenv("R_USER_DATA_DIR") else Sys.setenv(R_USER_DATA_DIR = old_data_dir)
  }, add = TRUE)

  dir.create(dirname(get_config_path()), recursive = TRUE, showWarnings = FALSE)
  write_config(get_default_config())

  app_file <- aide_helper_path("app.R")
  app_lines <- readLines(app_file, warn = FALSE)
  shinyapp_line <- grep("^shinyApp\\(", app_lines)
  eval(parse(text = app_lines[-shinyapp_line]), envir = globalenv())

  # Uploaded fixture and its source copy (source must remain unchanged)
  fixture_path <- tempfile(fileext = ".xlsx")
  form <- data.frame(
    "List of authors in the paper" = character(0),
    "Year of publication" = character(0),
    "List of contributions in the paper" = character(0),
    check.names = FALSE
  )
  writexl::write_xlsx(form, fixture_path)
  source_md5_before <- tools::md5sum(fixture_path)

  shiny::testServer(server, {
    session$setInputs(codingFormFile = list(
      name = basename(fixture_path),
      datapath = fixture_path,
      size = file.size(fixture_path),
      type = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
    ))

    saved_path <- original_file_path()
    expect_false(is.null(saved_path))
    expect_true(file.exists(saved_path))
    expect_equal(tools::md5sum(saved_path)[[1]] > 0, TRUE)
    expect_equal(names(read_coding_form_dataframe(saved_path)), names(form))

    session$setInputs(
      response_1 = "Alice Johnson, Bob Smith, and Carol Lee",
      response_2 = "2024",
      response_3 = "Designed the study, collected data, analyzed results"
    )
    session$setInputs(record_1 = 1)
    session$setInputs(record_2 = 1)
    session$setInputs(record_3 = 1)

    df <- read_coding_form_dataframe(saved_path)
    expect_equal(nrow(df), 1)
    expect_equal(df[[1]][1], "Alice Johnson, Bob Smith, and Carol Lee")
    expect_equal(as.character(df[[2]][1]), "2024")
    expect_equal(df[[3]][1], "Designed the study, collected data, analyzed results")
  })

  expect_equal(tools::md5sum(fixture_path), source_md5_before)

  # Explicit editable save path should redirect future recordings
  shiny::testServer(server, {
    session$setInputs(codingFormFile = list(
      name = basename(fixture_path),
      datapath = fixture_path,
      size = file.size(fixture_path),
      type = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
    ))
    target_path <- tempfile(fileext = ".xlsx")
    writexl::write_xlsx(form, target_path)

    session$setInputs(saveFilePath = target_path)
    session$setInputs(applySavePath = 1)
    expect_equal(original_file_path(), normalizePath(target_path, winslash = "/"))

    session$setInputs(
      response_1 = "Redirected author answer",
      response_2 = "2025",
      response_3 = "Redirected contribution answer"
    )
    session$setInputs(record_1 = 1)
    session$setInputs(record_2 = 1)
    session$setInputs(record_3 = 1)

    df <- read_coding_form_dataframe(target_path)
    expect_equal(nrow(df), 1)
    expect_equal(df[[1]][1], "Redirected author answer")
    expect_equal(as.character(df[[2]][1]), "2025")
    expect_equal(df[[3]][1], "Redirected contribution answer")
  })
})
