test_that("create_persistent_coding_form copies an uploaded form into a writable persistent path", {
  old_data_dir <- Sys.getenv("R_USER_DATA_DIR", unset = NA_character_)
  data_root <- tempfile("aide_data_")
  dir.create(data_root, recursive = TRUE)
  Sys.setenv(R_USER_DATA_DIR = data_root)
  on.exit({
    if (is.na(old_data_dir)) Sys.unsetenv("R_USER_DATA_DIR") else Sys.setenv(R_USER_DATA_DIR = old_data_dir)
  }, add = TRUE)

  upload_path <- tempfile(fileext = ".xlsx")
  form <- data.frame(
    "List of authors in the paper" = character(0),
    "Year of publication" = character(0),
    "List of contributions in the paper" = character(0),
    check.names = FALSE
  )
  writexl::write_xlsx(form, upload_path)

  persistent <- create_persistent_coding_form(upload_path, "my coding form.xlsx")
  expect_true(file.exists(persistent))
  expect_true(startsWith(persistent, normalizePath(get_recording_data_dir(), winslash = "/")))
  expect_equal(tools::file_ext(persistent), "xlsx")
  df <- read_coding_form_dataframe(persistent)
  expect_equal(names(df), names(form))
  expect_equal(nrow(df), 0)
})

test_that("record_answer_in_coding_form writes answers to the correct columns and rows", {
  path <- tempfile(fileext = ".xlsx")
  form <- data.frame(
    "List of authors in the paper" = character(0),
    "Year of publication" = character(0),
    "List of contributions in the paper" = character(0),
    check.names = FALSE
  )
  writexl::write_xlsx(form, path)

  record_answer_in_coding_form(path, 1, 1, "Alice Johnson, Bob Smith, Carol Lee")
  record_answer_in_coding_form(path, 1, 2, "2024")
  record_answer_in_coding_form(path, 1, 3, "Designed, collected, analyzed")

  df <- read_coding_form_dataframe(path)
  expect_equal(nrow(df), 1)
  expect_equal(names(df), names(form))
  expect_equal(df[[1]][1], "Alice Johnson, Bob Smith, Carol Lee")
  expect_equal(df[[2]][1], "2024")
  expect_equal(df[[3]][1], "Designed, collected, analyzed")

  # A second document row should append without overwriting row 1
  record_answer_in_coding_form(path, 2, 1, "Second paper authors")
  df2 <- read_coding_form_dataframe(path)
  expect_equal(nrow(df2), 2)
  expect_equal(df2[[1]][1], "Alice Johnson, Bob Smith, Carol Lee")
  expect_equal(df2[[1]][2], "Second paper authors")
})

test_that("record_answer_in_coding_form handles existing numeric columns without type errors", {
  path <- tempfile(fileext = ".xlsx")
  form <- data.frame(
    "List of authors in the paper" = "Existing author",
    "Year of publication" = 2020,
    "List of contributions in the paper" = "Existing contribution",
    check.names = FALSE
  )
  writexl::write_xlsx(form, path)
  record_answer_in_coding_form(path, 1, 2, "2024")
  df <- read_coding_form_dataframe(path)
  expect_equal(as.character(df[[2]][1]), "2024")
})

test_that("validate_save_file_path rejects invalid or unwritable targets", {
  expect_error(validate_save_file_path(""), "non-empty")
  expect_error(validate_save_file_path(NULL), "non-empty")

  txt <- tempfile(fileext = ".txt")
  writeLines("x", txt)
  expect_error(validate_save_file_path(txt), "xlsx")

  missing <- tempfile(fileext = ".xlsx")
  expect_error(validate_save_file_path(missing), "exist")

  ok <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(data.frame(a = character(0)), ok)
  expect_equal(validate_save_file_path(ok), normalizePath(ok, winslash = "/"))
})

test_that("CSV coding forms can be read and recorded", {
  path <- tempfile(fileext = ".csv")
  writeLines("List of authors in the paper,Year of publication,List of contributions in the paper", path)
  record_answer_in_coding_form(path, 1, 1, "Alice")
  df <- read_coding_form_dataframe(path)
  expect_equal(df[[1]][1], "Alice")
})
