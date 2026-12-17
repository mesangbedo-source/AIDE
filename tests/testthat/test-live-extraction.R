live_custom_base_url <- Sys.getenv("AIDE_LIVE_CUSTOM_API_URL", "http://127.0.0.1:11434")
live_custom_models <- tryCatch(
  fetch_custom_models(live_custom_base_url, timeout_seconds = 3),
  error = function(e) list(ok = FALSE, models = character(0), message = conditionMessage(e))
)
live_custom_model <- Sys.getenv("AIDE_LIVE_CUSTOM_API_MODEL", "")

test_that("live OpenAI-compatible server exposes available models", {
  skip_if_not(isTRUE(live_custom_models$ok),
              paste("Live custom API server unavailable:", live_custom_models$message))
  expect_true(length(live_custom_models$models) > 0)
  expect_true(all(nzchar(live_custom_models$models)))
})

test_that("selected live model responds to a model test using configured URL", {
  skip_if_not(isTRUE(live_custom_models$ok),
              paste("Live custom API server unavailable:", live_custom_models$message))
  model <- if (nzchar(live_custom_model)) live_custom_model else live_custom_models$models[1]
  test_result <- test_custom_model(live_custom_base_url, model, timeout_seconds = 180)
  expect_true(test_result$ok, info = test_result$message)
  expect_true(is.character(test_result$content) && nzchar(test_result$content))
})

test_that("selected live model performs actual PDF data extraction", {
  skip_if_not(isTRUE(live_custom_models$ok),
              paste("Live custom API server unavailable:", live_custom_models$message))
  model <- if (nzchar(live_custom_model)) live_custom_model else live_custom_models$models[1]

  pdf_path <- make_sleep_study_pdf()
  pdf_text <- pdftools::pdf_text(pdf_path)
  expect_true(length(pdf_text) >= 1 && nzchar(pdf_text[1]))

  # Simulate the coding form's first row (column names) used by AIDE as prompts
  coding_form_path <- tempfile(fileext = ".xlsx")
  coding_form <- data.frame(
    "What is the sample size of the study?" = NA_character_,
    "What was the main outcome measure?" = NA_character_,
    check.names = FALSE
  )
  writexl::write_xlsx(coding_form, coding_form_path)
  prompts <- as.character(names(readxl::read_excel(coding_form_path)))
  expect_equal(prompts, c("What is the sample size of the study?",
                          "What was the main outcome measure?"))

  extraction <- analyze_custom_api(
    pdf_text = pdf_text,
    prompts = prompts,
    base_url = live_custom_base_url,
    model = model,
    timeout_seconds = 300
  )
  expect_length(extraction, 2)
  expect_match(tolower(extraction[[1]]$answer), "120")
  expect_match(tolower(extraction[[1]]$answer), "participants")
  expect_match(tolower(extraction[[2]]$answer), "memory retention")
  expect_true(!is.null(extraction[[1]]$source) &&
                grepl("120", extraction[[1]]$source))
  expect_equal(as.character(extraction[[1]]$page), "1")
  expect_equal(as.character(extraction[[2]]$page), "1")
})
