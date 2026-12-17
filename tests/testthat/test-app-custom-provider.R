app_live_base_url <- Sys.getenv("AIDE_LIVE_CUSTOM_API_URL", "http://127.0.0.1:11434")
app_live_models <- tryCatch(
  fetch_custom_models(app_live_base_url, timeout_seconds = 3),
  error = function(e) list(ok = FALSE, models = character(0), message = conditionMessage(e))
)
app_live_model <- Sys.getenv("AIDE_LIVE_CUSTOM_API_MODEL", "")

test_that("Shiny server saves custom URL/model and uses them for test and extraction", {
  skip_if_not(isTRUE(app_live_models$ok),
              paste("Live custom API server unavailable:", app_live_models$message))
  model <- if (nzchar(app_live_model)) app_live_model else app_live_models$models[1]

  old_config_dir <- Sys.getenv("R_USER_CONFIG_DIR", unset = NA_character_)
  config_root <- tempfile("aide_cfg_")
  dir.create(config_root, recursive = TRUE)
  Sys.setenv(R_USER_CONFIG_DIR = config_root)
  on.exit({
    if (is.na(old_config_dir)) {
      Sys.unsetenv("R_USER_CONFIG_DIR")
    } else {
      Sys.setenv(R_USER_CONFIG_DIR = old_config_dir)
    }
  }, add = TRUE)

  dir.create(dirname(get_config_path()), recursive = TRUE, showWarnings = FALSE)
  write_config(get_default_config())

  app_file <- aide_helper_path("app.R")
  app_lines <- readLines(app_file, warn = FALSE)
  shinyapp_line <- grep("^shinyApp\\(", app_lines)
  expect_length(shinyapp_line, 1)
  eval(parse(text = app_lines[-shinyapp_line]), envir = globalenv())

  pdf_path <- make_sleep_study_pdf()

  shiny::testServer(server, {
    session$setInputs(
      llmMethod = "Custom API (OpenAI-Compatible)",
      apiBaseUrlCustom = app_live_base_url,
      apiKeyCustom = "",
      modelSelectCustom = model
    )
    session$setInputs(fetchModelsCustom = 1)
    session$setInputs(saveSettingsCustom = 1)

    saved <- read_config()$api$custom
    expect_equal(saved$base_url, normalize_openai_base_url(app_live_base_url))
    expect_equal(saved$model, model)
    expect_equal(saved$api_key, "")

    session$setInputs(testModelCustom = 1)
    expect_true(is.character(rv$custom_model_test_status) &&
                  grepl("^Response:", rv$custom_model_test_status))

    rv$pdf_text <- pdftools::pdf_text(pdf_path)
    rv$prompts <- c("What is the sample size of the study?",
                    "What was the main outcome measure?")
    session$setInputs(pdfFile = list(datapath = pdf_path,
                                     name = basename(pdf_path)))
    session$setInputs(analyzeBtn = 1)

    expect_length(rv$sources, 2)
    expect_match(rv$sources[[1]], "120")
    expect_match(tolower(rv$sources[[2]]), "memory retention")
    expect_equal(as.character(rv$pages[[1]]), "1")
    expect_equal(as.character(rv$pages[[2]]), "1")
  })
})
