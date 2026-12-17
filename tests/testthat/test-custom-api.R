test_that("parse_custom_extraction_response parses markdown/PROMPT answer format", {
  prompts <- c("What is the sample size?", "What was the main outcome?")
  response_text <- paste(
    "### PROMPT: What is the sample size?",
    "**ANSWER:** 120 participants.",
    "**SOURCE:** The study included 120 participants.",
    "**PAGE:** 1",
    "",
    "### PROMPT: What was the main outcome?",
    "**ANSWER:** Memory retention score.",
    "**SOURCE:** Memory retention was measured after 24 hours.",
    "**PAGE:** 2",
    sep = "\n"
  )
  parsed <- parse_custom_extraction_response(response_text, prompts)
  expect_length(parsed, 2)
  expect_equal(parsed[[1]]$answer, "120 participants.")
  expect_equal(parsed[[1]]$source, "The study included 120 participants.")
  expect_equal(parsed[[1]]$page, "1")
  expect_equal(parsed[[2]]$answer, "Memory retention score.")
  expect_equal(parsed[[2]]$source, "Memory retention was measured after 24 hours.")
  expect_equal(parsed[[2]]$page, "2")
})

test_that("parse_custom_extraction_response parses plain label format", {
  prompts <- c("What is the sample size?")
  response_text <- paste(
    "PROMPT: What is the sample size?",
    "ANSWER: 120 participants.",
    "SOURCE: The study included 120 participants.",
    "PAGE: 1",
    sep = "\n"
  )
  parsed <- parse_custom_extraction_response(response_text, prompts)
  expect_equal(parsed[[1]]$answer, "120 participants.")
  expect_equal(parsed[[1]]$source, "The study included 120 participants.")
  expect_equal(parsed[[1]]$page, "1")
})

test_that("parse_custom_extraction_response normalizes page labels containing the word Page", {
  prompts <- c("What is the sample size?")
  response_text <- paste(
    "### PROMPT: What is the sample size?",
    "**ANSWER:** 120 participants.",
    "**SOURCE:** The study included 120 participants.",
    "**PAGE:** Page 1",
    sep = "\n"
  )
  parsed <- parse_custom_extraction_response(response_text, prompts)
  expect_equal(parsed[[1]]$page, "1")
})

test_that("parse_custom_extraction_response handles markdown bold labels and numbered prompt lines", {
  prompts <- c("Prompt one", "Prompt two")
  response_text <- paste(
    "**PROMPT:** Prompt one",
    "- **ANSWER:** Answer one",
    "- **SOURCE:** Source one",
    "- **PAGE:** 3",
    "",
    "**PROMPT:** Prompt two",
    "- **ANSWER:** Answer two",
    "- **SOURCE:** Source two",
    "- **PAGE:** 4",
    sep = "\n"
  )
  parsed <- parse_custom_extraction_response(response_text, prompts)
  expect_equal(parsed[[1]]$answer, "Answer one")
  expect_equal(parsed[[1]]$source, "Source one")
  expect_equal(parsed[[1]]$page, "3")
  expect_equal(parsed[[2]]$answer, "Answer two")
  expect_equal(parsed[[2]]$source, "Source two")
  expect_equal(parsed[[2]]$page, "4")
})

test_that("parse_custom_extraction_response returns placeholder for missing prompt section", {
  prompts <- c("Prompt one", "Missing prompt")
  response_text <- paste(
    "### PROMPT: Prompt one",
    "**ANSWER:** Answer one",
    "**SOURCE:** Source one",
    "**PAGE:** 1",
    sep = "\n"
  )
  parsed <- parse_custom_extraction_response(response_text, prompts)
  expect_equal(parsed[[1]]$answer, "Answer one")
  expect_equal(parsed[[2]]$answer, "No response found for this prompt")
  expect_null(parsed[[2]]$source)
  expect_null(parsed[[2]]$page)
})

test_that("parse_custom_extraction_response falls back to labeled fields without PROMPT header", {
  prompts <- c("What is the sample size?")
  response_text <- paste(
    "ANSWER: 120 participants.",
    "SOURCE: The study included 120 participants.",
    "PAGE: 1",
    sep = "\n"
  )
  parsed <- parse_custom_extraction_response(response_text, prompts)
  expect_equal(parsed[[1]]$answer, "120 participants.")
  expect_equal(parsed[[1]]$source, "The study included 120 participants.")
})

test_that("analyze_custom_api validates empty inputs", {
  expect_error(analyze_custom_api(character(0), c("q"), "http://localhost:11434", "m"), "PDF text")
  expect_error(analyze_custom_api("some text", character(0), "http://localhost:11434", "m"), "Prompts")
})

test_that("fetch_custom_models returns structured failure on unreachable server", {
  result <- fetch_custom_models("http://127.0.0.1:1", timeout_seconds = 2)
  expect_false(result$ok)
  expect_equal(result$models, character(0))
  expect_true(is.character(result$message) && nzchar(result$message))
})
