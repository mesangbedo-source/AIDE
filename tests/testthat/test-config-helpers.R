test_that("normalize_openai_base_url adds scheme and /v1 when missing", {
  expect_equal(normalize_openai_base_url("http://127.0.0.1:11434"),
               "http://127.0.0.1:11434/v1")
  expect_equal(normalize_openai_base_url("127.0.0.1:11434"),
               "http://127.0.0.1:11434/v1")
  expect_equal(normalize_openai_base_url("192.168.1.152:9200/"),
               "http://192.168.1.152:9200/v1")
  expect_equal(normalize_openai_base_url("localhost:11434"),
               "http://localhost:11434/v1")
  expect_equal(normalize_openai_base_url("http://swift.local:11434/"),
               "http://swift.local:11434/v1")
})

test_that("normalize_openai_base_url preserves explicit paths and strips endpoint suffixes", {
  expect_equal(normalize_openai_base_url("http://127.0.0.1:11434/v1"),
               "http://127.0.0.1:11434/v1")
  expect_equal(normalize_openai_base_url("http://127.0.0.1:11434/v1/"),
               "http://127.0.0.1:11434/v1")
  expect_equal(normalize_openai_base_url("http://host:8000/api/v1"),
               "http://host:8000/api/v1")
  expect_equal(normalize_openai_base_url("http://host:8000/openai"),
               "http://host:8000/openai")
  expect_equal(normalize_openai_base_url("http://host:11434/v1/chat/completions"),
               "http://host:11434/v1")
  expect_equal(normalize_openai_base_url("http://host:11434/v1/models"),
               "http://host:11434/v1")
})

test_that("custom endpoint URLs use normalized base URL", {
  expect_equal(custom_models_url("http://127.0.0.1:11434"),
               "http://127.0.0.1:11434/v1/models")
  expect_equal(custom_models_url("http://127.0.0.1:11434/v1/"),
               "http://127.0.0.1:11434/v1/models")
  expect_equal(custom_chat_completions_url("http://192.168.1.152:9200/v1"),
               "http://192.168.1.152:9200/v1/chat/completions")
  expect_equal(custom_chat_completions_url("swift.local:11434"),
               "http://swift.local:11434/v1/chat/completions")
})

test_that("normalize_openai_base_url rejects empty or malformed URLs", {
  expect_error(normalize_openai_base_url(""), "non-empty")
  expect_error(normalize_openai_base_url("   "), "non-empty")
  expect_error(normalize_openai_base_url(NULL), "non-empty")
})

test_that("extract_openai_model_ids handles standard and Basalt model lists", {
  standard_json <- '{"object":"list","data":[{"id":"model-a"},{"id":"model-b"},{"id":"model-a"}]}'
  expect_equal(extract_openai_model_ids(standard_json), c("model-a", "model-b"))

  basalt_json <- paste0(
    '{"object":"list","data":[{"id":"Qwen4-35b-A3b","owned_by":"basalt"}],',
    '"models":[{"id":"Qwen4-35b-A3b","owned_by":"basalt"}]}'
  )
  expect_equal(extract_openai_model_ids(basalt_json), "Qwen4-35b-A3b")

  ollama_compat_json <- '{"object":"list","data":[{"id":"llama3.2:latest"}]}'
  expect_equal(extract_openai_model_ids(ollama_compat_json), "llama3.2:latest")
})

test_that("extract_openai_model_ids tolerates empty and invalid payloads", {
  expect_equal(extract_openai_model_ids('{"object":"list","data":[]}'), character(0))
  expect_equal(extract_openai_model_ids(list()), character(0))
  expect_equal(extract_openai_model_ids("not json"), character(0))
  expect_equal(extract_openai_model_ids(NULL), character(0))
})

test_that("extract_openai_chat_content handles standard and part-list content", {
  standard <- '{"choices":[{"message":{"role":"assistant","content":"OK"}}]}'
  expect_equal(extract_openai_chat_content(standard), "OK")

  with_reasoning <- paste0(
    '{"choices":[{"message":{"role":"assistant","content":"Final answer",',
    '"reasoning_content":"hidden thoughts"}}]}'
  )
  expect_equal(extract_openai_chat_content(with_reasoning), "Final answer")

  parts <- '{"choices":[{"message":{"content":[{"type":"text","text":"Hello "},{"type":"text","text":"world"}]}}]}'
  expect_equal(extract_openai_chat_content(parts), "Hello world")

  expect_null(extract_openai_chat_content('{"choices":[]}'))
  expect_null(extract_openai_chat_content(NULL))
})

test_that("default config includes custom OpenAI-compatible provider settings", {
  cfg <- get_default_config()
  expect_true(!is.null(cfg$api$custom))
  expect_true(is.character(cfg$api$custom$base_url) && nzchar(cfg$api$custom$base_url))
  expect_true("model" %in% names(cfg$api$custom))
  expect_true("api_key" %in% names(cfg$api$custom))
  # Existing providers remain present
  expect_true(!is.null(cfg$api$gemini))
  expect_true(!is.null(cfg$api$mistral))
  expect_true(!is.null(cfg$api$openrouter))
})
