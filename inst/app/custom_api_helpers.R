# Helpers for the Custom API (OpenAI-compatible) provider.
# Sourced by inst/app/app.R at runtime and by the test suite.

.custom_or <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

.custom_error_message <- function(result) {
  if (!is.null(result$message) && length(result$message) > 0 &&
      !is.na(result$message[1]) && nzchar(trimws(as.character(result$message[1])))) {
    return(as.character(result$message[1]))
  }
  body <- .custom_or(result$body, "")
  if (nzchar(trimws(body))) {
    parsed <- tryCatch(jsonlite::fromJSON(body, simplifyVector = FALSE),
                       error = function(e) NULL)
    if (is.list(parsed)) {
      msg <- NULL
      if (is.list(parsed$error) && !is.null(parsed$error$message)) {
        msg <- parsed$error$message
      } else if (is.character(parsed$error)) {
        msg <- parsed$error
      } else if (is.character(parsed$message)) {
        msg <- parsed$message
      } else if (is.character(parsed$detail)) {
        msg <- parsed$detail
      }
      if (!is.null(msg) && length(msg) > 0 && nzchar(trimws(as.character(msg[1])))) {
        return(as.character(msg[1]))
      }
    }
    return(substr(trimws(body), 1, 500))
  }
  if (!is.null(result$status) && !is.na(result$status)) {
    return(paste("HTTP status", result$status))
  }
  "Unknown API error"
}

.custom_api_request <- function(url, method = c("GET", "POST"), api_key = "",
                                body = NULL, timeout_seconds = 60) {
  method <- match.arg(method)
  key <- if (is.null(api_key) || length(api_key) == 0 || is.na(api_key[1])) {
    ""
  } else {
    trimws(as.character(api_key[1]))
  }
  tryCatch({
    req <- httr2::request(url)
    req <- httr2::req_method(req, method)
    if (nzchar(key)) {
      req <- httr2::req_headers(
        req,
        "Accept" = "application/json",
        "Content-Type" = "application/json",
        "Authorization" = paste("Bearer", key)
      )
    } else {
      req <- httr2::req_headers(
        req,
        "Accept" = "application/json",
        "Content-Type" = "application/json"
      )
    }
    if (!is.null(body)) {
      req <- httr2::req_body_json(req, body)
    }
    req <- httr2::req_timeout(req, timeout_seconds)
    req <- httr2::req_error(req, is_error = function(resp) FALSE)
    resp <- httr2::req_perform(req)
    status <- httr2::resp_status(resp)
    body_text <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    list(
      ok = status >= 200 && status < 300,
      status = status,
      body = body_text,
      message = NULL
    )
  }, error = function(e) {
    list(
      ok = FALSE,
      status = NA_integer_,
      body = "",
      message = conditionMessage(e)
    )
  })
}

fetch_custom_models <- function(base_url, api_key = "", timeout_seconds = 20) {
  url <- tryCatch(custom_models_url(base_url), error = function(e) e)
  if (inherits(url, "error")) {
    return(list(ok = FALSE, models = character(0), status = NA_integer_,
                message = conditionMessage(url)))
  }
  result <- .custom_api_request(url, method = "GET", api_key = api_key,
                                timeout_seconds = timeout_seconds)
  if (!result$ok) {
    return(list(ok = FALSE, models = character(0), status = result$status,
                message = .custom_error_message(result)))
  }
  ids <- extract_openai_model_ids(result$body)
  if (length(ids) == 0) {
    return(list(ok = FALSE, models = character(0), status = result$status,
                message = "No models found in the server response."))
  }
  list(ok = TRUE, models = ids, status = result$status,
       message = paste("Found", length(ids), "model(s)."))
}

custom_chat_completion <- function(base_url, model, messages, api_key = "",
                                   temperature = 0.1, max_tokens = NULL,
                                   timeout_seconds = 600) {
  if (is.null(model) || length(model) == 0 || is.na(model[1]) ||
      !nzchar(trimws(as.character(model[1])))) {
    stop("Model must be selected.")
  }
  url <- custom_chat_completions_url(base_url)
  payload <- list(
    model = trimws(as.character(model[1])),
    messages = messages,
    temperature = temperature
  )
  if (!is.null(max_tokens)) {
    payload$max_tokens <- max_tokens
  }
  result <- .custom_api_request(url, method = "POST", api_key = api_key,
                                body = payload, timeout_seconds = timeout_seconds)
  if (!result$ok) {
    return(list(ok = FALSE, content = NULL, status = result$status,
                message = .custom_error_message(result)))
  }
  content <- extract_openai_chat_content(result$body)
  if (is.null(content) || !nzchar(content)) {
    return(list(ok = FALSE, content = NULL, status = result$status,
                message = paste("The server returned an empty or unparseable response:",
                                substr(trimws(result$body), 1, 300))))
  }
  list(ok = TRUE, content = content, status = result$status, message = "OK")
}

test_custom_model <- function(base_url, model, api_key = "", timeout_seconds = 180) {
  messages <- list(
    list(
      role = "user",
      content = "Hello, can you understand and respond to this message?"
    )
  )
  custom_chat_completion(
    base_url = base_url,
    model = model,
    messages = messages,
    api_key = api_key,
    temperature = 0.1,
    max_tokens = 512,
    timeout_seconds = timeout_seconds
  )
}

.clean_extracted_field <- function(txt) {
  if (is.null(txt) || length(txt) == 0 || is.na(txt[1])) return(NULL)
  txt <- as.character(txt[1])
  txt <- trimws(txt)
  txt <- sub("\\n?---\\s*$", "", txt, perl = TRUE)
  txt <- trimws(txt)
  if (grepl("^\\*\\*[^*].*\\*\\*$", txt, perl = TRUE)) {
    txt <- sub("^\\*\\*(.*)\\*\\*$", "\\1", txt, perl = TRUE)
  }
  txt <- trimws(txt)
  if (!nzchar(txt)) return(NULL)
  txt
}

.extract_labeled_fields <- function(section) {
  labels <- c("ANSWER", "SOURCE", "PAGE")
  find_label <- function(label) {
    pattern <- paste0("(?im)(?:^|\\n)[ \\t]*(?:[-*][ \\t]+)?\\*{0,2}",
                      label, "\\*{0,2}[ \\t]*:\\*{0,2}[ \\t]*")
    m <- regexpr(pattern, section, perl = TRUE)
    if (m[1] < 0) return(NULL)
    list(start = as.integer(m[1]),
         len = as.integer(attr(m, "match.length")))
  }
  locations <- lapply(labels, find_label)
  names(locations) <- labels

  extract_one <- function(label) {
    loc <- locations[[label]]
    if (is.null(loc)) return(NULL)
    content_start <- loc$start + loc$len
    other_starts <- unlist(lapply(setdiff(labels, label), function(other) {
      other_loc <- locations[[other]]
      if (is.null(other_loc)) return(NULL)
      other_loc$start
    }), use.names = FALSE)
    other_starts <- other_starts[!is.na(other_starts) & other_starts > content_start]
    content_end <- if (length(other_starts) > 0) {
      min(other_starts) - 1L
    } else {
      nchar(section)
    }
    if (content_end < content_start) return(NULL)
    .clean_extracted_field(substr(section, content_start, content_end))
  }

  answer <- extract_one("ANSWER")
  source <- extract_one("SOURCE")
  page <- extract_one("PAGE")
  if (!is.null(page)) {
    page_number <- regmatches(page, regexpr("[0-9]+", page))
    if (length(page_number) > 0 && nzchar(page_number)) {
      page <- page_number
    }
  }
  list(
    answer = if (is.null(answer)) "No answer found" else answer,
    source = source,
    page = if (is.null(page)) "N/A" else page
  )
}

.split_prompt_sections <- function(response_text) {
  header_pattern <- "(?im)(?:^|\\n)[ \\t]*(?:[-*][ \\t]+)?(?:#{1,6}[ \\t]*)?\\*{0,2}PROMPT\\*{0,2}[ \\t]*:\\*{0,2}[ \\t]*"
  has_headers <- grepl(header_pattern, response_text, perl = TRUE)
  if (!has_headers) return(character(0))
  sections <- strsplit(response_text, header_pattern, perl = TRUE)[[1]]
  if (length(sections) <= 1) return(character(0))
  sections[-1]
}

.match_prompt_section <- function(sections, prompt, used = rep(FALSE, length(sections))) {
  prompt_clean <- trimws(as.character(prompt[1]))
  if (!nzchar(prompt_clean)) return(NULL)
  for (i in seq_along(sections)) {
    if (used[i]) next
    sec_clean <- trimws(sections[[i]])
    sec_clean <- sub("^(?:[-*][ \\t]+|#{1,6}[ \\t]*)", "", sec_clean)
    first_line <- trimws(strsplit(sec_clean, "\n", fixed = TRUE)[[1]][1])
    first_line_clean <- gsub("^\\*+|\\*+$", "", first_line)
    candidates <- c(sec_clean, first_line, first_line_clean)
    for (candidate in candidates) {
      candidate <- trimws(candidate)
      if (!nzchar(candidate)) next
      if (startsWith(tolower(candidate), tolower(prompt_clean))) return(i)
      if (nchar(candidate) >= min(12, nchar(prompt_clean)) &&
          startsWith(tolower(prompt_clean), tolower(candidate))) return(i)
      n <- min(40, nchar(prompt_clean), nchar(candidate))
      if (n >= 10 &&
          identical(tolower(substr(candidate, 1, n)),
                    tolower(substr(prompt_clean, 1, n)))) {
        return(i)
      }
    }
  }
  NULL
}

parse_custom_extraction_response <- function(response_text, prompts) {
  response_text <- paste(as.character(response_text), collapse = "\n")
  response_text <- gsub("\r\n", "\n", response_text, fixed = TRUE)
  response_text <- gsub("\r", "\n", response_text, fixed = TRUE)
  sections <- .split_prompt_sections(response_text)
  used <- rep(FALSE, length(sections))

  lapply(seq_along(prompts), function(i) {
    prompt <- prompts[[i]]
    fields <- NULL
    if (length(sections) > 0) {
      idx <- .match_prompt_section(sections, prompt, used = used)
      if (is.null(idx) && i <= length(sections) && !used[i]) {
        idx <- i
      }
      if (!is.null(idx)) {
        used[idx] <<- TRUE
        fields <- .extract_labeled_fields(sections[[idx]])
      }
    } else if (length(prompts) == 1) {
      fields <- .extract_labeled_fields(response_text)
      if (identical(fields$answer, "No answer found")) {
        trimmed <- trimws(response_text)
        if (nzchar(trimmed)) {
          fields$answer <- trimmed
        }
      }
    }
    if (is.null(fields)) {
      return(list(
        answer = "No response found for this prompt",
        source = NULL,
        page = NULL
      ))
    }
    fields
  })
}

analyze_custom_api <- function(pdf_text, prompts, base_url, model, api_key = "",
                               progress_callback = NULL, timeout_seconds = 600) {
  if (is.null(pdf_text) || length(pdf_text) == 0) {
    stop("PDF text is empty or null")
  }
  pdf_text_chr <- as.character(pdf_text)
  if (all(is.na(pdf_text_chr) | !nzchar(trimws(pdf_text_chr)))) {
    stop("PDF text is empty or null")
  }
  if (is.null(prompts) || length(prompts) == 0) {
    stop("Prompts are empty or null")
  }
  full_pdf_text <- paste(pdf_text_chr, collapse = "\n")
  prompt_block <- paste(prompts, collapse = "\n")
  user_content <- sprintf(
    paste(
      "Analyze this PDF text and answer ALL of the following prompts:",
      "",
      "PDF TEXT:",
      "%s",
      "",
      "PROMPTS:",
      "%s",
      "",
      "IMPORTANT: For EACH prompt, you must provide:",
      "### PROMPT: [original prompt]",
      "**ANSWER:** [comprehensive answer]",
      "**SOURCE:** [exact supporting text from PDF, if no direct text, explain reasoning]",
      "**PAGE:** [page number where source appears]",
      sep = "\n"
    ),
    full_pdf_text,
    prompt_block
  )
  messages <- list(
    list(
      role = "system",
      content = paste("You are an expert PDF analyzer. You will process multiple prompts",
                      "about this document. Respond in the exact format requested",
                      "with no extra commentary.")
    ),
    list(role = "user", content = user_content)
  )
  result <- custom_chat_completion(
    base_url = base_url,
    model = model,
    messages = messages,
    api_key = api_key,
    temperature = 0.1,
    timeout_seconds = timeout_seconds
  )
  if (!result$ok) {
    error_answer <- paste("API Error:", result$message)
    return(lapply(prompts, function(x) {
      list(answer = error_answer, source = NULL, page = NULL)
    }))
  }
  responses <- parse_custom_extraction_response(result$content, prompts)
  if (!is.null(progress_callback)) {
    for (i in seq_along(responses)) {
      progress_callback(i, length(responses))
    }
  }
  responses
}
