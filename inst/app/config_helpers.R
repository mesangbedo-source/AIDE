#' Get the path to the configuration file
#' @return Path to the configuration file
#' @export
get_config_path <- function() {
  config_dir <- tools::R_user_dir("AIDE", which = "config")
  file.path(config_dir, "config.yml")
}

#' Read configuration settings
#' @return List containing configuration settings
#' @export
read_config <- function() {
  config_path <- get_config_path()
  if (!file.exists(config_path)) {
    stop("Configuration file not found.")
  }
  yaml::read_yaml(config_path)
}

#' Write configuration settings
#' @param config List containing configuration settings
#' @keywords internal
write_config <- function(config) {
  config_path <- get_config_path()
  dir.create(dirname(config_path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(config, config_path)
  
  # Set restrictive file permissions on Unix-like systems
  if (.Platform$OS.type == "unix") {
    Sys.chmod(config_path, mode = "0600")
  }
}

#' Setup initial configuration
#' @export
setup_config <- function() {
  message("Creating configuration file. Never share or commit this file as it will contain sensitive API keys.")
  config_path <- get_config_path()
  
  if (!file.exists(config_path)) {
    write_config(get_default_config())
    message("Configuration file created at: ", config_path)
  } else {
    message("Configuration file already exists at: ", config_path)
  }
}

#' Get default configuration
#' @keywords internal
get_default_config <- function() {
  list(
    api = list(
      gemini = list(
        model = "gemini-1.5-flash",
        api_key = "your_gemini_api_key",
        rate_limits = list(requests_per_minute = 2, requests_per_day = 1500)
      ),
      mistral = list(
        model = "mistral-large-latest",
        api_key = "your_mistral_api_key",
        rate_limits = list(requests_per_minute = 2)
      ),
      openrouter = list(
        model = "enter your model",
        api_key = "your_open_router_api_key",
        rate_limits = list(requests_per_minute = 2)
      ),
      custom = list(
        base_url = "http://localhost:11434/v1",
        model = "",
        api_key = "",
        rate_limits = list(requests_per_minute = 2)
      )
    )
  )
}

#' Normalize an OpenAI-compatible API base URL
#' @param base_url Character string with server URL (IP/hostname/port allowed)
#' @return Normalized base URL ending with API path (usually /v1)
#' @export
normalize_openai_base_url <- function(base_url) {
  if (is.null(base_url) || length(base_url) == 0 || is.na(base_url[1]) ||
      !nzchar(trimws(as.character(base_url[1])))) {
    stop("API base URL must be a non-empty string.")
  }
  url <- trimws(as.character(base_url[1]))
  if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", url)) {
    url <- paste0("http://", url)
  }
  if (!grepl("^https?://", url, ignore.case = TRUE)) {
    stop("API base URL must use http:// or https://.")
  }
  if (!grepl("^https?://[^/]+", url, ignore.case = TRUE)) {
    stop("API base URL must include a hostname or IP address.")
  }
  url <- sub("/+$", "", url)
  url <- sub("/(chat/completions|completions|models)$", "", url)
  url <- sub("/+$", "", url)
  match <- regexec("^https?://[^/]+(/.*)?$", url, ignore.case = TRUE, perl = TRUE)
  parts <- regmatches(url, match)[[1]]
  path <- if (length(parts) >= 2) parts[2] else ""
  if (is.na(path) || path == "" || path == "/") {
    url <- paste0(url, "/v1")
  }
  url
}

#' Build the models endpoint URL for an OpenAI-compatible server
#' @param base_url Base URL of the server
#' @return Full models endpoint URL
#' @export
custom_models_url <- function(base_url) {
  paste0(normalize_openai_base_url(base_url), "/models")
}

#' Build the chat completions endpoint URL for an OpenAI-compatible server
#' @param base_url Base URL of the server
#' @return Full chat completions endpoint URL
#' @export
custom_chat_completions_url <- function(base_url) {
  paste0(normalize_openai_base_url(base_url), "/chat/completions")
}

#' Extract model IDs from an OpenAI-compatible /models response
#' @param response Parsed list or JSON string response
#' @return Character vector of unique model IDs
#' @export
extract_openai_model_ids <- function(response) {
  if (is.null(response)) return(character(0))
  if (is.character(response)) {
    if (length(response) == 0) return(character(0))
    response <- tryCatch(
      jsonlite::fromJSON(paste(response, collapse = "\n"), simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.null(response)) return(character(0))
  }
  collect_block <- function(x) {
    if (is.null(x)) return(character(0))
    if (is.data.frame(x)) {
      col <- intersect(c("id", "name", "model"), names(x))
      if (length(col) == 0) return(character(0))
      return(as.character(x[[col[1]]]))
    }
    if (is.list(x)) {
      if (!is.null(x$id) && is.character(x$id) && length(x$id) > 0) return(x$id[1])
      if (!is.null(x$name) && is.character(x$name) && length(x$name) > 0) return(x$name[1])
      if (!is.null(x$model) && is.character(x$model) && length(x$model) > 0) return(x$model[1])
      return(unlist(lapply(x, collect_block), use.names = FALSE))
    }
    if (is.character(x)) return(x)
    character(0)
  }
  ids <- character(0)
  if (is.list(response)) {
    for (key in c("data", "models")) {
      if (!is.null(response[[key]])) {
        ids <- c(ids, collect_block(response[[key]]))
      }
    }
  }
  ids <- ids[!is.na(ids) & nzchar(trimws(ids))]
  unique(trimws(ids))
}

#' Extract assistant content from an OpenAI-compatible chat completions response
#' @param response Parsed list or JSON string response
#' @return Character scalar content, or NULL if not present
#' @export
extract_openai_chat_content <- function(response) {
  if (is.null(response)) return(NULL)
  if (is.character(response)) {
    if (length(response) == 0) return(NULL)
    response <- tryCatch(
      jsonlite::fromJSON(paste(response, collapse = "\n"), simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.null(response)) return(NULL)
  }
  choices <- response$choices
  if (is.null(choices) || length(choices) == 0) return(NULL)
  choice <- choices[[1]]
  content <- NULL
  if (!is.null(choice$message)) {
    content <- choice$message$content
  }
  if (is.null(content) && !is.null(choice$text)) {
    content <- choice$text
  }
  if (is.null(content)) return(NULL)
  if (is.list(content)) {
    parts <- vapply(content, function(part) {
      if (is.list(part)) {
        if (!is.null(part$text)) {
          as.character(part$text[1])
        } else if (!is.null(part$content)) {
          as.character(part$content[1])
        } else {
          ""
        }
      } else if (is.character(part) && length(part) > 0) {
        part[1]
      } else {
        ""
      }
    }, character(1))
    content <- paste(parts, collapse = "")
  }
  if (length(content) == 0) return(NULL)
  content <- as.character(content)
  if (length(content) > 1) content <- paste(content, collapse = "")
  if (!nzchar(content)) return(NULL)
  content
}