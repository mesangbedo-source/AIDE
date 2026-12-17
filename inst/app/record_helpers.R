# Helpers for reliable save paths and Excel/CSV recording.

get_recording_data_dir <- function(data_dir = NULL) {
  if (is.null(data_dir)) {
    data_dir <- tools::R_user_dir("AIDE", which = "data")
  }
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  normalizePath(data_dir, winslash = "/", mustWork = TRUE)
}

recording_workbook_path <- function(upload_name, data_dir = get_recording_data_dir()) {
  upload_name <- if (is.null(upload_name) || length(upload_name) == 0) {
    ""
  } else {
    as.character(upload_name[1])
  }
  stem <- tools::file_path_sans_ext(basename(upload_name))
  if (is.na(stem) || !nzchar(stem)) stem <- "coding_form"
  stem <- gsub("[^A-Za-z0-9._-]", "_", stem)
  stem <- sub("^\\.+", "", stem)
  if (!nzchar(stem)) stem <- "coding_form"
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  candidate <- file.path(data_dir, paste0(stem, "_", stamp, ".xlsx"))
  counter <- 1L
  while (file.exists(candidate)) {
    candidate <- file.path(data_dir, paste0(stem, "_", stamp, "_", counter, ".xlsx"))
    counter <- counter + 1L
  }
  candidate
}

validate_save_file_path <- function(path) {
  if (is.null(path) || length(path) == 0 || is.na(path[1]) ||
      !nzchar(trimws(as.character(path[1])))) {
    stop("Save file path must be a non-empty string.")
  }
  path <- path.expand(trimws(as.character(path[1])))
  if (!nzchar(basename(path))) {
    stop("Save file path must include a file name.")
  }
  ext <- tolower(tools::file_ext(path))
  if (!ext %in% c("xlsx", "xls", "csv")) {
    stop("Save file path must end with .xlsx, .xls, or .csv.")
  }
  if (!file.exists(path)) {
    stop("Save file does not exist: ", path)
  }
  if (file.access(path, mode = 2) != 0) {
    stop("Save file is not writable: ", path)
  }
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

read_coding_form_dataframe <- function(path, name_hint = NULL) {
  if (is.null(path) || length(path) == 0 || !file.exists(path)) {
    stop("Coding form file does not exist.")
  }
  ext_source <- if (!is.null(name_hint) && length(name_hint) > 0 &&
                    nzchar(as.character(name_hint[1]))) {
    as.character(name_hint[1])
  } else {
    path
  }
  ext <- tolower(tools::file_ext(ext_source))
  if (ext == "csv") {
    utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  } else {
    readxl::read_excel(path, sheet = 1)
  }
}

write_coding_form_dataframe <- function(df, path) {
  if (is.null(path) || length(path) == 0) {
    stop("Save file path must be provided.")
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") {
    utils::write.csv(df, path, row.names = FALSE, na = "")
  } else {
    writexl::write_xlsx(df, path)
  }
  invisible(path)
}

create_persistent_coding_form <- function(upload_path, upload_name,
                                          data_dir = get_recording_data_dir()) {
  df <- read_coding_form_dataframe(upload_path, name_hint = upload_name)
  out_path <- recording_workbook_path(upload_name, data_dir = data_dir)
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  write_coding_form_dataframe(df, out_path)
  normalizePath(out_path, winslash = "/", mustWork = TRUE)
}

next_coding_row <- function(path) {
  tryCatch(nrow(read_coding_form_dataframe(path)) + 1L,
           error = function(e) 1L)
}

record_answer_in_coding_form <- function(path, row_index, col_index, response) {
  path <- validate_save_file_path(path)
  df <- as.data.frame(read_coding_form_dataframe(path), stringsAsFactors = FALSE)
  row_index <- suppressWarnings(as.integer(row_index))
  col_index <- suppressWarnings(as.integer(col_index))
  if (is.na(row_index) || length(row_index) != 1 || row_index < 1) {
    stop("Invalid row index for recording.")
  }
  if (is.na(col_index) || length(col_index) != 1 ||
      col_index < 1 || col_index > ncol(df)) {
    stop("Invalid column index for recording.")
  }
  if (row_index > nrow(df)) {
    new_rows <- as.data.frame(
      matrix(NA, nrow = row_index - nrow(df), ncol = ncol(df))
    )
    names(new_rows) <- names(df)
    df <- rbind(df, new_rows)
  }
  df[[col_index]] <- as.character(df[[col_index]])
  df[row_index, col_index] <- as.character(response)
  write_coding_form_dataframe(df, path)
  invisible(df)
}
