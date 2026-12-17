aide_helper_path <- function(name) {
  candidates <- c(
    file.path(getwd(), "inst", "app", name),
    file.path(getwd(), "..", "..", "inst", "app", name),
    file.path(getwd(), "..", "inst", "app", name),
    system.file("app", name, package = "AIDE")
  )
  for (p in candidates) {
    if (!is.null(p) && nzchar(p) && file.exists(p)) {
      return(normalizePath(p))
    }
  }
  stop("Could not locate helper file: ", name)
}

for (aide_helper in c("config_helpers.R", "custom_api_helpers.R", "record_helpers.R")) {
  aide_path <- tryCatch(aide_helper_path(aide_helper), error = function(e) NULL)
  if (!is.null(aide_path)) {
    source(aide_path, local = globalenv())
  }
}

make_sleep_study_pdf <- function() {
  pdf_path <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_path, width = 8.5, height = 11)
  graphics::plot.new()
  graphics::text(0.05, 0.95, adj = c(0, 1), cex = 0.9, labels = paste(
    "Sleep and Memory Retention Study",
    "",
    "This randomized study included 120 participants aged 18 to 30.",
    "Participants were assigned to either 8 hours of sleep or 4 hours of sleep.",
    "The main outcome measure was memory retention score after 24 hours.",
    "Results showed the 8-hour group had a mean memory retention score of 85,",
    "compared to 62 in the 4-hour group. The study was conducted at Example University.",
    sep = "\n"
  ))
  grDevices::dev.off()
  pdf_path
}
