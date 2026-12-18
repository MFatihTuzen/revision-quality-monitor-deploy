# Local prototype: render an already prepared report object, not raw uploads.
# Quarto CLI is sufficient; the quarto R package is not required.
render_revision_report <- function(report, template_dir = "reports", work_parent = tempdir()) {
  if (!inherits(report, "revision_report_data")) stop("Invalid report data.")
  cli <- Sys.which("quarto")
  if (!nzchar(cli)) stop("Quarto CLI is unavailable.")
  templates <- c(file.path(template_dir, c("revision_report.qmd", "report_styles.css")),
    file.path(dirname(template_dir), "R", "series_explorer.R"))
  if (!all(file.exists(templates))) stop("Report template files are missing.")
  work <- tempfile("rqm-report-", tmpdir = work_parent)
  if (!dir.create(work)) stop("Could not create temporary report directory.")
  success <- FALSE
  on.exit(if (!success && unlink(work, recursive = TRUE, force = TRUE) != 0L)
    warning("Temporary report cleanup incomplete.", call. = FALSE), add = TRUE)
  if (!all(file.copy(templates, work))) stop("Could not copy report templates.")
  payload <- file.path(work, "report-data.rds")
  saveRDS(report, payload)
  log <- suppressWarnings(system2(cli,
    c("render", shQuote(normalizePath(file.path(work, "revision_report.qmd"), winslash = "/", mustWork = TRUE)), "--to", "html"),
    stdout = TRUE, stderr = TRUE))
  status <- attr(log, "status")
  html <- file.path(work, "revision_report.html")
  if ((!is.null(status) && status != 0L) || !file.exists(html))
    stop("Quarto report rendering failed.", call. = FALSE)
  if (unlink(payload, force = TRUE) != 0L || file.exists(payload))
    stop("Temporary report data cleanup failed.", call. = FALSE)
  result <- normalizePath(html, winslash = "/", mustWork = TRUE)
  success <- TRUE
  result
}
