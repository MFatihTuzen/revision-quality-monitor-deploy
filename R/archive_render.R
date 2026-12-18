# Local archive prototype. Only the final HTML is required for viewing.
render_revision_archive <- function(archive, template_dir="reports", work_parent=tempdir()) {
  if (!inherits(archive,"revision_archive_data")) stop("Invalid archive data.")
  cli <- Sys.which("quarto")
  if (!nzchar(cli)) stop("Quarto CLI is unavailable.")
  templates <- file.path(template_dir,c("revision_archive.qmd","archive.js","report_styles.css"))
  if (!all(file.exists(templates))) stop("Archive templates missing.")
  work <- tempfile("rqm-archive-", tmpdir=work_parent)
  if (!dir.create(work)) stop("Cannot create archive directory.")
  success <- FALSE
  on.exit(if (!success && unlink(work, recursive = TRUE, force = TRUE) != 0L)
    warning("Temporary report cleanup incomplete.", call. = FALSE), add = TRUE)
  if (!all(file.copy(templates,work))) stop("Cannot copy archive templates.")
  saveRDS(archive,file.path(work,"archive-data.rds"))
  log <- suppressWarnings(system2(cli,c("render",shQuote(normalizePath(file.path(work,"revision_archive.qmd"),winslash="/",mustWork=TRUE)),"--to","html"),stdout=TRUE,stderr=TRUE))
  status <- attr(log,"status")
  html <- file.path(work,"revision_archive.html")
  if ((!is.null(status)&&status!=0L)||!file.exists(html))
    stop("Quarto archive rendering failed.", call. = FALSE)
  if (unlink(file.path(work,"archive-data.rds"), force = TRUE) != 0L ||
      file.exists(file.path(work,"archive-data.rds")))
    stop("Temporary archive data cleanup failed.", call. = FALSE)
  result <- normalizePath(html, winslash = "/", mustWork = TRUE)
  success <- TRUE
  result
}
