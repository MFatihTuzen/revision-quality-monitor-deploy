# Direct runtime requirements, not a version lock or installation script.
# Java and rjd3 packages are development-reference dependencies only.
rqm_core_packages <- function() c("shiny", "DT", "plotly", "htmltools",
                                  "readxl", "lmtest", "urca")

rqm_report_packages <- function(type) {
  stopifnot(length(type)==1L, !is.na(type),
            type %in% c("executive", "portfolio", "series", "archive"))
  c("knitr", "rmarkdown", "plotly", "htmltools",
    if (type=="archive") "jsonlite" else "ggplot2")
}

rqm_runtime_packages <- function() unique(c(rqm_core_packages(),
  rqm_report_packages("portfolio"), rqm_report_packages("archive")))

rqm_report_files <- function(type) {
  stopifnot(length(type)==1L, !is.na(type),
            type %in% c("executive", "portfolio", "series", "archive"))
  if (type=="archive")
    file.path("reports", c("revision_archive.qmd", "archive.js", "report_styles.css"))
  else c(file.path("reports", c("revision_report.qmd", "report_styles.css")),
         file.path("R", "series_explorer.R"))
}

rqm_missing_packages <- function(packages) {
  packages[!vapply(packages, function(p)
    tryCatch(requireNamespace(p, quietly=TRUE), error=function(e) FALSE),
    logical(1))]
}

rqm_report_available <- function(type) {
  if (length(type)!=1L || is.na(type) ||
      !type %in% c("executive", "portfolio", "series", "archive")) return(FALSE)
  nzchar(Sys.which("quarto")) &&
    !length(rqm_missing_packages(rqm_report_packages(type))) &&
    all(file.exists(rqm_report_files(type)))
}

# Version probe checks the executable, not the R rendering engine.
rqm_quarto_version <- function() {
  cli <- Sys.which("quarto")
  if (!nzchar(cli)) return(NA_character_)
  out <- tryCatch(suppressWarnings(system2(cli, "--version", stdout=TRUE, stderr=TRUE)),
                  error=function(e) NULL)
  status <- attr(out,"status")
  if (!length(out) || (!is.null(status) && status!=0L)) return(NA_character_)
  version <- grep("^[0-9]+[.][0-9]+([.][0-9]+)?([.-][A-Za-z0-9.-]+)?$", trimws(out), value=TRUE)
  if (length(version)) version[1L] else NA_character_
}
