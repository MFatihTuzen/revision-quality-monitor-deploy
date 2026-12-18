# Run scripts from the repository root. A local library is optional and ignored.
if (dir.exists(".r-library")) .libPaths(c(normalizePath(".r-library"), .libPaths()))
options(stringsAsFactors = FALSE)
# Runtime only: legacy Java reference adapter is intentionally not sourced.
# For historical reference work, source("R/diagnostics.R") explicitly.
for (f in c("runtime_dependencies.R", "input.R", "construction.R", "metrics.R", "validation.R", "analysis.R", "upload.R", "series_explorer.R"))
  source(file.path("R", f))
