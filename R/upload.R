# M2: bounded, session-local hand-off from two native JD export files.
# Caller (Shiny) owns temporary-file lifecycle and HTTP request size limits.
# This function does not persist uploads or execute Java diagnostics.
blocked_upload <- function(code, message, previous_name = NULL, current_name = NULL) {
  out <- list(
    status = "blocked",
    validation = list(ok = FALSE,
      errors = validation_message(code, message),
      warnings = validation_message(character(), character()),
      summary = NULL),
    provenance = list(previous_filename = previous_name,
                      current_filename = current_name),
    previous = NULL, current = NULL, comparison = NULL,
    window = NULL, metrics = NULL, rankings = NULL,
    window_spec = NULL, diagnostics = NULL,
    diagnostics_status = "not_run"
  )
  class(out) <- c("revision_analysis", "list")
  out
}

safe_upload_name <- function(name) {
  if (length(name) != 1L || is.na(name) || !nzchar(name))
    return(NA_character_)
  basename(gsub("\\\\", "/", name))
}

# Standard JDemetra+/JWSACruncher CSV names include the output item as a
# suffix (e.g. series_sa.csv). A renamed CSV is still supported, but unknown.
# This is a filename *hint*, never verified component metadata.
csv_component_hint <- function(filename, publication_layout = FALSE) {
  name <- safe_upload_name(filename)
  if (length(name) != 1L || is.na(name) || !nzchar(name)) return(NA_character_)
  if (!grepl("\\.csv$", name, ignore.case = TRUE)) return(NA_character_)
  stem <- sub("\\.csv$", "", name, ignore.case = TRUE)
  if (isTRUE(publication_layout)) {
    # Optional YYYYMM suffix is a filename annotation, never a vintage ID.
    pub_stem <- sub("_[0-9]{4}(0[1-9]|1[0-2])$", "", stem)
    if (grepl("^.+_(A|MT|T)$", pub_stem))
      return(component_from_source(sub("^.*_(A|MT|T)$", "\\1", pub_stem), "publication"))
  }
  stem <- tolower(stem)
  for (comp in c("ycal", "sa", "t", "y")) {
    if (identical(stem, comp) || endsWith(stem, paste0("_", comp)))
      return(comp)
  }
  NA_character_
}

# Display a filename hint without claiming independent content verification.
csv_component_display <- function(provenance) {
  if (identical(provenance$component_identification, "user-declared")) {
    return(paste0(provenance$component_label, " · user-declared"))
  }
  component <- provenance$component
  if (length(component) == 1L && !is.na(component) &&
      component %in% c("sa", "ycal", "t", "y")) {
    return(switch(component, sa = "Seasonally adjusted (SA)",
                  ycal = "Calendar adjusted (YCAL)",
                  t = "Trend", y = "Original"))
  }
  status <- provenance$csv_component_hint_status
  hint <- provenance$csv_component_hint
  if (identical(status, "matching_filename_hints") &&
      length(hint) == 1L && !is.na(hint)) {
    name <- switch(hint, sa = "Seasonally adjusted (SA)",
                   ycal = "Calendar adjusted (YCAL)",
                   t = "Trend", y = "Original", "Component")
    return(paste0(name, " · inferred from CSV filename (unverified)"))
  }
  if (identical(status, "conflicting_filename_hints"))
    return("Component unverified · CSV filenames disagree")
  "Component unverified (CSV)"
}

analyze_native_pair <- function(previous_path, current_path,
                                previous_name = basename(previous_path),
                                current_name = basename(current_path),
                                group_id = "uploaded_pair",
                                component = NULL,
                                window_mode = "Default", k = NULL,
                                max_file_mb = 25, frequency = NULL,
                                component_mode = "automatic",
                                previous_sheet = NULL, current_sheet = NULL,
                                custom_component = NULL) {
  pn <- safe_upload_name(previous_name)
  cn <- safe_upload_name(current_name)
  fail <- function(code, message) blocked_upload(code, message, pn, cn)
  if (length(max_file_mb) != 1L || !is.numeric(max_file_mb) ||
      is.na(max_file_mb) || !is.finite(max_file_mb) || max_file_mb <= 0)
    return(fail("invalid_upload_limit", "Upload size limit must be positive and finite."))
  if (length(previous_path) != 1L || length(current_path) != 1L ||
      is.na(previous_path) || is.na(current_path) ||
      !nzchar(previous_path) || !nzchar(current_path) ||
      !file.exists(previous_path) || !file.exists(current_path))
    return(fail("upload_missing", "Both Previous and Current files are required."))
  sizes <- file.info(c(previous_path, current_path))$size
  if (anyNA(sizes) || any(sizes <= 0))
    return(fail("upload_empty", "Both files must be non-empty readable files."))
  if (any(sizes > max_file_mb * 1024^2))
    return(fail("upload_too_large",
                sprintf("Each file must be at most %g MiB.", max_file_mb)))
  extensions <- tolower(tools::file_ext(c(pn, cn)))
  if (anyNA(extensions) || any(!extensions %in% c("csv", "xlsx", "xls")))
    return(fail("unsupported_file_type", "Use two JD CSV VTable, Publication CSV, JD Excel By Component or Publication Excel files."))
  profile <- if (all(extensions == "csv")) "csv" else
    if (all(extensions %in% c("xlsx", "xls"))) "excel" else "mixed"
  if (identical(profile, "mixed"))
    return(fail("mixed_file_types", "Previous and Current must use the same export format. Upload two files of the same supported profile (JD Excel, JD CSV, Publication Excel or Publication CSV)."))
  if (length(component_mode)!=1L || is.na(component_mode) ||
      !component_mode %in% c("automatic","manual"))
    return(fail("invalid_component_mode","Choose Automatic or Manual component identification."))
  manual <- identical(component_mode,"manual")
  declared_label <- NULL
  if (manual) {
    if (length(component)!=1L || is.na(component) ||
        !component %in% c("sa","ycal","y","t","other","unknown"))
      return(fail("invalid_component","Select a statistical component."))
    declared_label <- switch(component,sa="Seasonally adjusted (SA)",
      ycal="Calendar adjusted (YCAL)",y="Original",t="Trend",
      other=NULL,unknown="Unknown component")
    if (component=="other") {
      if (!is.character(custom_component) || length(custom_component)!=1L ||
          is.na(custom_component) || !nzchar(trimws(custom_component)) ||
          nchar(custom_component)>100L || grepl("[[:cntrl:]]",custom_component))
        return(fail("invalid_component_label","Enter a custom component name (1–100 characters, no control characters)."))
      declared_label <- trimws(custom_component)
    }
    if (component=="unknown") component <- NA_character_
    if (profile=="excel") {
      valid_sheet <- function(s) is.character(s) && length(s)==1L && !is.na(s) && nzchar(s)
      if (!valid_sheet(previous_sheet) || !valid_sheet(current_sheet))
        return(fail("sheet_selection_required","Select a sheet from each workbook."))
      identities <- lapply(c(previous_sheet,current_sheet),selected_sheet_identity)
      known <- vapply(identities,function(z) z$component,character(1))
      if (any(!is.na(known) & (is.na(component) | known!=component)))
        return(fail("component_conflict","Selected sheet identity conflicts with the declared component."))
      if (all(vapply(identities,function(z) z$profile=="publication",logical(1))) &&
          !identical(identities[[1]]$study,identities[[2]]$study))
        return(fail("excel_profile_conflict","Selected publication study identifiers differ."))
      if (all(!is.na(known)) && !identical(identities[[1]]$profile,identities[[2]]$profile))
        return(fail("excel_profile_conflict","Selected sheets use different recognized profiles."))
      profile <- "manual_excel"
    }
  }
  if (!manual && profile == "csv" && !is.null(component))
    return(fail("csv_component_unknown",
                "CSV VTable component cannot be independently selected or verified."))
  if (!is.null(frequency) &&
      (length(frequency) != 1L || is.na(frequency) || !frequency %in% c(4L,12L)))
    return(fail("invalid_frequency", "Frequency must be Automatic, Monthly or Quarterly."))
  if (!is.null(frequency)) frequency <- as.integer(frequency)
  if (profile == "excel") {
    discovery <- tryCatch(discover_excel_pair(previous_path, current_path),
                          error = function(e) NULL)
    if (is.null(discovery))
      return(fail("excel_profile_conflict",
        "Excel profiles or study identifiers are incompatible, ambiguous or unsupported. Use two workbooks of the same supported profile and study."))
    profile <- discovery$profile
  }
  # Never interpolate untrusted parser errors containing temporary upload paths
  # into messages presented to a user. The raw error is not logged either.
  parsed <- tryCatch({
    if (profile == "manual_excel") {
      list(previous=read_selected_excel(previous_path,previous_sheet,"previous",group_id,component,frequency),
           current=read_selected_excel(current_path,current_sheet,"current",group_id,component,frequency),
           components=character())
    } else if (profile %in% c("excel", "publication")) {
      inspector <- if (profile == "publication") inspect_publication_pair else inspect_excel_pair
      inspected <- inspector(previous_path, current_path, group_id, frequency = frequency)
      available <- inspected$common_components
      if (length(available) == 0L) {
        list(problem = "No common, valid Excel component could be read. Check the sheet layout and frequency; select Monthly or Quarterly explicitly if the date axis is ambiguous.",
             code = "excel_component_unavailable")
      } else {
        selected <- tryCatch(choose_excel_component(available, component),
                             error = function(e) NULL)
        if (is.null(selected)) {
          list(problem = paste0("Select a valid common component: ",
                                paste(available, collapse = ", ")),
               code = "component_selection_required")
        } else {
          pair <- inspected$parsed[[selected]]
          list(previous = pair$previous, current = pair$current,
               components = available)
        }
      }
    } else {
      list(previous = read_jd_csv(previous_path, "previous", group_id, frequency),
           current = read_jd_csv(current_path, "current", group_id, frequency),
           components = character())
    }
  }, error = function(e) list(problem =
       "File parsing failed. Check the supported export layout and frequency; select Monthly or Quarterly explicitly if the date axis is ambiguous.",
       code = "upload_parse_failed"))
  if (!is.null(parsed$problem))
    return(fail(parsed$code, parsed$problem))
  if (!identical(unique(parsed$previous$frequency), unique(parsed$current$frequency)))
    return(fail("frequency_mismatch", "Previous and Current frequencies disagree."))
  if (manual) {
    parsed$previous$component <- component
    parsed$current$component <- component
    parsed$previous$component_assurance <- "user-declared"
    parsed$current$component_assurance <- "user-declared"
  }
  # Avoid preserving ephemeral server-side upload paths in analysis objects.
  parsed$previous$source_file <- pn
  parsed$current$source_file <- cn
  output <- build_revision_analysis(parsed$previous, parsed$current,
                                    window_mode = window_mode, k = k)
  output$provenance$input_profile <- profile
  output$provenance$common_components <- parsed$components
  output$provenance$frequency_selection <- if (is.null(frequency)) "automatic" else "manual"
  if (profile %in% c("publication","manual_excel")) {
    output$provenance$previous_sheet <- unique(parsed$previous$source_sheet)
    output$provenance$current_sheet <- unique(parsed$current$source_sheet)
  }
  if (profile == "excel") {
    output$provenance$previous_sheet <- unique(parsed$previous$component)
    output$provenance$current_sheet <- unique(parsed$current$component)
  }
  if (manual) {
    output$provenance$component_identification <- "user-declared"
    output$provenance$component_label <- declared_label
    if (identical(output$status,"ready"))
      output$validation$warnings <- rbind(output$validation$warnings,
        validation_message("component_user_declared",
          "Component identity is user-declared, not independently verified. Confirm both vintages represent the same statistical quantity."))
  }
  # Do not overwrite canonical component/assurance: filename conventions are
  # helpful provenance, not independent evidence of file contents.
  if (profile == "csv") {
    p_hint <- csv_component_hint(pn, attr(parsed$previous, "publication_csv_layout"))
    c_hint <- csv_component_hint(cn, attr(parsed$current, "publication_csv_layout"))
    match_hint <- !is.na(p_hint) && !is.na(c_hint) && identical(p_hint, c_hint)
    conflict_hint <- !is.na(p_hint) && !is.na(c_hint) && !identical(p_hint, c_hint)
    output$provenance$csv_component_hint_previous <- p_hint
    output$provenance$csv_component_hint_current <- c_hint
    output$provenance$csv_component_hint <- if (match_hint) p_hint else NA_character_
    output$provenance$csv_component_hint_status <-
      if (match_hint) "matching_filename_hints" else
      if (conflict_hint) "conflicting_filename_hints" else "unverified"
    if (identical(output$status, "ready") && (conflict_hint || (manual && !is.na(component) && any(!is.na(c(p_hint,c_hint)) & c(p_hint,c_hint)!=component)))) {
      output$validation$warnings <- rbind(output$validation$warnings,
        validation_message("csv_filename_component_conflict",
          "CSV filename hints disagree with each other or the declared component. Confirm the actual contents; filenames do not verify identity."))
    }
  }
  output
}
