# Component identity is profile-specific. Unknown labels are not inferred.
component_from_source <- function(label, profile = c("jd", "publication")) {
  profile <- match.arg(profile)
  mapping <- if (profile == "jd")
    c(y = "y", sa = "sa", ycal = "ycal", t = "t")
  else c(A = "y", MT = "sa", T = "ycal")
  unname(mapping[as.character(label)])
}

# Native JD component tables; conservative automatic parsing, never imputation.
period_token <- function(x) {
  x <- trimws(as.character(x))
  !is.na(x) & grepl("^(\\d{4}[ -]?[QqTt]0?[1-4]|\\d{4}[ -]?[Mm](0?[1-9]|1[0-2])|\\d{4}-\\d{1,2}|\\d{4}-\\d{2}-\\d{2}([ T]\\d{1,2}:\\d{2}:\\d{2}(\\.\\d+)?Z?)?|\\d{2}\\.\\d{2}\\.\\d{4}|\\d{5}(\\.\\d+)?)$", x)
}

parse_periods <- function(x, frequency = NULL) {
  x <- trimws(as.character(x))
  if (!length(x) || any(!period_token(x)))
    stop("Unsupported or ambiguous date representation")
  if (!is.null(frequency) &&
      (length(frequency) != 1L || is.na(frequency) || !frequency %in% c(4L,12L)))
    stop("Frequency must be 4 or 12")
  explicit <- NA_integer_
  q <- grepl("^\\d{4}[ -]?[QqTt]0?[1-4]$", x)
  m <- grepl("^\\d{4}[ -]?[Mm](0?[1-9]|1[0-2])$", x)
  compact <- grepl("^\\d{4}-\\d{1,2}$", x)
  if (all(q) || all(m)) {
    explicit <- if (all(q)) 4L else 12L
    year <- as.integer(substr(x,1,4))
    part <- as.integer(sub("^\\d{4}[ -]?[QqTtMm]", "", x))
    month <- if (explicit == 4L) (part-1L)*3L+1L else part
  } else if (all(compact)) {
    year <- as.integer(substr(x,1,4))
    part <- as.integer(sub("^\\d{4}-","",x))
    if (any(part < 1L | part > 12L)) stop("Invalid period number")
    # Numeric year-part labels do not uniquely identify frequency.
    if (!is.null(frequency)) explicit <- as.integer(frequency)
    else if (any(part > 4L)) explicit <- 12L
    else {
      # Require a consecutive quarterly axis spanning a year boundary and
      # at least one complete year. Sparse monthly axes remain a possible
      # alternative interpretation; manual frequency is always available.
      qi <- sort(unique(year * 4L + part - 1L))
      complete_year <- any(vapply(split(part, year),
        function(z) all(1:4 %in% z), logical(1)))
      if (length(unique(year)) >= 2L && length(qi) >= 5L &&
          complete_year && all(diff(qi) == 1L)) explicit <- 4L
      else stop("Ambiguous year-part labels; specify monthly or quarterly frequency")
    }
    if (explicit == 4L && any(part > 4L)) stop("Invalid quarterly period")
    month <- if (explicit == 4L) (part-1L)*3L+1L else part
  } else {
    if (any(q | m | compact)) stop("Mixed period representations")
    serial <- grepl("^\\d{5}(\\.\\d+)?$",x)
    dotted <- grepl("^\\d{2}\\.\\d{2}\\.\\d{4}$",x)
    x[serial] <- format(as.Date(floor(as.numeric(x[serial])),origin="1899-12-30"),"%Y-%m-%d")
    x[dotted] <- sub("^(\\d{2})\\.(\\d{2})\\.(\\d{4})$","\\3-\\2-\\1",x[dotted])
    iso <- substr(x,1,10)
    date <- as.Date(iso,format="%Y-%m-%d")
    if (anyNA(date) || any(format(date,"%Y-%m-%d") != iso)) stop("Invalid dates")
    time <- substring(x,12)
    has_time <- nchar(x)>10L
    if (any(has_time)) {
      h <- as.integer(sub(":.*","",time[has_time]))
      mm <- as.integer(sub("^\\d{1,2}:(\\d{2}):.*$","\\1",time[has_time]))
      ss <- as.integer(sub("^\\d{1,2}:\\d{2}:(\\d{2}).*$","\\1",time[has_time]))
      if (anyNA(c(h,mm,ss)) || any(h>23L | mm>59L | ss>59L)) stop("Invalid timestamp")
    }
    year <- as.integer(format(date,"%Y")); month <- as.integer(format(date,"%m"))
  }
  if (!is.null(frequency)) {
    if (!is.na(explicit) && explicit != frequency) stop("Conflicting frequency")
    explicit <- as.integer(frequency)
  }
  mi <- year*12L+month-1L
  delta <- diff(sort(unique(mi)))
  if (is.na(explicit)) {
    if (length(delta)<2L) stop("Insufficient dates for frequency detection")
    if (any(delta==1L)) explicit <- 12L else
      if (all(delta %% 3L == 0L) && any(delta==3L)) explicit <- 4L else
        stop("Ambiguous or unsupported frequency")
  }
  index <- if (explicit==12L) mi else year*4L+(month-1L)%/%3L
  if (anyDuplicated(index)) stop("Duplicate normalized periods")
  data.frame(period=period_label(index,explicit),index=index,frequency=explicit)
}

period_label <- function(index, frequency) {
  sprintf(if (frequency == 12L) "%04d-%02d" else "%04dQ%d",
          index %/% frequency, index %% frequency + 1L)
}

numeric_cells <- function(x) {
  x <- trimws(as.character(x))
  missing <- is.na(x) | x %in% c("", "NA", "NaN", ":")
  observed <- x[!missing]
  comma <- any(grepl(",", observed, fixed = TRUE))
  if (comma && any(grepl(".", observed, fixed = TRUE))) stop("Mixed/ambiguous decimal conventions")
  if (comma) x <- sub(",", ".", x, fixed = TRUE)
  value <- suppressWarnings(as.numeric(x)); value[missing] <- NA_real_
  if (any(!missing & is.na(value))) stop("Non-numeric source cell: parse failure")
  value
}

canonical_table <- function(raw, vintage_id, group_id, component = NA_character_,
                            assurance = "not independently verified", source = "", frequency = NULL) {
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)
  if (ncol(raw) < 2) stop("Not a VTable / By Component table")
  # Detect the first date row; its predecessor contains series identifiers.
  date_row <- which(vapply(seq_len(nrow(raw)), function(i) {
    period_token(raw[i, 1])
  }, logical(1)))[1]
  if (is.na(date_row) || date_row < 2L) stop("Cannot identify date axis and series header")
  ids <- as.character(unlist(raw[date_row - 1L, -1L], use.names = FALSE))
  if (anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids)) stop("Missing or duplicate series IDs")
  body <- raw[date_row:nrow(raw), , drop = FALSE]
  periods <- parse_periods(body[[1]], frequency = frequency)
  if (anyDuplicated(periods$index)) stop("Duplicate normalized periods")
  values <- numeric_cells(unlist(body[-1], use.names = FALSE))
  out <- data.frame(series_id = rep(ids, each = nrow(body)),
    period = rep(periods$period, length(ids)), index = rep(periods$index, length(ids)),
    frequency = periods$frequency[1], vintage_id = vintage_id, component = component,
    comparison_group_id = group_id, value = values, component_assurance = assurance,
    source_file = source)
  out$value_status <- ifelse(is.na(out$value), "source_missing", ifelse(is.finite(out$value), "finite", "nonfinite"))
  validate_vintage(out)
  out
}

validate_vintage <- function(x) {
  keys <- c("series_id", "index", "frequency", "vintage_id", "comparison_group_id")
  if (!nrow(x) || anyNA(x[keys]) || anyDuplicated(x[keys])) stop("Empty vintage or invalid/duplicate canonical key")
  if (length(unique(x$vintage_id)) != 1L || length(unique(x$comparison_group_id)) != 1L)
    stop("Expected one vintage and comparison group")
  if (!all(x$frequency %in% c(4L, 12L))) stop("Unsupported frequency")
  invisible(TRUE)
}

# Publication CSV exports may include write.csv()'s unnamed row.names
# column. Remove it only when the following header is a date header and
# every row number is the exact 1-based sequence; never drop a series.
normalize_csv_layout <- function(raw) {
  if (nrow(raw) < 2L || ncol(raw) < 2L)
    stop("CSV requires a header and observations")
  date_header <- function(x) !is.na(x) && identical(tolower(trimws(x)), "date")
  if (ncol(raw) >= 3L && !is.na(raw[1L,1L]) &&
      !nzchar(trimws(raw[1L,1L])) && date_header(raw[1L,2L])) {
    if (!identical(trimws(raw[-1L,1L]), as.character(seq_len(nrow(raw)-1L))))
      stop("Invalid publication CSV row-number column")
    raw <- raw[,-1L,drop=FALSE]
  }
  raw
}

read_jd_csv <- function(path, vintage_id, group_id, frequency = NULL) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  candidates <- lapply(c(";", ",", "\t"), function(sep) tryCatch({
    raw <- read.table(text = lines, sep = sep, header = FALSE, quote = '"',
      comment.char = "", fill = TRUE, colClasses = "character", check.names = FALSE,
      blank.lines.skip = TRUE, na.strings = character())
    raw <- normalize_csv_layout(raw)
    out <- canonical_table(raw, vintage_id, group_id, source = path, frequency = frequency)
    attr(out, "publication_csv_layout") <- identical(tolower(trimws(raw[1L,1L])), "date")
    out
  }, error = function(e) e))
  good <- !vapply(candidates, inherits, logical(1), "error")
  if (sum(good) != 1L) stop("CSV parsing ambiguous/failed: ", paste(vapply(candidates[!good], conditionMessage, ""), collapse = "; "))
  candidates[[which(good)]]
}

read_jd_excel <- function(path, vintage_id, group_id, component = "sa", frequency = NULL) {
  if (!requireNamespace("readxl", quietly = TRUE)) stop("Install readxl for Excel ingestion")
  if (!component %in% readxl::excel_sheets(path)) stop("Component sheet absent")
  raw <- readxl::read_excel(path, sheet = component, col_names = FALSE,
                            col_types = "text", .name_repair = "minimal")
  labels <- unique(na.omit(as.character(unlist(raw[1, ], use.names = FALSE))))
  known_labels <- intersect(labels, c("sa", "t", "ycal", "y"))
  if (length(known_labels) && !identical(known_labels, component)) stop("Component title contradicts selected sheet")
  canonical_table(raw, vintage_id, group_id, component, "component sheet", path, frequency)
}

# Discover structurally valid common Excel component sheets for the upload UI.
# A missing SA sheet is not an error when another supported component is valid.
inspect_excel_pair <- function(previous, current, group_id,
                               vintage_ids = c("previous", "current"), frequency = NULL) {
  if (!requireNamespace("readxl", quietly = TRUE))
    stop("Install readxl for Excel ingestion")
  if (length(vintage_ids) != 2L || anyNA(vintage_ids) ||
      any(!nzchar(vintage_ids)) || identical(vintage_ids[1], vintage_ids[2]))
    stop("Two distinct vintage IDs are required")
  common <- intersect(readxl::excel_sheets(previous), readxl::excel_sheets(current))
  common <- intersect(common, c("sa", "t", "ycal", "y"))
  eligible <- lapply(common, function(comp) tryCatch(list(
    previous = read_jd_excel(previous, vintage_ids[1], group_id, comp, frequency),
    current = read_jd_excel(current, vintage_ids[2], group_id, comp, frequency)),
    error = function(e) conditionMessage(e)))
  names(eligible) <- common
  good <- vapply(eligible, is.list, logical(1))
  list(common_components = common[good],
       invalid_components = eligible[!good],
       parsed = eligible[good])
}

choose_excel_component <- function(available, component = NULL) {
  if (!length(available)) stop("No suitable common component sheets")
  if (!is.null(component)) {
    if (length(component) != 1L || is.na(component) ||
        !component %in% available)
      stop("Selected component is not a valid common component")
    return(component)
  }
  if ("sa" %in% available) return("sa")
  if (length(available) == 1L) return(available[[1L]])
  stop("Select a valid common component: ", paste(available, collapse = ", "))
}

read_excel_pair <- function(previous, current, group_id, component = NULL,
                            vintage_ids = c("previous", "current"), frequency = NULL) {
  inspected <- inspect_excel_pair(previous, current, group_id, vintage_ids, frequency)
  selected <- choose_excel_component(inspected$common_components, component)
  c(inspected$parsed[[selected]],
    list(common_components = inspected$common_components))
}


# Publication Output (Excel): a single study, one header row, component suffixes.
# Sheet identity is a source convention, not proof of the adjustment method.
inspect_publication_sheets <- function(path) {
  sheets <- readxl::excel_sheets(path)
  candidates <- sheets[grepl("^.+_(A|MT|T)$", sheets)]
  if (!length(candidates)) stop("No publication component sheets found")
  suffix <- sub("^.*_(A|MT|T)$", "\\1", candidates)
  study <- sub("_(A|MT|T)$", "", candidates)
  component <- component_from_source(suffix, "publication")
  if (length(unique(study)) != 1L || anyDuplicated(component))
    stop("Ambiguous publication study or component sheets")
  data.frame(sheet = candidates, study = study, component = component,
             stringsAsFactors = FALSE)
}

read_publication_excel <- function(path, vintage_id, group_id,
                                   component = "sa", frequency = NULL) {
  catalog <- inspect_publication_sheets(path)
  if (length(component) != 1L || is.na(component) ||
      !component %in% catalog$component)
    stop("Publication component sheet absent")
  sheet <- catalog$sheet[match(component, catalog$component)]
  raw <- readxl::read_excel(path, sheet = sheet, col_names = FALSE,
                            col_types = "text", .name_repair = "minimal")
  if (nrow(raw) < 2L || ncol(raw) < 2L)
    stop("Publication table requires a header and observations")
  header <- trimws(as.character(raw[[1]][1L]))
  if (is.na(header) || !tolower(header) %in%
      c("date", "tarih", "period", "time_period"))
    stop("Publication first column must be a recognized period header")
  if (!all(period_token(raw[[1]][-1L])))
    stop("Invalid publication period axis")
  out <- canonical_table(raw, vintage_id, group_id, component,
                         "publication sheet convention", path, frequency)
  out$source_profile <- "publication"
  out$source_sheet <- sheet
  out
}

inspect_publication_pair <- function(previous, current, group_id,
                                     vintage_ids = c("previous", "current"),
                                     frequency = NULL) {
  if (length(vintage_ids) != 2L || anyNA(vintage_ids) ||
      any(!nzchar(vintage_ids)) || anyDuplicated(vintage_ids))
    stop("Two distinct vintage IDs are required")
  p <- inspect_publication_sheets(previous)
  q <- inspect_publication_sheets(current)
  if (!identical(unique(p$study), unique(q$study)))
    stop("Publication study mismatch")
  common <- intersect(p$component, q$component)
  eligible <- lapply(common, function(comp) tryCatch({
    a <- read_publication_excel(previous, vintage_ids[1L], group_id, comp, frequency)
    b <- read_publication_excel(current, vintage_ids[2L], group_id, comp, frequency)
    if (!identical(unique(a$frequency), unique(b$frequency)))
      stop("Publication frequency mismatch")
    list(previous = a, current = b)
  }, error = function(e) conditionMessage(e)))
  names(eligible) <- common
  good <- vapply(eligible, is.list, logical(1))
  list(common_components = common[good], invalid_components = eligible[!good],
       parsed = eligible[good])
}

read_publication_pair <- function(previous, current, group_id, component = NULL,
                                  vintage_ids = c("previous", "current"),
                                  frequency = NULL) {
  inspected <- inspect_publication_pair(previous, current, group_id,
                                        vintage_ids, frequency)
  selected <- choose_excel_component(inspected$common_components, component)
  c(inspected$parsed[[selected]],
    list(common_components = inspected$common_components))
}

# Lightweight discovery reads sheet names only; contents are validated on Run Analysis.
discover_excel_profile <- function(path) {
  sheets <- readxl::excel_sheets(path)
  jd <- intersect(sheets, c("sa","ycal","t","y"))
  publication <- sheets[grepl("^.+_(A|MT|T)$", sheets)]
  if (length(jd) && length(publication))
    stop("Ambiguous Excel input profile")
  if (length(jd)) return(list(profile = "excel", components = jd, study = NULL))
  if (length(publication)) {
    catalog <- inspect_publication_sheets(path)
    return(list(profile = "publication", components = catalog$component,
                study = unique(catalog$study)))
  }
  stop("Unsupported Excel input profile")
}

discover_excel_pair <- function(previous, current) {
  a <- discover_excel_profile(previous)
  b <- discover_excel_profile(current)
  if (!identical(a$profile,b$profile))
    stop("Excel input profiles differ")
  if (identical(a$profile,"publication") && !identical(a$study,b$study))
    stop("Publication study mismatch")
  list(profile = a$profile, components = intersect(a$components,b$components))
}


# Manual sheet selection permits arbitrary names, not arbitrary layouts.
selected_sheet_identity <- function(sheet) {
  if (sheet %in% c("y","sa","ycal","t"))
    return(list(profile="excel", component=sheet, study=NULL))
  if (grepl("^.+_(A|MT|T)$",sheet))
    return(list(profile="publication",
      component=component_from_source(sub("^.*_(A|MT|T)$","\\1",sheet),"publication"),
      study=sub("_(A|MT|T)$","",sheet)))
  list(profile="manual_excel", component=NA_character_, study=NULL)
}

read_selected_excel <- function(path, sheet, vintage_id, group_id,
                                component, frequency=NULL) {
  if (length(sheet)!=1L || is.na(sheet) || !sheet %in% readxl::excel_sheets(path))
    stop("Selected sheet absent")
  identity <- selected_sheet_identity(sheet)
  if (!is.na(identity$component) &&
      (is.na(component) || identity$component != component))
    stop("Selected sheet component conflicts with declaration")
  raw <- readxl::read_excel(path,sheet=sheet,col_names=FALSE,
                            col_types="text",.name_repair="minimal")
  if (nrow(raw)<2L || ncol(raw)<2L) stop("Invalid selected table")
  date_row <- which(period_token(raw[[1]]))[1L]
  if (is.na(date_row) || !date_row %in% c(2L,3L))
    stop("Expected one or two header rows followed by observations")
  if (date_row==3L) {
    labels <- intersect(unique(na.omit(as.character(unlist(raw[1,],use.names=FALSE)))),
                        c("y","sa","ycal","t"))
    if (length(labels) && (is.na(component) || !identical(labels,component)))
      stop("Component title conflicts with declaration")
  }
  out <- canonical_table(raw,vintage_id,group_id,component,"user-declared",path,frequency)
  out$source_profile <- "manual_excel"
  out$source_sheet <- sheet
  out
}
