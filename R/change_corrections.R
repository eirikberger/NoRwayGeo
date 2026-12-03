.change_keys <- function(from, to, date) {
  paste(from, to, date, sep = "/")
}

.change_manifest_error <- function(message, ids) {
  stop(message, ": ", paste(ids, collapse = ", "), call. = FALSE)
}

.is_change_date <- function(x) {
  parsed <- as.Date(x, format = "%Y-%m-%d")
  !is.na(parsed) & !is.na(x) & format(parsed, "%Y-%m-%d") == x
}

.validate_change_corrections <- function(corrections) {
  columns <- c(
    "correction_id", "action", "klass_from", "klass_to", "klass_date",
    "from", "to", "from_name", "to_name", "effective_date", "effective_year",
    "date_precision", "change_type", "residents_at_transfer", "source_url", "notes"
  )
  if (!identical(names(corrections), columns)) {
    stop("Unexpected columns in the change corrections manifest.", call. = FALSE)
  }

  numeric_columns <- c("klass_from", "klass_to", "from", "to", "effective_year", "residents_at_transfer")
  for (column in numeric_columns) {
    values <- corrections[[column]]
    if (!is.numeric(values) || any(!is.na(values) & (!is.finite(values) | values != trunc(values)))) {
      stop("Expected integer values in change correction column: ", column, call. = FALSE)
    }
  }

  ids <- corrections[["correction_id"]]
  is_replacement <- corrections[["action"]] == "replace"
  precision <- corrections[["date_precision"]]
  date <- corrections[["effective_date"]]
  year <- corrections[["effective_year"]]

  expected_keys <- .change_keys(
    corrections[["klass_from"]], corrections[["klass_to"]], corrections[["klass_date"]]
  )
  outcomes <- .change_keys(
    corrections[["from"]], corrections[["to"]],
    ifelse(precision == "day", date, year)
  )
  invalid <- is.na(ids) | !nzchar(ids) | duplicated(ids) |
    !corrections[["action"]] %in% c("add", "replace") |
    !precision %in% c("day", "year") |
    is.na(year) | year < 1838L | year > 9998L |
    (precision == "day" & (!.is_change_date(date) | substr(date, 1L, 4L) != year)) |
    (precision == "year" & !is.na(date)) |
    !corrections[["change_type"]] %in% c("boundary_transfer", "merger", "split", "continuation") |
    is.na(corrections[["from_name"]]) | is.na(corrections[["to_name"]]) |
    is.na(corrections[["source_url"]]) | !grepl("^https://", corrections[["source_url"]]) |
    (!is.na(corrections[["residents_at_transfer"]]) & corrections[["residents_at_transfer"]] < 0L) |
    duplicated(outcomes)
  for (column in c("from", "to")) {
    code <- corrections[[column]]
    invalid <- invalid | is.na(code) | code < 100L | code > 9998L
  }
  for (column in c("klass_from", "klass_to")) {
    code <- corrections[[column]]
    invalid <- invalid | (is_replacement & (is.na(code) | code < 100L | code > 9998L)) |
      (!is_replacement & !is.na(code))
  }
  invalid <- invalid | (is_replacement & !.is_change_date(corrections[["klass_date"]])) |
    (!is_replacement & !is.na(corrections[["klass_date"]])) |
    (is_replacement & (duplicated(expected_keys) | duplicated(expected_keys, fromLast = TRUE)))
  if (any(is.na(invalid) | invalid)) {
    .change_manifest_error("Invalid change correction", ids[is.na(invalid) | invalid])
  }
  invisible(corrections)
}

.read_change_corrections <- function() {
  corrections <- fread(
    .extdata_path("change_corrections_v1.csv"),
    na.strings = "",
    colClasses = list(
      integer = c("klass_from", "klass_to", "from", "to", "effective_year", "residents_at_transfer"),
      character = c("klass_date", "effective_date", "notes")
    )
  )
  .validate_change_corrections(corrections)
  corrections
}

.apply_change_corrections <- function(raw, corrections) {
  .validate_change_corrections(corrections)
  raw <- unique(raw)
  raw[["change_date"]] <- as.IDate(raw[["change_date"]])
  raw_date <- as.character(raw[["change_date"]])
  key <- .change_keys(raw[["from"]], raw[["to"]], raw_date)
  if (anyDuplicated(key)) {
    .change_manifest_error("Conflicting KLASS records", key[duplicated(key)])
  }

  old <- match(.change_keys(
    corrections[["klass_from"]], corrections[["klass_to"]], corrections[["klass_date"]]
  ), key)

  # An upstream correction may use either the recorded event date or its annual
  # classification date. Keep that coordinate separate from the sourced date.
  candidates <- do.call(cbind, lapply(
    list(
      corrections[["effective_date"]], corrections[["klass_date"]],
      paste0(corrections[["effective_year"]], "-01-01")
    ),
    function(date) {
      matching <- match(.change_keys(corrections[["from"]], corrections[["to"]], date), key)
      matching[is.na(date)] <- NA_integer_
      matching
    }
  ))
  old[corrections[["action"]] == "add"] <- NA_integer_
  adopted <- rep(NA_integer_, nrow(corrections))
  for (i in seq_len(nrow(corrections))) {
    matches <- unique(candidates[i, !is.na(candidates[i, ])])
    alternatives <- setdiff(matches, old[i])
    if (length(alternatives) > 1L) {
      .change_manifest_error("Multiple KLASS records match change correction", corrections[["correction_id"]][i])
    }
    choice <- c(alternatives, matches)
    if (length(choice) > 0L) {
      adopted[i] <- choice[1L]
    }
  }

  stale <- corrections[["action"]] == "replace" & is.na(old) & is.na(adopted)
  if (any(stale)) {
    .change_manifest_error("KLASS change correction needs review", corrections[["correction_id"]][stale])
  }

  claimed_by <- rep(corrections[["correction_id"]], 2L)
  claimed <- unique(data.table(index = c(old, adopted), correction = claimed_by))
  claimed <- claimed[!is.na(claimed[["index"]])]
  if (anyDuplicated(claimed[["index"]])) {
    conflicts <- duplicated(claimed[["index"]]) | duplicated(claimed[["index"]], fromLast = TRUE)
    .change_manifest_error("Competing change corrections match a single KLASS record", claimed[["correction"]][conflicts])
  }
  remove <- claimed[["index"]]
  retained <- raw[setdiff(seq_len(nrow(raw)), remove)]
  retained[, c(
    "effective_year", "effective_date", "date_precision", "transition_date",
    "change_type", "correction_id", "source_url", "residents_at_transfer",
    "klass_from", "klass_to", "klass_date", "notes"
  ) := list(
    get("year"), as.character(get("change_date")), "classification", as.character(get("change_date")),
    NA_character_, NA_character_, "https://data.ssb.no/api/klass/v1/classifications/131",
    NA_integer_, get("from"), get("to"), as.character(get("change_date")), NA_character_
  )]

  # Prefer an adopted upstream change, then the anchored record, for identity
  # resolution. Supplemental records have a transition date only at day precision.
  adopted[is.na(adopted)] <- old[is.na(adopted)]
  official_date <- raw_date[adopted]
  transition <- official_date
  transition[is.na(transition)] <- corrections[["effective_date"]][is.na(transition)]

  amended <- data.table(
    from = corrections[["from"]],
    to = corrections[["to"]],
    year = corrections[["effective_year"]],
    change_date = as.IDate(transition),
    tidligere_kommunenavn = corrections[["from_name"]],
    ny_kommunenavn = corrections[["to_name"]],
    effective_year = corrections[["effective_year"]],
    effective_date = corrections[["effective_date"]],
    date_precision = corrections[["date_precision"]],
    transition_date = transition,
    change_type = corrections[["change_type"]],
    correction_id = corrections[["correction_id"]],
    source_url = corrections[["source_url"]],
    residents_at_transfer = corrections[["residents_at_transfer"]],
    klass_from = raw[["from"]][adopted],
    klass_to = raw[["to"]][adopted],
    klass_date = official_date,
    notes = corrections[["notes"]]
  )
  changes <- rbindlist(list(retained, amended), use.names = TRUE)
  setorderv(changes, c("year", "from", "to", "effective_date", "change_date"))
  changes[]
}
