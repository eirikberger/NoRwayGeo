.extdata_path <- function(file) {
  path <- system.file("extdata", file, package = "NoRwayGeo")
  if (!nzchar(path)) {
    stop("Could not find package data file: ", file, call. = FALSE)
  }
  path
}

.read_changes <- function(corrected = TRUE) {
  dta <- fread(.extdata_path("historical_municipalities.csv"))
  if (!"change_date" %in% names(dta)) {
    dta[, change_date := as.IDate(NA_character_)]
  } else {
    dta[, change_date := as.IDate(change_date)]
  }
  if (!"ny_kommunenavn" %in% names(dta)) {
    dta[, ny_kommunenavn := NA_character_]
  }
  if (!corrected) {
    return(dta[])
  }
  .apply_change_corrections(dta, .read_change_corrections())
}

.validate_period_name_overrides <- function(overrides, periods) {
  required <- c("municipality_number", "valid_from", "valid_to", "ssb_name",
                "official_name", "name_source")
  if (!all(required %in% names(overrides)) || nrow(overrides) == 0L ||
      anyNA(as.list(overrides)[required], recursive = TRUE) ||
      !is.integer(overrides$municipality_number) ||
      !is.character(overrides$ssb_name) || !is.character(overrides$official_name) ||
      !is.character(overrides$name_source) ||
      !inherits(overrides$valid_from, "Date") || !inherits(overrides$valid_to, "Date") ||
      any(!is.finite(overrides$valid_from) | !is.finite(overrides$valid_to)) ||
      any(overrides$valid_from >= overrides$valid_to) ||
      any(!nzchar(trimws(overrides$ssb_name)) | !nzchar(trimws(overrides$official_name))) ||
      any(!grepl("^https?://[^[:space:]]+$", overrides$name_source))) {
    stop("Invalid municipality period name overrides.", call. = FALSE)
  }

  overrides <- overrides[order(municipality_number, valid_from)]
  for (i in seq_len(nrow(overrides))) {
    override <- overrides[i]
    previous <- i - 1L
    if (i > 1L && overrides$municipality_number[previous] == override$municipality_number &&
        overrides$valid_to[previous] > override$valid_from) {
      stop("Overlapping municipality period name overrides.", call. = FALSE)
    }

    rows <- periods[
      municipality_number == override$municipality_number &
        valid_from < override$valid_to & valid_to > override$valid_from
    ][order(valid_from)]
    if (nrow(rows) == 0L || rows$valid_from[1L] > override$valid_from ||
        rows$valid_to[nrow(rows)] < override$valid_to ||
        any(utils::head(rows$valid_to, -1L) != utils::tail(rows$valid_from, -1L))) {
      stop("Name override is outside Klass coverage for municipality ",
           override$municipality_number, ".", call. = FALSE)
    }
    if (any(!(rows$ssb_name %in% c(override$ssb_name, override$official_name)))) {
      stop("Unexpected Klass name for municipality ", override$municipality_number,
           " in the period name overrides.", call. = FALSE)
    }
  }
}

.read_periods <- function(corrected = TRUE) {
  if (!is.logical(corrected) || length(corrected) != 1L || is.na(corrected)) {
    stop("`corrected` must be TRUE or FALSE.", call. = FALSE)
  }
  dta <- as.data.table(readRDS(.extdata_path("municipality_periods.rds")))
  dta[, valid_from := as.IDate(valid_from)]
  dta[, valid_to := as.IDate(valid_to)]
  dta[, ssb_name := official_name]
  dta[, name_source := NA_character_]

  if (corrected) {
    overrides <- fread(.extdata_path("municipality_period_name_overrides_v1.csv"))
    .validate_period_name_overrides(overrides, dta)
    for (i in seq_len(nrow(overrides))) {
      override <- overrides[i]
      overlaps <- dta$municipality_number == override$municipality_number &
        dta$valid_from < override$valid_to & dta$valid_to > override$valid_from &
        dta$ssb_name != override$official_name
      rows <- dta[overlaps]
      before <- rows[valid_from < override$valid_from]
      before[, valid_to := override$valid_from]
      after <- rows[valid_to > override$valid_to]
      after[, valid_from := override$valid_to]
      rows[, valid_from := pmax(valid_from, override$valid_from)]
      rows[, valid_to := pmin(valid_to, override$valid_to)]
      rows[, `:=`(
        official_name = override$official_name,
        municipality_name = override$official_name,
        name_source = override$name_source
      )]
      dta <- rbindlist(list(dta[!overlaps], before, rows, after))
    }
  }

  dta[, valid_from_date := as.Date(valid_from)]
  dta[, valid_to_date := as.Date(valid_to)]
  setorder(dta, valid_from, municipality_number)
  dta[]
}

.check_municipality_coverage <- function(periods, date) {
  first_date <- min(periods$valid_from_date)
  last_date <- max(periods$valid_to_date) - 1L
  if (date < first_date || date > last_date) {
    stop(
      "Date ", format(date), " is outside the bundled municipality data (",
      format(first_date), " through ", format(last_date), ").",
      call. = FALSE
    )
  }
}

.read_aliases <- function() {
  dta <- fread(.extdata_path("municipality_names.csv"))
  dta <- dta[!is.na(municipality_number)]
  dta[, municipality_number := as.integer(municipality_number)]
  dta[, county_number := floor(municipality_number / 100)]
  date_columns <- intersect(c("alias_valid_from", "alias_valid_to"), names(dta))
  for (column in date_columns) {
    set(dta, j = column, value = as.Date(dta[[column]]))
  }
  dta[]
}

.normalize_municipality_date <- function(year = NULL, date = NULL) {
  if (!is.null(year) && !is.null(date)) {
    stop("Use either `year` or `date`, not both.", call. = FALSE)
  }

  if (is.null(date) && is.null(year)) {
    return(Sys.Date())
  }

  if (!is.null(year)) {
    year <- as.character(year)
    if (length(year) != 1L || is.na(year) || !grepl("^[0-9]{4}$", year) ||
        year == "0000") {
      stop("`year` must be a single four-digit year.", call. = FALSE)
    }
    return(as.Date(paste0(year, "-01-01"), format = "%Y-%m-%d"))
  }

  if (length(date) != 1L || is.na(date)) {
    stop("`date` must be a single non-missing date.", call. = FALSE)
  }
  if (inherits(date, c("Date", "POSIXt"))) {
    date <- as.Date(date)
    if (is.finite(unclass(date))) {
      return(date)
    }
  } else if (is.character(date) || is.factor(date)) {
    date <- as.character(date)
    if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date)) {
      parsed_date <- as.Date(date, format = "%Y-%m-%d")
      if (!is.na(parsed_date)) {
        return(parsed_date)
      }
    }
  }
  stop("`date` must be a valid Date, POSIXt value, or YYYY-MM-DD string.", call. = FALSE)
}

.normalize_county_number <- function(county_number) {
  county <- as.character(county_number)
  if (length(county) != 1L || is.na(county) || !grepl("^[0-9]{1,2}$", county) ||
      as.integer(county) == 0L) {
    stop("`county_number` must be a single one- or two-digit county code.", call. = FALSE)
  }
  as.integer(county)
}

.as_municipality_number <- function(x) {
  if (is.numeric(x)) {
    valid <- is.finite(x) & x == trunc(x) & x >= 1 & x <= 9999
    x[!valid] <- NA_integer_
    return(as.integer(x))
  }

  x <- trimws(as.character(x))
  x[!is.na(x) & !grepl("^[0-9]{1,4}$", x)] <- NA_character_
  number <- as.integer(x)
  number[!is.na(number) & number == 0L] <- NA_integer_
  number
}

.municipality_year_window <- function(from_year, to_year, interval) {
  parse_year <- function(year, argument) {
    year <- as.character(year)
    if (length(year) != 1L || is.na(year) || !grepl("^[0-9]{4}$", year) ||
        year == "0000") {
      stop("`", argument, "` must be a single four-digit year.", call. = FALSE)
    }
    as.integer(year)
  }

  from_year <- parse_year(from_year, "from_year")
  to_year <- parse_year(to_year, "to_year")
  if (to_year < from_year) {
    stop("`to_year` must be greater than or equal to `from_year`.", call. = FALSE)
  }

  list(
    from_year = from_year,
    to_year = to_year,
    start = as.Date(sprintf("%04d-01-01", from_year)),
    end = as.Date(sprintf("%04d-%s", to_year, if (interval == "calendar") "12-31" else "01-01")),
    interval = interval
  )
}

.filter_structural_changes <- function(dta, include_self_changes = FALSE) {
  if (include_self_changes || nrow(dta) == 0L) {
    return(dta)
  }

  event <- ifelse(is.na(dta$effective_date), dta$effective_year, as.character(dta$effective_date))
  from_keys <- paste(event, dta$from)
  to_keys <- paste(event, dta$to)
  non_self <- dta$from != dta$to
  dta[non_self | from_keys %in% c(from_keys[non_self], to_keys[non_self])]
}

.select_municipality_changes <- function(window, include_self_changes, corrected = TRUE) {
  dta <- .read_changes(corrected = corrected)
  original_columns <- names(dta)
  if (!corrected) {
    dta[["effective_date"]] <- dta$change_date
    dta[["effective_year"]] <- dta$year
  }
  if (window$interval == "calendar") {
    selected <- dta$effective_year >= window$from_year & dta$effective_year <= window$to_year
  } else {
    effective_date <- as.Date(dta$effective_date)
    selected <- ifelse(
      is.na(effective_date),
      dta$effective_year >= window$from_year & dta$effective_year < window$to_year,
      effective_date > window$start & effective_date <= window$end
    )
  }

  dta <- dta[which(selected & !is.na(dta$from) & !is.na(dta$to))]
  dta <- .filter_structural_changes(dta, include_self_changes)
  setorderv(dta, c("effective_year", "effective_date", "from", "to"), na.last = TRUE)
  dta[, original_columns, with = FALSE]
}

#' Municipality code periods
#'
#' Returns the bundled municipality-code periods from SSB Klass classification
#' 131, starting in 1838. Each period includes its start date and excludes its
#' end date. Documented local name corrections can subdivide an SSB period.
#'
#' @param include_notes Logical. Include SSB notes in the returned table.
#' @param corrected Logical. Apply documented local historical name corrections.
#'   Use `FALSE` for the original Klass periods and names.
#' @return A data.table with municipality numbers, names, county numbers and
#' validity periods. `official_name` includes all languages shown for the
#' period, and `municipality_name` is its first name. `ssb_name` preserves
#' the original SSB label. `name_source` gives a source URL for an applied
#' local historical correction and is missing for other rows.
#' @examples
#' municipality_code_periods()
#' @export
municipality_code_periods <- function(include_notes = FALSE, corrected = TRUE) {
  dta <- .read_periods(corrected)
  dta[, c("valid_from_date", "valid_to_date") := NULL]

  if (!isTRUE(include_notes) && "notes" %in% names(dta)) {
    dta[, notes := NULL]
  }

  dta[]
}

#' Municipality codes at a year or date
#'
#' Returns the municipality codes active in SSB Klass classification 131 at
#' the given year or date, with documented local historical name corrections.
#' With neither argument, the current system date is used. A date outside the
#' bundled validity periods raises an error.
#'
#' @param year A single four-digit year. The lookup uses January 1.
#' @param date A single Date, POSIXt value or YYYY-MM-DD string.
#' @param county_number Optional single county number, with or without a leading zero.
#' @param include_notes Logical. Include SSB notes in the returned table.
#' @param corrected Logical. Apply documented local historical name corrections.
#'   Use `FALSE` for the original Klass periods and names.
#' @return A data.table of active municipality codes with the columns described
#' in [municipality_code_periods()].
#' @examples
#' municipality_codes(year = 2026)
#' municipality_codes(year = 2026, county_number = 32)
#' @export
municipality_codes <- function(year = NULL,
                               date = NULL,
                               county_number = NULL,
                               include_notes = FALSE,
                               corrected = TRUE) {
  date <- .normalize_municipality_date(year = year, date = date)
  dta <- .read_periods(corrected)
  .check_municipality_coverage(dta, date)

  out <- dta[valid_from_date <= date & valid_to_date > date]

  if (!is.null(county_number)) {
    county <- .normalize_county_number(county_number)
    out <- out[out$county_number == county]
  }

  out[, c("valid_from_date", "valid_to_date") := NULL]

  if (!isTRUE(include_notes) && "notes" %in% names(out)) {
    out[, notes := NULL]
  }

  setorder(out, municipality_number)
  out[]
}

#' Municipality changes between two years
#'
#' Returns municipality changes from SSB's change history, with sourced
#' corrections and additional historical transitions. By default, self-only
#' rows are kept only when the same code has a structural change on the same
#' effective date, or on a change recorded at the same year-only precision.
#' Years must fall within the bundled classification coverage.
#'
#' @param from_year Include changes from this year.
#' @param to_year Include changes through this year.
#' @param include_self_changes Logical. Include rows where `from == to` even
#' when no split or merge is involved.
#' @param corrected Logical. Apply sourced corrections and additions. Set
#' to `FALSE` to query the unmodified SSB Klass transitions and dates.
#' @return A data.table with source and destination codes and change dates.
#' Corrected rows include provenance and, where available, the original Klass
#' codes and date in `klass_from`, `klass_to` and `klass_date`. The
#' `date_precision` column distinguishes exactly dated changes, year-only
#' records with missing `effective_date`, and unreviewed Klass dates.
#' With `corrected = FALSE`, the original six classification columns are returned.
#' @examples
#' municipality_changes(1980, 2000)
#' @export
municipality_changes <- function(from_year,
                                 to_year,
                                 include_self_changes = FALSE,
                                 corrected = TRUE) {
  window <- .municipality_year_window(from_year, to_year, "calendar")
  periods <- .read_periods(corrected = FALSE)
  .check_municipality_coverage(periods, window$start)
  .check_municipality_coverage(periods, window$end)
  .select_municipality_changes(window, include_self_changes, corrected)
}

#' Print changes in municipality structure in Norway
#'
#' @inheritParams municipality_changes
#' @return A data.table listing municipality changes.
#' @examples
#' print_changes(1980, 2000)
#' @export
print_changes <- function(from_year, to_year, include_self_changes = FALSE, corrected = TRUE) {
  print(municipality_changes(
    from_year = from_year,
    to_year = to_year,
    include_self_changes = include_self_changes,
    corrected = corrected
  ))
}

.reassigned_municipality_codes <- function() {
  raw <- .read_changes(corrected = FALSE)
  cross <- raw$from != raw$to
  outgoing <- data.table(
    code = raw$from[cross],
    date = raw$change_date[cross],
    old_name = tolower(trimws(raw$tidligere_kommunenavn[cross]))
  )
  incoming <- data.table(
    code = raw$to[cross],
    date = raw$change_date[cross],
    new_name = tolower(trimws(raw$ny_kommunenavn[cross]))
  )
  pairs <- merge(outgoing, incoming, by = c("code", "date"), allow.cartesian = TRUE)
  continuity <- paste(raw$from[!cross], raw$change_date[!cross])
  candidate <- paste(pairs$code, pairs$date)
  known <- !is.na(pairs$old_name) & nzchar(pairs$old_name) &
    !is.na(pairs$new_name) & nzchar(pairs$new_name)
  same_identity <- candidate[known & pairs$old_name == pairs$new_name]
  unique(candidate[known & !candidate %in% c(continuity, same_identity)])
}

.municipality_code_spells <- function(window) {
  periods <- .read_periods(corrected = FALSE)
  .check_municipality_coverage(periods, window$start)
  .check_municipality_coverage(periods, window$end)
  setorder(periods, municipality_number, valid_from_date)
  reassignment <- .reassigned_municipality_codes()
  reassigned <- paste(periods$municipality_number, periods$valid_from_date) %in% reassignment
  spells <- periods[, {
    starts <- c(TRUE, utils::head(valid_to_date, -1L) != utils::tail(valid_from_date, -1L))
    starts <- starts | reassigned[.I]
    ends <- c(utils::tail(starts, -1L), TRUE)
    list(valid_from = valid_from_date[starts], valid_to = valid_to_date[ends])
  }, by = municipality_number]

  spells[["vertex"]] <- sprintf("%04d_%s", spells$municipality_number, format(spells$valid_from, "%Y%m%d"))
  spells
}

.change_spell_vertices <- function(changes, spells) {
  by_number <- split(seq_len(nrow(spells)), spells$municipality_number)
  endpoint <- function(code, coordinate, fallback) {
    candidates <- by_number[[as.character(code)]]
    starts <- spells$valid_from[candidates]
    ends <- spells$valid_to[candidates]
    match <- candidates[which(starts <= coordinate & coordinate < ends)]
    if (length(match) == 0L) {
      match <- candidates[which(starts <= fallback & fallback < ends)]
    }
    if (length(match) == 0L) NA_character_ else spells$vertex[match[1L]]
  }

  effective_date <- as.Date(changes$effective_date)
  transition_date <- as.Date(changes$transition_date)
  year_anchor <- as.Date(sprintf("%04d-01-01", changes$effective_year))
  effective_date[is.na(effective_date)] <- year_anchor[is.na(effective_date)]
  transition_date[is.na(transition_date)] <- effective_date[is.na(transition_date)]

  from <- vapply(seq_len(nrow(changes)), function(i) {
    endpoint(changes$from[i], transition_date[i] - 1L, effective_date[i] - 1L)
  }, character(1))
  to <- vapply(seq_len(nrow(changes)), function(i) {
    endpoint(changes$to[i], transition_date[i], effective_date[i])
  }, character(1))

  unresolved <- is.na(from) | is.na(to)
  if (any(unresolved)) {
    descriptions <- paste(changes$from[unresolved], "->", changes$to[unresolved],
                          "at", effective_date[unresolved])
    stop("Cannot resolve code validity for municipality changes: ",
         paste(descriptions, collapse = "; "), call. = FALSE)
  }
  data.table(from = from, to = to)
}

.municipality_cluster_graph <- function(window, include_unchanged, include_self_changes,
                                        min_transfer_share, transfer_populations, missing_transfer) {
  spells <- .municipality_code_spells(window)
  changes <- .select_municipality_changes(window, include_self_changes)
  changes <- .filter_boundary_transfers(
    changes, min_transfer_share, transfer_populations, missing_transfer
  )
  edges <- .change_spell_vertices(changes, spells)

  selected <- spells$vertex %in% c(edges$from, edges$to)
  if (isTRUE(include_unchanged)) {
    selected <- selected | (spells$valid_from <= window$end & spells$valid_to > window$start)
  }
  vertices <- spells[which(selected)]
  reused <- duplicated(spells$municipality_number) | duplicated(spells$municipality_number, fromLast = TRUE)
  label <- sprintf("%04d", spells$municipality_number)
  label[reused] <- sprintf("%s (%s)", label[reused], spells$valid_from[reused])
  vertices[["label"]] <- label[selected]
  graph <- igraph::graph_from_data_frame(
    edges,
    directed = FALSE,
    vertices = vertices[, c("vertex", "label"), with = FALSE]
  )

  membership <- unname(igraph::components(graph)$membership)
  anchor <- match(membership, membership)
  ids <- sprintf("cluster_%04d", vertices$municipality_number[anchor])
  reused_anchor <- reused[selected][anchor]
  ids[reused_anchor] <- paste0("cluster_", vertices$vertex[anchor[reused_anchor]])
  vertices[["cluster"]] <- ids
  list(graph = graph, vertices = vertices)
}

#' Municipality harmonisation clusters
#'
#' Returns connected components of recorded municipality changes. Each
#' validity period of a municipality code has its own identity. A code
#' reassigned to a different municipality begins a new period even if the
#' two periods meet on the same date.
#' The components reflect the recorded transitions. Unrecorded boundary
#' transfers may leave differences in the territory covered by a cluster.
#' The effective event date determines inclusion. Where a correction changes
#' that date, the classification transition can still determine which
#' validity period contains each endpoint.
#'
#' @param from_year Start year.
#' @param to_year End year.
#' @param include_unchanged Logical. Include singleton clusters for
#' municipalities active in the comparison interval.
#' @param include_self_changes Logical. Include self-only change rows.
#' @param interval `"snapshot"` uses January 1 snapshots and selects events
#' after the starting snapshot through the ending snapshot. Changes known only
#' to year precision are assigned to the end of that year for selection.
#' `"calendar"` includes events in both named calendar years and may include
#' predecessor codes that ceased on January 1 of the first year.
#' @param min_transfer_share Minimum population share for retaining a recorded
#' boundary transfer, from 0 to 1. The share is the number of residents
#' transferred divided by the smaller of the two municipalities' pre-transfer
#' populations. Transfers exactly at the threshold are retained. The default
#' of 0 keeps all transfers. Use `Inf` to drop all tagged boundary transfers.
#' Changes with unknown types, including unclassified KLASS rows, are retained.
#' @param transfer_populations Optional data frame of pre-transfer population
#' totals with columns `correction_id`, `from_population`, and
#' `to_population`. Use the populations of the two municipalities on their
#' boundaries immediately before the transfer. Rows supplied by
#' `correction_id` override the corresponding packaged population totals.
#' @param missing_transfer How to handle tagged transfers with missing
#' population data when a positive finite threshold is used. Use `"error"`
#' (the default), `"include"` to keep them, or `"exclude"` to drop them.
#' The include and exclude options warn when applied.
#' @return A data.table with municipality numbers, cluster ids, and half-open
#' code validity periods `[valid_from, valid_to)`. A reused number may appear in
#' multiple rows. Cluster ids are anchored to the lowest code and earliest
#' validity start in each component. They are shared across calls with the same
#' changes and are meaningful within a comparison.
#' @examples
#' municipality_clusters(1980, 2000)
#' municipality_clusters(2024, 2026, include_unchanged = TRUE)
#' @export
municipality_clusters <- function(from_year,
                                  to_year,
                                  include_unchanged = FALSE,
                                  include_self_changes = FALSE,
                                  interval = c("snapshot", "calendar"),
                                  min_transfer_share = 0,
                                  transfer_populations = NULL,
                                  missing_transfer = "error") {
  window <- .municipality_year_window(from_year, to_year, match.arg(interval))
  vertices <- .municipality_cluster_graph(
    window, include_unchanged, include_self_changes,
    min_transfer_share, transfer_populations, missing_transfer
  )$vertices
  out <- vertices[, c("municipality_number", "cluster", "valid_from", "valid_to"), with = FALSE]
  setorder(out, cluster, municipality_number, valid_from)
  out[]
}

#' Print clusters of municipalities in Norway
#'
#' @inheritParams municipality_clusters
#' @return A data.table listing municipality numbers with corresponding cluster ids.
#' @examples
#' print_clusters(1980, 2000)
#' @export
print_clusters <- function(from_year,
                           to_year,
                           include_unchanged = FALSE,
                           include_self_changes = FALSE,
                           interval = c("snapshot", "calendar"),
                           min_transfer_share = 0,
                           transfer_populations = NULL,
                           missing_transfer = "error") {
  print(municipality_clusters(
    from_year = from_year,
    to_year = to_year,
    include_unchanged = include_unchanged,
    include_self_changes = include_self_changes,
    interval = match.arg(interval),
    min_transfer_share = min_transfer_share,
    transfer_populations = transfer_populations,
    missing_transfer = missing_transfer
  ))
}

#' Graph clusters of municipality changes in Norway
#'
#' @inheritParams municipality_clusters
#' @return A plot illustrating clusters for the defined period.
#' @examples
#' graph_clusters(1980, 2000)
#' @export
graph_clusters <- function(from_year,
                           to_year,
                           include_self_changes = FALSE,
                           interval = c("snapshot", "calendar"),
                           include_unchanged = FALSE,
                           min_transfer_share = 0,
                           transfer_populations = NULL,
                           missing_transfer = "error") {
  window <- .municipality_year_window(from_year, to_year, match.arg(interval))
  graph <- .municipality_cluster_graph(
    window, include_unchanged, include_self_changes,
    min_transfer_share, transfer_populations, missing_transfer
  )$graph

  if (igraph::vcount(graph) == 0L) {
    graphics::plot.new()
    graphics::title(main = paste0("No municipality structure changes between ", from_year, " and ", to_year))
    return(invisible(NULL))
  }

  plot(graph, main = paste0("Municipality structure changes between ", from_year, " and ", to_year))
}

#' Count municipality harmonisation clusters
#'
#' @inheritParams municipality_clusters
#' @return The number of clusters in the defined period.
#' @examples
#' count_clusters(1980, 2000)
#' @export
count_clusters <- function(from_year,
                           to_year,
                           include_unchanged = FALSE,
                           include_self_changes = FALSE,
                           interval = c("snapshot", "calendar"),
                           min_transfer_share = 0,
                           transfer_populations = NULL,
                           missing_transfer = "error") {
  clusters <- municipality_clusters(
    from_year = from_year,
    to_year = to_year,
    include_unchanged = include_unchanged,
    include_self_changes = include_self_changes,
    interval = match.arg(interval),
    min_transfer_share = min_transfer_share,
    transfer_populations = transfer_populations,
    missing_transfer = missing_transfer
  )
  uniqueN(clusters$cluster)
}

#' Harmonise municipality numbers to stable cluster ids
#'
#' Converts municipality numbers to harmonised cluster ids for a comparison
#' period. Changed municipalities share a cluster; unchanged municipalities get
#' singleton clusters when `include_unchanged = TRUE`.
#'
#' @param municipality_number A vector of whole municipality numbers or
#' digit strings such as `"0301"`.
#' @param observation_date Optional Date or ISO date string for each number.
#' A single date is recycled. Dates must fall within the selected comparison,
#' including its start and end. If omitted, a number must resolve to a single
#' cluster across its selected code validity periods.
#' @inheritParams municipality_clusters
#' @return A character vector of cluster ids aligned to `municipality_number`.
#' Invalid numbers, ambiguous codes, dates outside the comparison, and codes
#' with no matching validity period return `NA`.
#' @examples
#' harmonize_municipality_numbers(c(102, 105, "0301"), 1980, 2000)
#' @export
harmonize_municipality_numbers <- function(municipality_number,
                                           from_year,
                                           to_year,
                                           include_unchanged = TRUE,
                                           include_self_changes = FALSE,
                                           interval = c("snapshot", "calendar"),
                                           observation_date = NULL,
                                           min_transfer_share = 0,
                                           transfer_populations = NULL,
                                           missing_transfer = "error") {
  numbers <- .as_municipality_number(municipality_number)
  window <- .municipality_year_window(from_year, to_year, match.arg(interval))
  clusters <- .municipality_cluster_graph(
    window, include_unchanged, include_self_changes,
    min_transfer_share, transfer_populations, missing_transfer
  )$vertices
  .resolve_codes(numbers, clusters, window, observation_date)$cluster
}

.resolve_codes <- function(numbers, clusters, window, observation_date) {
  status <- rep("unmatched_code", length(numbers))
  known <- numbers %in% clusters$municipality_number
  status[is.na(numbers)] <- "invalid_code"
  if (is.null(observation_date)) {
    mapping <- unique(clusters[, c("municipality_number", "cluster"), with = FALSE])
    ambiguous <- duplicated(mapping$municipality_number) |
      duplicated(mapping$municipality_number, fromLast = TRUE)
    mapping <- mapping[!ambiguous]
    ids <- mapping$cluster[match(numbers, mapping$municipality_number)]
    status[known] <- "ambiguous_code"
    status[!is.na(ids)] <- "matched"
    return(list(cluster = ids, status = status))
  }

  if (!length(observation_date) %in% c(1L, length(numbers))) {
    stop("`observation_date` must have length one or match `municipality_number`.", call. = FALSE)
  }
  if (is.character(observation_date)) {
    valid_format <- !is.na(observation_date) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", observation_date)
    observation_date[!valid_format] <- NA_character_
    observation_date <- as.Date(observation_date, format = "%Y-%m-%d")
  } else if (!inherits(observation_date, "Date")) {
    stop("`observation_date` must be a Date or ISO date string.", call. = FALSE)
  }
  observation_date <- rep_len(observation_date, length(numbers))
  outside <- which(observation_date < window$start | observation_date > window$end)
  status[known] <- "inactive_code"
  status[is.na(observation_date)] <- "invalid_date"
  status[outside] <- "outside_window"
  status[is.na(numbers)] <- "invalid_code"
  observation_date[outside] <- NA
  date_matches <- data.table(number = numbers, date = observation_date)
  ids <- clusters[date_matches, on = c("municipality_number==number", "valid_from<=date", "valid_to>date"),
                  cluster]
  status[!is.na(ids)] <- "matched"
  list(cluster = ids, status = status)
}
