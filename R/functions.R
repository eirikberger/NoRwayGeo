.extdata_path <- function(file) {
  path <- system.file("extdata", file, package = "NoRwayGeo")
  if (!nzchar(path)) {
    stop("Could not find package data file: ", file, call. = FALSE)
  }
  path
}

.read_changes <- function() {
  dta <- fread(.extdata_path("historical_municipalities.csv"))
  if (!"change_date" %in% names(dta)) {
    dta[, change_date := NA_character_]
  }
  if (!"ny_kommunenavn" %in% names(dta)) {
    dta[, ny_kommunenavn := NA_character_]
  }
  dta[]
}

.read_periods <- function() {
  dta <- as.data.table(readRDS(.extdata_path("municipality_periods.rds")))
  dta[, valid_from_date := as.Date(valid_from)]
  dta[, valid_to_date := as.Date(valid_to)]
  dta[]
}

.read_aliases <- function() {
  dta <- fread(.extdata_path("municipality_names.csv"))
  dta <- dta[!is.na(municipality_number)]
  dta[, municipality_number := as.integer(municipality_number)]
  dta[, county_number := floor(municipality_number / 100)]
  dta[]
}

.normalize_municipality_date <- function(year = NULL, date = NULL) {
  if (!is.null(year) && !is.null(date)) {
    stop("Use either `year` or `date`, not both.", call. = FALSE)
  }

  if (is.null(date)) {
    if (is.null(year)) {
      date <- Sys.Date()
    } else {
      if (length(year) != 1L || is.na(year)) {
        stop("`year` must be a single non-missing year.", call. = FALSE)
      }
      date <- as.Date(sprintf("%04d-01-01", as.integer(year)))
    }
  } else {
    if (length(date) != 1L || is.na(date)) {
      stop("`date` must be a single non-missing date.", call. = FALSE)
    }
    date <- as.Date(date)
  }

  if (is.na(date)) {
    stop("Could not parse `date`.", call. = FALSE)
  }
  date
}

.as_municipality_number <- function(x) {
  suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(x))))
}

.standardize_cluster_name <- function(cluster_id) {
  paste0("cluster_", formatC(cluster_id, width = 4, flag = "0"))
}

.filter_structural_changes <- function(dta, include_self_changes = FALSE) {
  if (include_self_changes || nrow(dta) == 0L) {
    return(dta)
  }

  non_self_codes <- unique(c(dta[from != to, from], dta[from != to, to]))
  dta[from %in% non_self_codes | to %in% non_self_codes]
}

#' Official SSB municipality code periods
#'
#' Returns the bundled municipality-code periods from SSB Klass classification
#' 131. The table includes all available versions from 1838 through the current
#' bundled version.
#'
#' @param include_notes Logical. Include SSB notes in the returned table.
#' @return A data.table with municipality numbers, names, county numbers, and
#' validity periods.
#' @examples
#' municipality_code_periods()
#' @export
municipality_code_periods <- function(include_notes = FALSE) {
  dta <- .read_periods()
  dta[, c("valid_from_date", "valid_to_date") := NULL]

  if (!isTRUE(include_notes) && "notes" %in% names(dta)) {
    dta[, notes := NULL]
  }

  dta[]
}

#' Official municipality codes at a year or date
#'
#' Returns the official SSB municipality codes active at a given year or date.
#' If neither `year` nor `date` is supplied, the current system date is used.
#'
#' @param year A single year. The lookup uses January 1 in that year.
#' @param date A single date coercible with `as.Date()`.
#' @param county_number Optional county number filter.
#' @param include_notes Logical. Include SSB notes in the returned table.
#' @return A data.table of active municipality codes.
#' @examples
#' municipality_codes(year = 2026)
#' municipality_codes(year = 2026, county_number = 32)
#' @export
municipality_codes <- function(year = NULL,
                               date = NULL,
                               county_number = NULL,
                               include_notes = FALSE) {
  date <- .normalize_municipality_date(year = year, date = date)
  dta <- .read_periods()

  out <- dta[valid_from_date <= date & valid_to_date > date]

  if (!is.null(county_number)) {
    out <- out[county_number == as.integer(county_number)]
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
#' Returns municipality changes from SSB's official change history. By default,
#' self-only rows are excluded because they normally represent name updates or
#' unchanged continuations rather than harmonisation-relevant structural links.
#'
#' @param from_year Include changes from this year.
#' @param to_year Include changes through this year.
#' @param include_self_changes Logical. Include rows where `from == to` even
#' when no split or merge is involved.
#' @return A data.table of municipality changes.
#' @examples
#' municipality_changes(1980, 2000)
#' @export
municipality_changes <- function(from_year,
                                 to_year,
                                 include_self_changes = FALSE) {
  if (to_year < from_year) {
    stop("`to_year` must be greater than or equal to `from_year`.", call. = FALSE)
  }

  dta <- .read_changes()
  dta <- dta[
    year >= as.integer(from_year) & year <= as.integer(to_year),
    list(
      from,
      to,
      year,
      change_date,
      tidligere_kommunenavn,
      ny_kommunenavn
    )
  ]
  dta <- dta[!is.na(from) & !is.na(to)]
  dta <- .filter_structural_changes(dta, include_self_changes = include_self_changes)
  setorder(dta, year, from, to)
  dta[]
}

#' Print changes in municipality structure in Norway
#'
#' @inheritParams municipality_changes
#' @return A data.table listing municipality changes.
#' @examples
#' print_changes(1980, 2000)
#' @export
print_changes <- function(from_year, to_year, include_self_changes = FALSE) {
  print(municipality_changes(
    from_year = from_year,
    to_year = to_year,
    include_self_changes = include_self_changes
  ))
}

#' Municipality harmonisation clusters
#'
#' Returns connected components of municipality changes between two years.
#' Municipalities in the same cluster should be treated as one harmonised unit
#' when comparing data across that period.
#'
#' @param from_year Start year.
#' @param to_year End year.
#' @param include_unchanged Logical. Include singleton clusters for
#' municipalities that did not change during the period.
#' @param include_self_changes Logical. Include self-only change rows.
#' @return A data.table with municipality numbers and cluster ids.
#' @examples
#' municipality_clusters(1980, 2000)
#' municipality_clusters(2024, 2026, include_unchanged = TRUE)
#' @export
municipality_clusters <- function(from_year,
                                  to_year,
                                  include_unchanged = FALSE,
                                  include_self_changes = FALSE) {
  d <- municipality_changes(
    from_year = from_year,
    to_year = to_year,
    include_self_changes = include_self_changes
  )

  if (nrow(d) == 0L) {
    clusters <- data.table(
      municipality_number = integer(),
      component = integer()
    )
  } else {
    edges <- d[, list(from = as.character(from), to = as.character(to))]
    g <- suppressWarnings(igraph::graph_from_data_frame(
      edges,
      directed = FALSE,
      vertices = NULL
    ))
    membership <- igraph::components(g)$membership
    clusters <- data.table(
      municipality_number = as.integer(names(membership)),
      component = as.integer(membership)
    )
  }

  if (isTRUE(include_unchanged)) {
    all_years <- seq.int(as.integer(from_year), as.integer(to_year))
    active_numbers <- unique(unlist(lapply(all_years, function(active_year) {
      municipality_codes(year = active_year)$municipality_number
    })))

    missing_numbers <- setdiff(active_numbers, clusters$municipality_number)
    if (length(missing_numbers) > 0L) {
      max_component <- if (nrow(clusters) == 0L) 0L else max(clusters$component)
      clusters <- rbind(
        clusters,
        data.table(
          municipality_number = missing_numbers,
          component = max_component + seq_along(missing_numbers)
        ),
        use.names = TRUE
      )
    }
  }

  if (nrow(clusters) == 0L) {
    return(data.table(municipality_number = integer(), cluster = character()))
  }

  cluster_index <- clusters[
    ,
    list(min_number = min(municipality_number, na.rm = TRUE)),
    by = component
  ][order(min_number)]
  cluster_index[, cluster := .standardize_cluster_name(seq_len(.N))]

  out <- merge(
    clusters,
    cluster_index[, list(component, cluster)],
    by = "component",
    all.x = TRUE,
    sort = FALSE
  )
  out[, component := NULL]
  setorder(out, cluster, municipality_number)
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
                           include_self_changes = FALSE) {
  print(municipality_clusters(
    from_year = from_year,
    to_year = to_year,
    include_unchanged = include_unchanged,
    include_self_changes = include_self_changes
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
                           include_self_changes = FALSE) {
  d <- municipality_changes(
    from_year = from_year,
    to_year = to_year,
    include_self_changes = include_self_changes
  )

  if (nrow(d) == 0L) {
    graphics::plot.new()
    graphics::title(main = paste0("No municipality structure changes between ", from_year, " and ", to_year))
    return(invisible(NULL))
  }

  g <- suppressWarnings(igraph::graph_from_data_frame(
    d[, list(from = as.character(from), to = as.character(to))],
    directed = FALSE,
    vertices = NULL
  ))
  plot(
    g,
    vertex.label = igraph::V(g)$name,
    main = paste0("Municipality structure changes between ", from_year, " and ", to_year)
  )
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
                           include_self_changes = FALSE) {
  clusters <- municipality_clusters(
    from_year = from_year,
    to_year = to_year,
    include_unchanged = include_unchanged,
    include_self_changes = include_self_changes
  )
  uniqueN(clusters$cluster)
}

#' Harmonise municipality numbers to stable cluster ids
#'
#' Converts municipality numbers to harmonised cluster ids for a comparison
#' period. Changed municipalities share a cluster; unchanged municipalities get
#' singleton clusters when `include_unchanged = TRUE`.
#'
#' @param municipality_number A vector of municipality numbers. Character
#' values such as `"0301"` are accepted.
#' @inheritParams municipality_clusters
#' @return A character vector of cluster ids aligned to `municipality_number`.
#' @examples
#' harmonize_municipality_numbers(c(102, 105, "0301"), 1980, 2000)
#' @export
harmonize_municipality_numbers <- function(municipality_number,
                                           from_year,
                                           to_year,
                                           include_unchanged = TRUE,
                                           include_self_changes = FALSE) {
  numbers <- .as_municipality_number(municipality_number)
  clusters <- municipality_clusters(
    from_year = from_year,
    to_year = to_year,
    include_unchanged = include_unchanged,
    include_self_changes = include_self_changes
  )
  cluster_map <- stats::setNames(clusters$cluster, clusters$municipality_number)
  unname(cluster_map[as.character(numbers)])
}
