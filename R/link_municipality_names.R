.normalize_municipality_name <- function(x) {
  x <- enc2utf8(tolower(as.character(x)))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  x <- gsub("[^a-z0-9 ]", " ", x, perl = TRUE)
  x <- gsub("\\s+", " ", x, perl = TRUE)
  trimws(x)
}

.no_municipality_match <- function(query, reason) {
  message(reason, ": ", query)
  list(
    municipality_number = NA_integer_,
    municipality_name = NA_integer_,
    string_distance = NA_real_,
    name = NA_character_
  )
}

.candidate_municipality_names <- function(year = NULL,
                                          date = NULL,
                                          county_number = NULL,
                                          periods = .read_periods(),
                                          aliases = .read_aliases()) {
  lookup_date <- NULL
  official <- periods

  if (!is.null(year) || !is.null(date)) {
    lookup_date <- .normalize_municipality_date(year = year, date = date)
    official <- official[valid_from_date <= lookup_date & valid_to_date > lookup_date]
  }

  if (!is.null(county_number)) {
    county <- .normalize_county_number(county_number)
    official <- official[official$county_number == county]
  }

  if (!is.null(lookup_date)) {
    if (all(c("alias_valid_from", "alias_valid_to") %in% names(aliases))) {
      active <- aliases$alias_valid_from <= lookup_date & aliases$alias_valid_to > lookup_date
    } else {
      lookup_year <- as.integer(format(lookup_date, "%Y"))
      active <- aliases$year_created <= lookup_year & aliases$year_stopped >= lookup_year
    }
    aliases <- aliases[active & municipality_number %in% official$municipality_number]
  }
  if (!is.null(county_number)) {
    aliases <- aliases[aliases$county_number == county]
  }

  candidates <- rbindlist(list(
    official[, list(municipality_number, candidate_name = municipality_name, source = "ssb_name")],
    official[
      official_name != municipality_name,
      list(municipality_number, candidate_name = official_name, source = "ssb_official_name")
    ],
    aliases[, list(municipality_number, candidate_name = historiske_navn, source = "historical_alias")]
  ))
  candidates <- unique(candidates[!is.na(candidate_name) & nzchar(candidate_name)])
  alternate_spellings <- candidates[
    source != "historical_alias" & grepl("[\u00e5\u00c5]", candidate_name),
    list(municipality_number, candidate_name, source = "orthographic_variant")
  ]
  alternate_spellings[, candidate_name := gsub("\u00e5", "aa", candidate_name, fixed = TRUE)]
  alternate_spellings[, candidate_name := gsub("\u00c5", "Aa", candidate_name, fixed = TRUE)]
  candidates <- rbindlist(list(candidates, alternate_spellings))
  candidates[, candidate_name_normalized := .normalize_municipality_name(candidate_name)]
  candidates <- candidates[nzchar(candidate_name_normalized)]
  setkey(candidates, candidate_name_normalized)
}

.match_municipality_query <- function(query, candidates, threshold, max_distance) {
  if (!nzchar(query) || nrow(candidates) == 0L) {
    return(.no_municipality_match(query, "No municipality candidates found"))
  }

  exact <- candidates[list(query), nomatch = NULL]
  if (nrow(exact)) {
    official <- exact[source %chin% c("ssb_name", "ssb_official_name")]
    if (nrow(official)) exact <- official
    if (uniqueN(exact$municipality_number) != 1L) {
      return(.no_municipality_match(query, "Exact match is ambiguous"))
    }
    best <- exact[order(source, candidate_name)][1L]
    distance <- 0
  } else {
    candidates <- candidates[source != "orthographic_variant"]
    distances <- stringdist::stringdist(candidates$candidate_name_normalized, query, method = "jw", p = 0.1)
    ranked <- order(distances, candidates$municipality_number, candidates$candidate_name)
    ranked <- ranked[!duplicated(candidates$municipality_number[ranked])]
    distance <- distances[ranked[1L]]
    if (distance > max_distance) {
      return(.no_municipality_match(query, "No municipality found"))
    }
    if (length(ranked) > 1L && distances[ranked[2L]] - distance < threshold) {
      return(.no_municipality_match(query, "The second best match is too close to the best match"))
    }
    best <- candidates[ranked[1L]]
  }

  list(
    municipality_number = best$municipality_number,
    municipality_name = best$municipality_number,
    string_distance = distance,
    name = best$candidate_name
  )
}

#' Match a municipality name to an official municipality number
#'
#' Matches a municipality name to a municipality number using official SSB
#' municipality-code periods and the bundled historical alias table. If `year`
#' or `date` is supplied, candidates are restricted to municipality numbers
#' active at that time. A unique exact official name takes precedence over
#' aliases. For exact matching, `aa` can also represent the letter å in an official name.
#' If the best exact matches identify multiple codes, the result is
#' ambiguous. Dates outside the bundled SSB coverage return a missing result.
#'
#' @param name The municipality name to match.
#' @param year Optional year. The lookup uses January 1 in that year.
#' @param county_number Optional county number.
#' @param threshold Minimum distance gap between the best and second-best
#' fuzzy match. If the gap is smaller, the match is treated as ambiguous.
#' @param date Optional Date, POSIXt value, or YYYY-MM-DD string. Supply at most
#' one of `year` and `date`.
#' @param max_distance Maximum accepted Jaro-Winkler distance for non-exact
#' matches.
#' @return A list with `municipality_number`, the legacy
#' `municipality_name` field containing the same number, `string_distance`,
#' and the matched candidate `name`.
#' @examples
#' match_municipality("Oppegaard", year = 1950, county_number = 2)
#' match_municipality("Nittedal", year = 2026, county_number = 32)
#' @export
#' @import data.table
match_municipality <- function(name,
                               year = NULL,
                               county_number = NULL,
                               threshold = 0.1,
                               date = NULL,
                               max_distance = 0.25) {
  if (length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single non-empty municipality name.", call. = FALSE)
  }

  query <- .normalize_municipality_name(name)
  candidates <- .candidate_municipality_names(year = year, date = date, county_number = county_number)
  .match_municipality_query(query, candidates, threshold, max_distance)
}

#' Add municipality numbers to a data frame
#'
#' Vectorised wrapper around [match_municipality()] for linking a table of
#' municipality names to municipality numbers. Rows with missing names or missing
#' values in supplied year or county columns receive missing match results.
#'
#' @param data A data.frame or data.table.
#' @param name_col Column containing municipality names. Can be quoted or
#' unquoted.
#' @param year_col Optional column containing years. Can be quoted or unquoted.
#' @param county_col Optional column containing county numbers. Can be quoted
#' or unquoted.
#' @inheritParams match_municipality
#' @return A data.table with `municipality_number`, `matched_name`, and
#' `string_distance` columns added. If a result name already exists, a numeric
#' suffix is added to the new column.
#' @examples
#' d <- data.table::data.table(name = c("Oppegaard", "Nittedal"), year = c(1950, 2026))
#' add_municipality_numbers(d, name, year)
#' @export
add_municipality_numbers <- function(data,
                                     name_col,
                                     year_col = NULL,
                                     county_col = NULL,
                                     threshold = 0.1,
                                     max_distance = 0.25) {
  name_expr <- substitute(name_col)
  year_expr <- substitute(year_col)
  county_expr <- substitute(county_col)

  name_col <- if (is.character(name_expr)) name_expr[1] else deparse(name_expr)
  year_col <- if (missing(year_col) || is.null(year_expr)) {
    NULL
  } else if (is.character(year_expr)) {
    year_expr[1]
  } else {
    deparse(year_expr)
  }
  county_col <- if (missing(county_col) || is.null(county_expr)) {
    NULL
  } else if (is.character(county_expr)) {
    county_expr[1]
  } else {
    deparse(county_expr)
  }

  dta <- copy(as.data.table(data))

  if (!name_col %in% names(dta)) {
    stop("Could not find `name_col` in `data`.", call. = FALSE)
  }
  if (!is.null(year_col) && !year_col %in% names(dta)) {
    stop("Could not find `year_col` in `data`.", call. = FALSE)
  }
  if (!is.null(county_col) && !county_col %in% names(dta)) {
    stop("Could not find `county_col` in `data`.", call. = FALSE)
  }

  output <- data.table(
    municipality_number = rep(NA_integer_, nrow(dta)),
    matched_name = rep(NA_character_, nrow(dta)),
    string_distance = rep(NA_real_, nrow(dta))
  )
  query <- .normalize_municipality_name(dta[[name_col]])
  eligible <- !is.na(query) & nzchar(query)
  if (!is.null(year_col)) eligible <- eligible & !is.na(dta[[year_col]])
  if (!is.null(county_col)) eligible <- eligible & !is.na(dta[[county_col]])

  eligible_rows <- which(eligible)
  if (length(eligible_rows)) {
    years <- if (is.null(year_col)) NA_character_ else as.character(dta[[year_col]][eligible_rows])
    counties <- if (is.null(county_col)) NA_character_ else as.character(dta[[county_col]][eligible_rows])
    keys <- data.table(
      year = rep_len(years, length(eligible_rows)),
      county_number = rep_len(counties, length(eligible_rows))
    )
    contexts <- keys[, list(rows = list(.I)), by = c("year", "county_number")]
    periods <- .read_periods()
    aliases <- .read_aliases()

    for (i in seq_len(nrow(contexts))) {
      rows <- eligible_rows[contexts$rows[[i]]]
      candidates <- .candidate_municipality_names(
        year = if (is.null(year_col)) NULL else contexts$year[i],
        county_number = if (is.null(county_col)) NULL else contexts$county_number[i],
        periods = periods,
        aliases = aliases
      )
      queries <- unique(query[rows])
      matches <- rbindlist(lapply(queries, .match_municipality_query,
                                  candidates = candidates, threshold = threshold, max_distance = max_distance))
      matches <- matches[match(query[rows], queries)]
      output[rows, `:=`(
        municipality_number = matches$municipality_number,
        matched_name = matches$name,
        string_distance = matches$string_distance
      )]
    }
  }

  output_names <- utils::tail(make.unique(c(names(dta), names(output))), ncol(output))
  set(dta, j = output_names, value = as.list(output))
  dta[]
}
