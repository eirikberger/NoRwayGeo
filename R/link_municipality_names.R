.normalize_municipality_name <- function(x) {
  x <- tolower(x)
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
                                          county_number = NULL) {
  lookup_date <- NULL
  lookup_year <- year

  if (!is.null(year) || !is.null(date)) {
    lookup_date <- .normalize_municipality_date(year = year, date = date)
    lookup_year <- as.integer(format(lookup_date, "%Y"))
    official <- municipality_codes(date = lookup_date, include_notes = FALSE)
  } else {
    official <- municipality_code_periods(include_notes = FALSE)
  }

  if (!is.null(county_number)) {
    official <- official[county_number == as.integer(county_number)]
  }

  candidates <- rbindlist(
    list(
      official[
        !is.na(municipality_name) & municipality_name != "",
        list(
          municipality_number,
          candidate_name = municipality_name,
          source = "ssb_name"
        )
      ],
      official[
        !is.na(official_name) &
          official_name != "" &
          official_name != municipality_name,
        list(
          municipality_number,
          candidate_name = official_name,
          source = "ssb_official_name"
        )
      ]
    ),
    fill = TRUE
  )

  aliases <- .read_aliases()
  aliases <- aliases[!is.na(historiske_navn) & historiske_navn != ""]

  if (!is.null(lookup_year)) {
    aliases <- aliases[year_created <= lookup_year & year_stopped >= lookup_year]
  }
  if (!is.null(lookup_date) && nrow(official) > 0L) {
    aliases <- aliases[municipality_number %in% official$municipality_number]
  }
  if (!is.null(county_number)) {
    aliases <- aliases[county_number == as.integer(county_number)]
  }

  candidates <- rbind(
    candidates,
    aliases[
      ,
      list(
        municipality_number,
        candidate_name = historiske_navn,
        source = "historical_alias"
      )
    ],
    fill = TRUE
  )

  candidates <- candidates[!is.na(candidate_name) & candidate_name != ""]
  unique(candidates)
}

#' Match a municipality name to an official municipality number
#'
#' Matches a municipality name to a municipality number using official SSB
#' municipality-code periods and the bundled historical alias table. If `year`
#' or `date` is supplied, candidates are restricted to municipality numbers
#' active at that time before fuzzy matching is attempted.
#'
#' @param name The municipality name to match.
#' @param year Optional year. The lookup uses January 1 in that year.
#' @param date Optional date coercible with `as.Date()`. Use either `year` or
#' `date`, not both.
#' @param county_number Optional county number.
#' @param threshold Minimum distance gap between the best and second-best
#' fuzzy match. If the gap is smaller, the match is treated as ambiguous.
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
                               date = NULL,
                               county_number = NULL,
                               threshold = 0.1,
                               max_distance = 0.25) {
  if (length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single non-empty municipality name.", call. = FALSE)
  }

  query <- .normalize_municipality_name(name)
  candidates <- .candidate_municipality_names(
    year = year,
    date = date,
    county_number = county_number
  )

  if (nrow(candidates) == 0L) {
    return(.no_municipality_match(query, "No municipality candidates found"))
  }

  candidates[, candidate_name_normalized := .normalize_municipality_name(candidate_name)]
  candidates <- candidates[candidate_name_normalized != ""]

  if (nrow(candidates) == 0L) {
    return(.no_municipality_match(query, "No municipality candidates found"))
  }

  candidates[
    ,
    dist := stringdist::stringdist(candidate_name_normalized, query, method = "jw")
  ]

  result <- candidates[
    order(dist, municipality_number, candidate_name),
    list(
      municipality_number,
      dist,
      candidate_name,
      source
    )
  ]
  result <- unique(result, by = "municipality_number")

  exact <- result[dist == 0]
  if (nrow(exact) == 1L) {
    return(list(
      municipality_number = exact$municipality_number[1],
      municipality_name = exact$municipality_number[1],
      string_distance = exact$dist[1],
      name = exact$candidate_name[1]
    ))
  }
  if (nrow(exact) > 1L) {
    return(.no_municipality_match(query, "Exact match is ambiguous"))
  }

  if (nrow(result) == 0L || result$dist[1] > max_distance) {
    return(.no_municipality_match(query, "No municipality found"))
  }

  if (nrow(result) > 1L && (result$dist[2] - result$dist[1]) < threshold) {
    return(.no_municipality_match(query, "The second best match is too close to the best match"))
  }

  list(
    municipality_number = result$municipality_number[1],
    municipality_name = result$municipality_number[1],
    string_distance = result$dist[1],
    name = result$candidate_name[1]
  )
}

#' Add municipality numbers to a data frame
#'
#' Vectorised wrapper around [match_municipality()] for linking a table of
#' municipality names to municipality numbers.
#'
#' @param data A data.frame or data.table.
#' @param name_col Column containing municipality names. Can be quoted or
#' unquoted.
#' @param year_col Optional column containing years. Can be quoted or unquoted.
#' @param county_col Optional column containing county numbers. Can be quoted
#' or unquoted.
#' @inheritParams match_municipality
#' @return A data.table with `municipality_number`, `matched_name`, and
#' `string_distance` columns added.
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

  dta[, .row_id := seq_len(.N)]
  matches <- lapply(seq_len(nrow(dta)), function(i) {
    match_municipality(
      name = dta[[name_col]][i],
      year = if (is.null(year_col)) NULL else dta[[year_col]][i],
      county_number = if (is.null(county_col)) NULL else dta[[county_col]][i],
      threshold = threshold,
      max_distance = max_distance
    )
  })

  match_table <- rbindlist(lapply(seq_along(matches), function(i) {
    data.table(
      .row_id = i,
      municipality_number = matches[[i]]$municipality_number,
      matched_name = matches[[i]]$name,
      string_distance = matches[[i]]$string_distance
    )
  }))

  out <- merge(dta, match_table, by = ".row_id", all.x = TRUE, sort = FALSE)
  setorder(out, .row_id)
  out[, .row_id := NULL]
  out[]
}
