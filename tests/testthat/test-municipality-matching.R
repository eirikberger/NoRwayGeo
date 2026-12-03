test_that("match_municipality uses present-day SSB codes", {
  nittedal <- match_municipality("Nittedal", year = 2026, county_number = 32)
  indre_ostfold <- match_municipality("Indre Ostfold", year = 2026)

  expect_equal(nittedal$municipality_number, 3232)
  expect_equal(nittedal$name, "Nittedal")
  expect_length(nittedal$name, 1)
  expect_equal(indre_ostfold$municipality_number, 3118)
})

test_that("match_municipality still handles historical aliases", {
  oppegaard <- match_municipality("Oppegaard", year = 1950, county_number = 2)

  expect_equal(oppegaard$municipality_number, 217)
  expect_equal(oppegaard$name, "Oppegaard")
})

test_that("add_municipality_numbers works with quoted and unquoted columns", {
  dta <- data.frame(
    name = c("Oppegaard", "Nittedal"),
    year = c(1950, 2026)
  )

  unquoted <- add_municipality_numbers(dta, name, year)
  quoted <- add_municipality_numbers(dta, "name", "year")

  expect_equal(unquoted$municipality_number, c(217L, 3232L))
  expect_equal(quoted$municipality_number, c(217L, 3232L))
})

test_that("county constraints are applied before ranking and legacy positions work", {
  expect_identical(match_municipality("Nittedal", 2026, 32, 0.1)$municipality_number, 3232L)
  expect_message(outside <- match_municipality("Nittedal", 2026, 31, max_distance = 0))
  expect_identical(outside$municipality_number, NA_integer_)
  expect_message(empty <- match_municipality("Nittedal", 2026, 99))
  expect_identical(empty$municipality_number, NA_integer_)
  expect_identical(match_municipality("Nittedal", date = "2026-01-01")$municipality_number, 3232L)
})

test_that("a unique official exact match takes precedence over aliases", {
  expect_identical(match_municipality("Vik", year = 2026)$municipality_number, 4639L)
  expect_identical(match_municipality("Sogndal", year = 2026)$municipality_number, 4640L)
  expect_message(ambiguous <- match_municipality("Hamar"), "Exact match is ambiguous")
  expect_identical(ambiguous$municipality_number, NA_integer_)
})

test_that("alternate spelling does not silently resolve distinct identities", {
  expect_message(ambiguous <- match_municipality("Aas", 1950, max_distance = 0), "Exact match is ambiguous")
  expect_identical(ambiguous$municipality_number, NA_integer_)
  expect_identical(match_municipality("Ås", 1950, max_distance = 0)$municipality_number, 214L)
  expect_identical(match_municipality("Aas", 1950, 2, max_distance = 0)$municipality_number, 214L)
})

test_that("dated matches only consider codes with an active official period", {
  expect_message(result <- match_municipality("Tønsberg", year = 1835, max_distance = 0))
  expect_identical(result$municipality_number, NA_integer_)
})

test_that("dated aliases respect spelling and municipality identity boundaries", {
  expect_identical(match_municipality("Fron", year = 1970, max_distance = 0)$municipality_number, 518L)
  expect_message(expired <- match_municipality("Fron", year = 1980, max_distance = 0))
  expect_identical(expired$municipality_number, NA_integer_)
  expect_identical(match_municipality("Oppegaard", 1950, max_distance = 0)$municipality_number, 217L)
  expect_identical(
    match_municipality("Østre Moeland", date = "1961-12-31", max_distance = 0)$municipality_number,
    918L
  )
  expect_message(expired <- match_municipality("Østre Moeland", date = "1962-01-01", max_distance = 0))
  expect_identical(expired$municipality_number, NA_integer_)
})

test_that("fuzzy matches use the Jaro-Winkler prefix adjustment", {
  matched <- match_municipality("Nittedl", 2026, 32, max_distance = 0.03)
  expect_identical(matched$municipality_number, 3232L)
  expect_equal(matched$string_distance, stringdist::stringdist("nittedal", "nittedl", method = "jw", p = 0.1))
})

test_that("batch matching preserves rows, source columns and missing values", {
  dta <- data.table::data.table(
    name = c("Nittedal", NA, "Oppegaard", "Nittedal", "Nittedal", "Nittedal"),
    year = factor(c(2026, 2026, 1950, NA, 2026, 2026)),
    county = factor(c(32, 32, 2, 32, NA, 32)),
    .row_id = letters[1:6],
    municipality_number = 1:6
  )
  result <- add_municipality_numbers(dta, name, year, county)
  expect_identical(result$.row_id, dta$.row_id)
  expect_identical(result$municipality_number, dta$municipality_number)
  expect_identical(result$municipality_number.1, c(3232L, NA_integer_, 217L, NA_integer_, NA_integer_, 3232L))
  expect_identical(names(dta), c("name", "year", "county", ".row_id", "municipality_number"))

  empty <- add_municipality_numbers(dta[FALSE], name, year, county)
  expect_identical(empty$municipality_number.1, integer())
  expect_identical(empty$matched_name, character())
  expect_identical(empty$string_distance, numeric())
})
