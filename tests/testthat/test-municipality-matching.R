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
