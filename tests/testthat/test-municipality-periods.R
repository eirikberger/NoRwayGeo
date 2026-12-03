test_that("municipality codes respect published coverage and county filters", {
  expect_error(municipality_codes(year = 1837), "outside the bundled")
  expect_error(municipality_codes(year = 2028), "outside the bundled")
  expect_equal(nrow(municipality_codes(date = "2027-12-31")), 357L)
  expect_equal(
    municipality_codes(year = factor("2027"))[municipality_number %in% c(5534, 5601)]$official_name,
    c("Karlsøy - Gálsá", "Alta - Áltá - Alattio")
  )
  expect_equal(municipality_codes(2026, county_number = "03")$municipality_code, "0301")
  expect_error(municipality_codes(2026, county_number = c(3, 32)), "county_number")
  expect_error(municipality_codes(2026.5), "four-digit year")
  expect_error(municipality_codes(date = "2026-02-30"), "valid Date")
})

test_that("documented Trondheim names follow the legal dates", {
  city <- function(date, corrected = TRUE) {
    municipality_codes(date = date, corrected = corrected)[municipality_code == "1601"]
  }

  expect_identical(city("1929-12-31")$official_name, "Trondhjem")
  expect_identical(city("1930-01-01")$official_name, "Nidaros")
  expect_identical(city("1931-03-05")$official_name, "Nidaros")
  expect_identical(city("1931-03-06")$official_name, "Trondheim")
  expect_identical(city("1963-12-31")$official_name, "Trondheim")
  expect_identical(city("1964-01-01")$official_name, "Trondheim")
  expect_identical(city("1930-01-01")$ssb_name, "Trondhjem")
  expect_true(startsWith(city("1930-01-01")$name_source, "https://"))
  expect_identical(city("1931-03-06", corrected = FALSE)$official_name, "Trondhjem")

  name_periods <- municipality_code_periods()
  expect_equal(
    name_periods[municipality_code == "1601" & valid_from == "1931-03-06"]$official_name,
    "Trondheim"
  )
  expect_identical(anyDuplicated(name_periods, by = c("municipality_code", "valid_from")), 0L)
})

test_that("period name overrides validate dates, coverage and original labels", {
  overrides <- data.table::data.table(
    municipality_number = 1601L,
    valid_from = as.Date("1930-01-01"),
    valid_to = as.Date("1931-03-06"),
    ssb_name = "Trondhjem",
    official_name = "Nidaros",
    name_source = "https://snl.no/Nidaros"
  )
  periods <- municipality_code_periods(corrected = FALSE)
  expect_error(.validate_period_name_overrides(overrides, periods), NA)
  adopted <- data.table::copy(periods)
  adopted[municipality_number == 1601L & valid_from == as.Date("1930-01-01"),
          ssb_name := "Nidaros"]
  expect_error(.validate_period_name_overrides(overrides, adopted), NA)

  bad <- data.table::copy(overrides)
  bad[, valid_to := as.Date("1929-12-31")]
  expect_error(.validate_period_name_overrides(bad, periods), "Invalid")
  expect_error(.validate_period_name_overrides(rbind(overrides, overrides), periods), "Overlapping")
  bad <- data.table::copy(overrides)
  bad[, valid_from := as.Date("1837-12-31")]
  expect_error(.validate_period_name_overrides(bad, periods), "outside Klass coverage")
  bad <- data.table::copy(overrides)
  bad[, ssb_name := "An unexpected label"]
  expect_error(.validate_period_name_overrides(bad, periods), "Unexpected Klass name")
  expect_error(.validate_period_name_overrides(overrides[, -"name_source"], periods), "Invalid")
})
