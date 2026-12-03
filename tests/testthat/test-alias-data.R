test_that("generated aliases have unique rows and valid identity periods", {
  aliases <- data.table::fread(system.file(
    "extdata", "municipality_names.csv", package = "NoRwayGeo"
  ))
  expect_gt(nrow(aliases), 0L)
  expect_false(anyDuplicated(aliases) > 0L)
  expect_true(all(aliases$alias_valid_from < aliases$alias_valid_to))
  expect_false(anyNA(aliases[, c("municipality_number", "historiske_navn",
                                 "alias_valid_from", "alias_valid_to")]))

  periods <- municipality_code_periods()
  expect_true(all(aliases$identity_valid_from <= aliases$alias_valid_from))
  expect_true(all(aliases$identity_valid_to >= aliases$alias_valid_to))
  ranges <- unique(aliases[, c("municipality_number", "identity_valid_from", "identity_valid_to")])
  from_periods <- unique(data.frame(
    municipality_number = periods$municipality_number,
    identity_valid_from = as.character(periods$valid_from)
  ))
  to_periods <- unique(data.frame(
    municipality_number = periods$municipality_number,
    identity_valid_to = as.character(periods$valid_to)
  ))
  ranges$identity_valid_from <- as.character(ranges$identity_valid_from)
  ranges$identity_valid_to <- as.character(ranges$identity_valid_to)
  expect_equal(nrow(merge(ranges, from_periods)), nrow(ranges))
  expect_equal(nrow(merge(ranges, to_periods)), nrow(ranges))
})

test_that("plain workbook aliases and historical spellings match exactly", {
  expected <- list(
    list(alias = "Thune", year = 1950, county = 1, code = 130L),
    list(alias = "Vosse", year = 1980, county = 12, code = 1235L),
    list(alias = "Blakjer", year = 1930, county = 2, code = 225L),
    list(alias = "Oppegaard", year = 1950, county = 2, code = 217L)
  )
  for (item in expected) {
    actual <- match_municipality(item$alias, year = item$year, county_number = item$county)
    expect_equal(actual$municipality_number, item$code)
    expect_equal(actual$string_distance, 0)
  }
})

test_that("predecessor aliases follow their identity through recoding only", {
  aliases <- data.table::fread(system.file(
    "extdata", "municipality_names.csv", package = "NoRwayGeo"
  ))
  austre_moland <- aliases[historiske_navn == "Østre Moeland"]
  expect_equal(austre_moland$municipality_number, 918L)
  expect_equal(as.character(austre_moland$alias_valid_to), "1962-01-01")
  expect_equal(match_municipality("Østre Moeland", year = 1961)$municipality_number, 918L)
  expect_true(is.na(suppressMessages(
    match_municipality("Østre Moeland", year = 1962, max_distance = 0)
  )$municipality_number))

  expect_equal(match_municipality("Sandness", date = "1947-12-31")$municipality_number, 1265L)
  expect_equal(match_municipality("Sandness", date = "1948-01-01")$municipality_number, 1266L)
  expect_equal(match_municipality("Feðjar", date = "1948-01-01")$municipality_number, 1265L)

  svolvaer <- aliases[historiske_navn == "Svǫlver" & municipality_number == 1806L]
  expect_equal(svolvaer$navn, "Svolvær")
  expect_equal(as.character(svolvaer$alias_valid_to), "1964-01-01")
  expect_false(any(aliases$navn == "Narvik" & aliases$historiske_navn == "Svǫlver"))
  expect_true(all(aliases[municipality_number == 102L]$year_created == 1839L))
})


test_that("explicit spelling bounds do not extend to the full identity interval", {
  aliases <- data.table::fread(system.file(
    "extdata", "municipality_names.csv", package = "NoRwayGeo"
  ))
  frogn <- aliases[historiske_navn == "Fron" & municipality_number == 215L]
  expect_equal(as.character(frogn$alias_valid_to), "1885-01-01")
  expect_equal(as.character(frogn$identity_valid_to), "2020-01-01")
  expect_equal(match_municipality("Fron", year = 1880, county_number = 2)$municipality_number, 215L)
  expect_true(is.na(suppressMessages(match_municipality("Fron", year = 1980))$municipality_number))
})
