test_that("verified corrections retain provenance and distinguish source dates", {
  raw <- NoRwayGeo:::.read_changes(corrected = FALSE)
  corrected <- NoRwayGeo:::.read_changes()
  predecessors <- c(1646L, 1647L, 1649L)

  expect_equal(raw[year == 1964L & from %in% predecessors]$to, rep(1640L, 3L))
  midtre <- corrected[year == 1964L & from %in% predecessors]
  expect_equal(midtre$to, rep(1648L, 3L))
  expect_equal(midtre$klass_to, rep(1640L, 3L))
  expect_true(all(grepl("#page=67$", midtre$source_url)))

  jeloy <- corrected[from == 194L & to == 104L & change_type == "merger"]
  expect_equal(jeloy$effective_date, "1943-07-01")
  expect_equal(jeloy$effective_year, 1943L)
  expect_equal(jeloy$transition_date, "1944-01-01")

  vang <- corrected[from == 414L & to == 401L & year == 1946L]
  expect_equal(vang$date_precision, "year")
  expect_true(is.na(vang$effective_date))
  expect_true(is.na(vang$transition_date))
  expect_equal(vang$residents_at_transfer, 4087L)

  risor <- corrected[from == 4201L & to == 4213L]
  expect_equal(risor$effective_date, "2025-01-01")
  expect_true(is.na(risor$klass_date))
  expect_identical(corrected, NoRwayGeo:::.read_changes())
})

test_that("adopted changes are represented once and ambiguous anchors fail", {
  manifest <- NoRwayGeo:::.read_change_corrections()
  manifest <- manifest[correction_id == "1964-01-01-1646-1648"]
  raw <- NoRwayGeo:::.read_changes(corrected = FALSE)
  raw <- raw[from == 1646L & year == 1964L]
  adopted <- data.table::copy(raw)
  adopted[, `:=`(to = 1648L, ny_kommunenavn = "Midtre Gauldal")]

  for (upstream in list(adopted, data.table::rbindlist(list(raw, adopted, adopted)))) {
    result <- NoRwayGeo:::.apply_change_corrections(upstream, manifest)
    expect_equal(nrow(result), 1L)
    expect_equal(result$to, 1648L)
    expect_equal(result$klass_to, 1648L)
    expect_equal(result$source_url, manifest$source_url)
  }

  unexpected <- data.table::copy(raw)
  unexpected[, to := 1649L]
  expect_error(
    NoRwayGeo:::.apply_change_corrections(unexpected, manifest),
    "KLASS change correction needs review: 1964-01-01-1646-1648"
  )

  invalid <- data.table::copy(manifest)
  invalid[, effective_date := "1964-02-30"]
  expect_error(NoRwayGeo:::.validate_change_corrections(invalid), "Invalid change correction")
  expect_error(
    NoRwayGeo:::.validate_change_corrections(data.table::rbindlist(list(manifest, manifest))),
    "Invalid change correction"
  )
})

test_that("a corrected destination can be adopted on the original KLASS date", {
  manifest <- NoRwayGeo:::.read_change_corrections()
  manifest <- manifest[correction_id == "1964-01-01-1646-1648"]
  manifest[, `:=`(effective_year = 1963L, effective_date = "1963-07-01")]

  raw <- NoRwayGeo:::.read_changes(corrected = FALSE)
  raw <- raw[from == 1646L & year == 1964L]
  raw[, `:=`(to = 1648L, ny_kommunenavn = "Midtre Gauldal")]

  result <- NoRwayGeo:::.apply_change_corrections(raw, manifest)
  expect_equal(nrow(result), 1L)
  expect_equal(result$effective_date, "1963-07-01")
  expect_equal(result$klass_date, "1964-01-01")
  expect_s3_class(result$change_date, "IDate")
  expect_s3_class(municipality_changes(2027L, 2027L)$change_date, "IDate")
  expect_s3_class(municipality_changes(2027L, 2027L, corrected = FALSE)$change_date, "IDate")

  permit <- municipality_changes(2027L, 2027L)[from == 3209L & to == 3240L]
  expect_equal(permit$effective_date, "2027-01-01")
  expect_equal(permit$residents_at_transfer, 12L)
})

test_that("historical panel clusters respect documented transfers and the corrected merger", {
  # Independently tabulated in SSB Reports 99/13, pp. 12, 14, 18, 25, 52 and 67.
  groups <- municipality_clusters(1935, 1965, include_unchanged = TRUE)
  lookup <- function(numbers) groups$cluster[match(numbers, groups$municipality_number)]
  origins <- c(136, 229, 414, 626, 1249, 1646, 1647, 1649)
  destinations <- c(104, 227, 401, 602, 1301, 1648, 1648, 1648)

  expect_false(anyNA(lookup(c(origins, destinations))))
  expect_identical(lookup(origins), lookup(destinations))
  expect_false(lookup(1648) == lookup(1640))
})
