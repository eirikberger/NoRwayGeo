test_that("snapshot clusters exclude the starting snapshot's transitions", {
  expect_equal(count_clusters(2026, 2026), 0L)
  active_2026 <- municipality_codes(2026)
  snapshots <- municipality_clusters(2026, 2026, include_unchanged = TRUE)
  expect_equal(count_clusters(2026, 2026, include_unchanged = TRUE), nrow(active_2026))
  expect_setequal(snapshots$municipality_number, active_2026$municipality_number)

  calendar <- municipality_clusters(2026, 2026, interval = "calendar")
  expect_equal(
    uniqueN(calendar[municipality_number %in% c(3118L, 3207L, 3216L), cluster]),
    1L
  )
  active_2024 <- municipality_codes(2024)
  expect_setequal(
    municipality_clusters(2024, 2024, include_unchanged = TRUE)$municipality_number,
    active_2024$municipality_number
  )
})

test_that("reused codes resolve to the place active on the observation date", {
  numbers <- c(1806L, 1806L, 1806L, 1865L, 1805L)
  dates <- as.Date(c("1946-01-01", "2026-01-01", "1970-01-01", "2026-01-01", "1946-01-01"))
  ids <- harmonize_municipality_numbers(numbers, 1946, 2026, observation_date = dates)
  expect_false(anyNA(ids[c(1L, 2L, 4L, 5L)]))
  expect_identical(ids[1L], ids[4L])
  expect_identical(ids[2L], ids[5L])
  expect_false(ids[1L] == ids[2L])
  expect_true(is.na(ids[3L]))
  expect_true(is.na(harmonize_municipality_numbers(1806L, 1946, 2026)))

  spells <- municipality_clusters(1946, 2026)[municipality_number == 1806L]
  expect_equal(nrow(spells), 2L)
  expect_identical(spells$valid_from[match(ids[c(1L, 2L)], spells$cluster)],
                   as.Date(c("1919-01-01", "2020-01-01")))
})

test_that("cluster identifiers agree across APIs and unchanged options", {
  changed <- c(3118L, 3207L, 3216L)
  all_ids <- harmonize_municipality_numbers(changed, 2024, 2026)
  changed_ids <- harmonize_municipality_numbers(changed, 2024, 2026, include_unchanged = FALSE)
  expect_false(anyNA(all_ids))
  expect_identical(all_ids, changed_ids)
  expect_equal(uniqueN(all_ids), 1L)
})

test_that("invalid codes cannot silently map to real municipalities", {
  numbers <- c("0301", "-0301", "03-01", "x0301", "3.01", NA_character_)
  ids <- harmonize_municipality_numbers(numbers, 2024, 2026)
  expect_false(is.na(ids[1L]))
  expect_true(all(is.na(ids[-1L])))
  expect_true(is.na(harmonize_municipality_numbers(301.5, 2024, 2026)))
  expect_error(municipality_changes(2025.5, 2026), "single four-digit year")
})

test_that("self-change rows only follow a structural change in their own event", {
  changes <- data.table(
    from = c(101L, 101L, 101L, 102L),
    to = c(102L, 101L, 101L, 102L),
    effective_date = c("2024-01-01", "2024-01-01", "2025-01-01", "2024-01-01"),
    effective_year = c(2024L, 2024L, 2025L, 2024L)
  )
  filtered <- NoRwayGeo:::.filter_structural_changes(changes)
  expect_equal(nrow(filtered), 3L)
  expect_true(all(filtered$effective_year == 2024L))
})

test_that("code reassignment can occur without a gap in validity", {
  codes <- c(1265L, 1265L, 1266L, 1264L)
  dates <- as.Date(c("1947-01-01", "1948-01-01", "1948-01-01", "1947-01-01"))
  ids <- harmonize_municipality_numbers(codes, 1947, 1948, observation_date = dates)
  expect_false(anyNA(ids))
  expect_identical(ids[1L], ids[3L])
  expect_identical(ids[2L], ids[4L])
  expect_false(ids[1L] == ids[2L])

  periods <- municipality_clusters(1947, 1948)[municipality_number == 1265L]
  expect_equal(nrow(periods), 2L)
  expect_equal(max(periods$valid_from), min(periods$valid_to))
})

test_that("dated observations are constrained to the selected comparison", {
  dates <- c("2025-12-31", "2026-01-01", "2026-01-02")
  snapshots <- harmonize_municipality_numbers(rep("0301", 3L), 2026, 2026, observation_date = dates)
  expect_identical(is.na(snapshots), c(TRUE, FALSE, TRUE))

  calendar <- harmonize_municipality_numbers(rep("0301", 3L), 2026, 2026,
                                            interval = "calendar", observation_date = dates)
  expect_identical(is.na(calendar), c(TRUE, FALSE, FALSE))
})

test_that("bare reused codes map when all validity periods share one cluster", {
  dates <- c("1947-01-01", "1948-01-01")
  dated <- harmonize_municipality_numbers(rep(1265L, 2L), 1935, 1965, observation_date = dates)
  expect_false(anyNA(dated))
  expect_equal(length(unique(dated)), 1L)
  expect_identical(harmonize_municipality_numbers(1265L, 1935, 1965), dated[1L])
})

test_that("annual change queries check bundled coverage", {
  expect_error(municipality_changes(1837, 1838), "outside the bundled")
  expect_error(municipality_changes(2027, 2030), "outside the bundled")
})
