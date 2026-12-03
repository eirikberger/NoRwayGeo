test_that("boundary transfers use the smaller population and an inclusive threshold", {
  original <- data.table::data.table(
    change_type = c("boundary_transfer", "boundary_transfer", "boundary_transfer", "merger", NA),
    correction_id = c("a", "b", "c", "d", NA),
    residents_at_transfer = c(5L, 4L, 0L, NA, NA)
  )
  populations <- data.frame(
    correction_id = c("c", "b", "a"),
    from_population = c(NA_integer_, 200L, 100L),
    to_population = c(200L, 100L, 200L)
  )
  filter <- NoRwayGeo:::.filter_boundary_transfers

  expect_identical(filter(original), original)
  expect_identical(filter(original, Inf), original[4:5])
  expect_identical(filter(original, 0.05, populations), original[c(1L, 4L, 5L)])
  expect_identical(filter(original, 0.04, populations), original[c(1L, 2L, 4L, 5L)])
  raw <- data.table::data.table(from = 200L, to = 201L)
  expect_identical(filter(raw, Inf), raw)
  expect_identical(filter(raw, 0.05), raw)
})

test_that("missing data identify corrections for each missing-transfer policy", {
  changes <- data.table::data.table(
    change_type = rep("boundary_transfer", 3L),
    correction_id = c("missing-population", "missing-count", "available"),
    residents_at_transfer = c(20L, NA_integer_, 20L)
  )
  populations <- data.frame(
    correction_id = changes$correction_id,
    from_population = c(NA_real_, 100, 100),
    to_population = c(100, 100, 100)
  )
  filter <- NoRwayGeo:::.filter_boundary_transfers

  expect_error(filter(changes, 0.1, populations), "missing-population, missing-count")
  expect_warning(included <- filter(changes, 0.1, populations, "include"), "missing-population, missing-count")
  expect_identical(included, changes)
  expect_warning(excluded <- filter(changes, 0.1, populations, "exclude"), "missing-population, missing-count")
  expect_identical(excluded, changes[3L])
})

test_that("the transfer filter validates thresholds, policies, and population data", {
  filter <- NoRwayGeo:::.filter_boundary_transfers
  changes <- data.table::data.table()
  for (threshold in list(NA_real_, NaN, -Inf, -0.01, 1.01, c(0, 1), "0")) {
    expect_error(filter(changes, threshold), "min_transfer_share")
  }
  expect_error(filter(changes, missing_transfer = "ignore"), "missing_transfer")
  expect_error(filter(changes, transfer_populations = list()), "transfer_populations")
  duplicates <- data.frame(correction_id = c("a", "a"), from_population = 1, to_population = 1)
  expect_error(filter(changes, transfer_populations = duplicates), "duplicate.*a")
  invalid <- data.frame(correction_id = "a", from_population = 1, to_population = 0)
  expect_error(filter(changes, transfer_populations = invalid), "Expected positive.*to_population.*a")
})

test_that("the 1969 As to Frogn transfer is filtered in a dated crosswalk", {
  codes <- c(214L, 215L)
  assign_codes <- function(share) {
    suppressWarnings(harmonize_municipality_numbers(
      codes, 1968, 1969, observation_date = "1968-01-01",
      min_transfer_share = share, missing_transfer = "include"
    ))
  }
  expect_equal(length(unique(assign_codes(0))), 1L)
  filtered <- assign_codes(0.05)
  expect_false(anyNA(filtered))
  expect_equal(length(unique(filtered)), 2L)
})
