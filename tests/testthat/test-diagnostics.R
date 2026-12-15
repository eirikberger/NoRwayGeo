test_that("population estimates are explicit and never invent transferred residents", {
  strict <- transfer_population_coverage()
  p <- transfer_population_coverage(use_estimates = TRUE)
  expect_equal(nrow(p), 186L)
  expect_false(anyDuplicated(p$correction_id) > 0L)
  expect_equal(sum(strict$basis == "missing"), 96L)
  expect_equal(sum(p$basis == "estimate"), 96L)
  expect_true(all(p$from_population > 0 & p$to_population > 0))
  expect_true(all(nzchar(p$source)))
  expect_identical(is.na(p$retain), is.na(p$residents_at_transfer))
  expect_equal(sum(is.na(p$retain)), 32L)
  expect_true(all(p$from_population[!is.na(strict$from_population)] ==
                    stats::na.omit(strict$from_population)))
  expect_equal(p$share[p$correction_id == "1953-07-01-1126-1103"], 831 / 16645)
  expect_equal(p$to_population[p$correction_id == "1958-07-01-1517-1531"], 15828)
  expect_true(all(transfer_population_coverage(min_transfer_share = 0)$retain))
  expect_false(any(transfer_population_coverage(min_transfer_share = Inf)$retain))
  expect_error(transfer_population_coverage(use_estimates = NA), "TRUE or FALSE")
  expect_equal(nrow(transfer_population_coverage(1931, 1931, TRUE)), 0L)
  expect_equal(count_clusters(1930, 1960, include_unchanged = TRUE,
                              min_transfer_share = .05, transfer_populations = p), 710L)
})

test_that("diagnostics distinguish code ambiguity and end geography", {
  x <- c("0301", "1265", "9999", "oops", "0301")
  d <- municipality_diagnostics(x, 1930, 1960, population = c(12, 5, NA, 0, 8))
  expect_identical(d$rows$cluster, harmonize_municipality_numbers(x, 1930, 1960))
  expect_equal(d$rows$status, c("matched", "ambiguous_code", "unmatched_code", "invalid_code", "matched"))
  expect_equal(d$rows$end_codes[1], 2L)
  expect_equal(d$summary$population, c(20, 5, NA, 0))
  expect_equal(sum(d$summary$missing_weights), 1L)
  expect_error(municipality_diagnostics(x, 1930, 1960, population = -1), "population")
  expect_equal(nrow(municipality_diagnostics(integer(), 1930, 1960)$summary), 0L)
})

test_that("dates disambiguate reused codes and expose inactive codes", {
  x <- c(1265, 1265, 218, 301, 301)
  dates <- c("1930-01-01", "1960-01-01", "1960-01-01", "1960-01-02", "1940-02-31")
  d <- municipality_diagnostics(x, 1930, 1960, observation_date = dates)
  expect_identical(d$rows$cluster, harmonize_municipality_numbers(x, 1930, 1960, observation_date = dates))
  expect_equal(d$rows$status, c("matched", "matched", "inactive_code", "outside_window", "invalid_date"))
  expect_false(d$rows$cluster[1] == d$rows$cluster[2])
  expect_true(all(is.na(d$summary$population)))
})

test_that("population affected by splitting a cluster includes the old anchor", {
  d <- municipality_diagnostics(c(214, 215, 301, 9999), 1968, 1969,
                                observation_date = "1968-01-01",
                                min_transfer_share = .05, population = c(10, 20, 40, 80))
  expect_identical(d$rows$changed_vs_default, c(TRUE, TRUE, FALSE, NA))
  expect_equal(sum(d$summary$population[which(d$summary$changed_vs_default)]), 30)
})
