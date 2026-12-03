test_that("municipality_codes returns official active codes", {
  current <- municipality_codes(year = 2026)

  expect_equal(nrow(current), 357)
  expect_false(9999 %in% current$municipality_number)
  expect_true("0301" %in% current$municipality_code)
  expect_equal(
    current[municipality_name == "Nittedal", municipality_number],
    3232
  )
})

test_that("municipality changes can distinguish structural from self-only rows", {
  structural <- municipality_changes(2026, 2026)
  all_changes <- municipality_changes(2026, 2026, include_self_changes = TRUE)

  expect_false(301 %in% structural$from)
  expect_true(301 %in% all_changes$from)
  expect_true(all(c(3118, 3207, 3216) %in% municipality_clusters(2026, 2026, interval = "calendar")$municipality_number))
})

test_that("harmonize_municipality_numbers maps changed municipalities together", {
  clusters <- harmonize_municipality_numbers(c(3118, 3207, 3216, "0301"), 2024, 2026)

  expect_equal(length(unique(clusters[1:3])), 1)
  expect_false(is.na(clusters[4]))
})
