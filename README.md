<!-- README.md is generated from README.qmd. Please edit that file -->

# NoRwayGeo <a href="https://github.com/eirikberger/NoRwayGeo"><img src="https://raw.githubusercontent.com/eirikberger/NoRwayGeo/main/logo.png" align="right" height="140" /></a>

NoRwayGeo links Norwegian municipality names and codes across time and builds
crosswalks for municipal panels. It bundles [SSB Klass classification
131](https://dataportal.ssb.no/classifications/131) and applies a
source-cited set of local corrections to historical names, transfers, and mergers.
All lookups work offline after installation.

## Installation

```r
# install.packages("remotes")
remotes::install_github("eirikberger/NoRwayGeo")
library(NoRwayGeo)
```

## Look up a municipality

A year means January 1. An exact date selects the corresponding Klass code
version and any local name correction valid that day. The bundled versions
cover 1838 through 2027. Historical code validity follows SSB's statistical
calendar, which can place a midyear legal change at the following January 1.

```r
municipality_codes(2026, county_number = 32)
municipality_codes(date = "1931-03-06")[municipality_number == 1601]
match_municipality("Oppegaard", year = 1950, county_number = 2)
match_municipality("Vik", year = 2026)
```

For a dated query, matching checks official names first, then eligible aliases
and fuzzy matches. County restricts the candidates. Ambiguous matches return
missing values.

```r
people <- data.frame(name = c("Oppegaard", "Nittedal"), year = c(1950, 2026))
add_municipality_numbers(people, name, year)
```

## Build a municipality crosswalk

`municipality_clusters(1935, 1965)` follows recorded changes **after** January 1,
1935 **through** January 1, 1965. Include unchanged municipalities to build a
full panel crosswalk. The same municipality number can refer to different
places in different periods. Supply an observation date when assigning IDs to
records, and use one comparison window for the whole panel.

```r
crosswalk <- municipality_clusters(1935, 1965, include_unchanged = TRUE)
harmonize_municipality_numbers(
  c("1806", "1806"), 1946, 2026,
  observation_date = as.Date(c("1950-01-01", "2020-01-01"))
)
```

For changes **during calendar years** use `municipality_changes()`. To include
the events already effective on January 1 of the first year in a graph, pass
`interval = "calendar"`. A single January 1 snapshot has one unit for each
active municipality when unchanged units are included.

```r
municipality_changes(1964, 1964)[from %in% c(1646, 1647, 1649)]
count_clusters(2026, 2026, include_unchanged = TRUE)
graph_clusters(1980, 2000)
```

The default includes all recorded transfers. To require at least 5% of the
smaller municipality’s pre-transfer population, use a share of 0.05. This
example includes transfers with unknown shares and prints their correction IDs.
Use `missing_transfer = "exclude"` for the opposite sensitivity check, or
omit the argument to require complete counts.

```r
crosswalk_5pct <- municipality_clusters(
  1930, 1980, include_unchanged = TRUE,
  min_transfer_share = 0.05, missing_transfer = "include"
)
```

To supplement the bundled population data, pass a data frame as
`transfer_populations` with columns `correction_id`, `from_population`,
and `to_population`. Use population totals immediately before the transfer.
A supplied row overrides the bundled totals for that correction ID.
Use `min_transfer_share = Inf` to drop all tagged partial transfers.
Mergers, splits, and unclassified Klass transitions are retained at every threshold.

Documentation of small boundary transfers is incomplete. The crosswalk
groups whole municipalities and supplies neither area nor population
weights. See the [function reference](https://eirikberger.github.io/NoRwayGeo/reference/).

### Auditing historical geography

For 1920–2026, 96 of 186 tagged transfers lack one or both population
totals. Opt in to estimates based on SSB censuses (1920, 1930, 1946)
and January population stocks (06913). The 1920 figures reverse the
July transfers. January reform destinations in 2020 use post-reform
stocks. Inspect each row's source before relying on a close decision.
The 32 transfers without a resident count remain unresolved at 5%.

```r
p <- transfer_population_coverage(1930, 1960, use_estimates = TRUE)
subset(p, is.na(retain) | abs(margin) < 0.005)
audit <- municipality_diagnostics(
  c("0301", "1265", "9999"), 1930, 1960,
  observation_date = "1930-01-01", population = c(100, 50, 10),
  min_transfer_share = 0.05, transfer_populations = p
)
audit$summary
audit$rows
```

For matched rows, `changed_vs_default` flags a change in cluster membership
relative to keeping all transfers, even if the cluster label is unchanged.
A cluster with several end codes needs an additional rule for assigning
local policy. Weights sum over input rows, so repeated annual counts give
person-years. Omit dates to detect codes that require a date to resolve.
Coverage lists full calendar years. Snapshot comparisons use only the
events between their endpoints. Only tagged boundary transfers are filtered.

## Inspect or refresh the data

For historical comparisons the default applies the local corrections. For
example, the corrected 1964 changes assign Singsås, Budal and Soknedal to
Midtre Gauldal. The underlying Klass feed assigns them to Røros.
The source for each corrected event is included in its result.

```r
municipality_changes(1964, 1964)[from == 1646, .(from, to, source_url)]
municipality_changes(1964, 1964, corrected = FALSE)[from == 1646]
municipality_codes(1950, corrected = FALSE)[municipality_number == 1601]
```

The [change corrections](https://github.com/eirikberger/NoRwayGeo/blob/main/inst/extdata/change_corrections_v1.csv) record the
underlying Klass key for replacements, source dates and their precision,
population where documented, and a source URL. Additions include transfers
documented in [SSB Reports 99/13](https://www.ssb.no/a/publikasjoner/pdf/rapp_9913/rapp_9913.pdf)
and subsequent government decisions. The [name corrections](https://github.com/eirikberger/NoRwayGeo/blob/main/inst/extdata/municipality_period_name_overrides_v1.csv)
retain the source for each date range. The raw files and these overrides are
maintained separately, so an API refresh preserves the local corrections.

To refresh the data from the repository root, install the maintainer
dependencies `data.table`, `jsonlite`, and `readxl`, then run:

```sh
Rscript create_data.R
Rscript process_municipality_names.R
```

The first script retrieves Klass versions and change records. The second
rebuilds the aliases from the bundled historical workbooks and code periods.
Run the package tests after regenerating the data.

## Logo

The logo for this package uses a self portrait by famous Norwegian painter [Nikolai Astrup](https://en.wikipedia.org/wiki/Nikolai_Astrup) (1880–1928). His name brother, [Nikolai Astrup](https://en.wikipedia.org/wiki/Nikolai_Astrup_(politician)), was a minister in the Norwegian Government responsible for merging municipalities as a part of a large reform in 2020-2021. He is therefore responsible for increasing the problem of changing municipality structures over time.
