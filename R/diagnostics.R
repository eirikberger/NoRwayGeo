#' Inspect populations and threshold decisions for tagged boundary transfers
#'
#' Includes both calendar years. For snapshot analyses this may include extra
#' events at the endpoints. Pass the result as transfer_populations to use
#' these denominators. Estimates use nearby census or January stocks and can
#' differ from the actual population just before a transfer. Check source
#' and margin before interpreting close calls. Unknown resident counts stay NA.
#' @param from_year,to_year First and last calendar years, inclusive.
#' @param use_estimates Fill incomplete denominators with labelled proxies.
#' @param min_transfer_share Share cutoff between zero and one, or Inf to drop all.
#' @return A data frame with one row per transfer, population basis, source,
#' share, signed margin above cutoff and logical retain (NA if undecidable).
#' @examples
#' p <- transfer_population_coverage(1930, 1960, use_estimates = TRUE)
#' municipality_clusters(1930, 1960, min_transfer_share = 0.05, transfer_populations = p)
#' @export
transfer_population_coverage <- function(from_year = 1920, to_year = 2026,
                                         use_estimates = FALSE, min_transfer_share = 0.05) {
  .validate_transfer_share(min_transfer_share)
  if (!is.logical(use_estimates) || length(use_estimates) != 1L || is.na(use_estimates)) {
    stop("use_estimates must be TRUE or FALSE.", call. = FALSE)
  }
  changes <- as.data.frame(municipality_changes(from_year, to_year))
  x <- changes[changes$change_type %in% "boundary_transfer",
               c("correction_id", "effective_year", "from", "to", "residents_at_transfer", "source_url")]
  bundled <- .read_transfer_populations()
  cols <- c("from_population", "to_population", "source")
  x[cols] <- bundled[match(x$correction_id, bundled$correction_id), cols]
  incomplete <- is.na(x$from_population) | is.na(x$to_population)
  x$basis <- rep("bundled", nrow(x))
  x$basis[incomplete] <- "missing"
  if (use_estimates) {
    estimates <- utils::read.csv(.extdata_path("transfer_estimates_v1.csv"), stringsAsFactors = FALSE)
    .validate_transfer_populations(estimates)
    index <- match(x$correction_id, estimates$correction_id)
    fill <- incomplete & !is.na(index)
    x[fill, cols] <- estimates[index[fill], cols]
    x$basis[fill] <- "estimate"
  }
  x$share <- .transfer_share(x$residents_at_transfer, pmin(x$from_population, x$to_population))
  x$margin <- x$share - min_transfer_share
  x$retain <- x$share >= min_transfer_share
  if (min_transfer_share == 0 || is.infinite(min_transfer_share)) {
    x$retain[] <- min_transfer_share == 0
  }
  rownames(x) <- NULL
  x
}

#' Audit municipality matches and population exposure
#'
#' Uses the same assignment as harmonize_municipality_numbers. Unmatched codes
#' are absent from the selected graph. Ambiguous codes resolve to several
#' clusters without dates. A matched cluster with multiple end codes still
#' has a unique cluster ID but cannot identify a single end municipality.
#' Invalid codes take precedence over date errors.
#' @inheritParams harmonize_municipality_numbers
#' @param population Optional nonnegative finite weights, one per input row.
#' Missing weights are counted separately. Repeated observations count repeatedly.
#' @return A list with rows in input order and a summary grouped by status,
#' multiple codes, counts at both endpoints and changed_vs_default.
#' For matched rows this flags a smaller set of code spells than under the
#' all-transfer rule. Unassigned rows have NA for this flag.
#' Population is the sum of known weights, NA when none are known.
#' @examples
#' municipality_diagnostics(c("0301", "9999"), 1930, 1960, population = c(50, 10))
#' @export
municipality_diagnostics <- function(municipality_number, from_year, to_year,
                                     include_unchanged = TRUE, include_self_changes = FALSE,
                                     interval = c("snapshot", "calendar"), observation_date = NULL,
                                     min_transfer_share = 0, transfer_populations = NULL,
                                     missing_transfer = "error", population = NULL) {
  numbers <- .as_municipality_number(municipality_number)
  n <- length(numbers)
  if (is.null(population)) population <- rep(NA_real_, n)
  if (!is.numeric(population) || length(population) != n || !is.null(dim(population)) ||
      any(is.nan(population) | (!is.na(population) & (!is.finite(population) | population < 0)))) {
    stop("Supply one nonnegative finite population or NA per input row.", call. = FALSE)
  }
  window <- .municipality_year_window(from_year, to_year, match.arg(interval))
  v <- .municipality_cluster_graph(window, include_unchanged, include_self_changes,
                                  min_transfer_share, transfer_populations, missing_transfer)$vertices
  result <- .resolve_codes(numbers, v, window, observation_date)
  codes <- unique(v[, c("cluster", "municipality_number"), with = FALSE])
  active_codes <- function(date) {
    active <- v$valid_from <= date & v$valid_to > date
    unique(v[active, c("cluster", "municipality_number"), with = FALSE])$cluster
  }
  count <- function(ids) {
    keys <- unique(ids)
    counts <- tabulate(match(ids, keys), length(keys))
    out <- counts[match(result$cluster, keys)]
    out[is.na(out) & !is.na(result$cluster)] <- 0L
    out
  }
  # Removing edges can only split components. Compare spell counts at a
  # shared vertex, since component labels can survive a split or be reused.
  changed <- rep(FALSE, n)
  changed[is.na(result$cluster)] <- NA
  if (min_transfer_share > 0) {
    base <- .municipality_cluster_graph(window, include_unchanged, include_self_changes,
                                        0, NULL, "error")$vertices
    anchor <- v$vertex[match(result$cluster, v$cluster)]
    original <- base$cluster[match(anchor, base$vertex)]
    sizes <- table(base$cluster)
    changed <- count(v$cluster) < as.integer(sizes[original])
  }
  rows <- data.table(row = seq_len(n), input = as.character(municipality_number),
                     cluster = result$cluster, status = result$status,
                     multiple_codes = count(codes$cluster) > 1L,
                     start_codes = count(active_codes(window$start)),
                     end_codes = count(active_codes(window$end)),
                     changed_vs_default = changed, population = population)
  summary <- rows[, list(rows = .N, missing_weights = sum(is.na(population)),
                         population = if (all(is.na(population))) NA_real_ else sum(as.numeric(population), na.rm = TRUE)),
                  by = c("status", "multiple_codes", "start_codes", "end_codes", "changed_vs_default")]
  list(rows = rows, summary = summary)
}
