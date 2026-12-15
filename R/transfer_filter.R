.validate_transfer_share <- function(min_transfer_share) {
  if (!is.numeric(min_transfer_share) || length(min_transfer_share) != 1L ||
      !is.null(dim(min_transfer_share)) || is.na(min_transfer_share) ||
      min_transfer_share < 0 || (is.finite(min_transfer_share) && min_transfer_share > 1)) {
    stop("min_transfer_share must be between 0 and 1, or Inf.", call. = FALSE)
  }
}

.transfer_share <- function(residents, denominator) {
  share <- residents / denominator
  share[which(residents == 0)] <- 0
  share
}

.validate_transfer_populations <- function(populations) {
  required <- c("correction_id", "from_population", "to_population")
  if (!is.data.frame(populations) || anyDuplicated(names(populations)) ||
      !all(required %in% names(populations))) {
    stop(
      "transfer_populations must be a data frame with correction_id, from_population, and to_population columns.",
      call. = FALSE
    )
  }

  ids <- populations[["correction_id"]]
  if ((!is.character(ids) && !is.factor(ids)) || !is.null(dim(ids))) {
    stop("transfer_populations correction_id must contain character IDs.", call. = FALSE)
  }
  invalid_id <- is.na(ids) | !nzchar(trimws(ids)) |
    duplicated(ids) | duplicated(ids, fromLast = TRUE)
  if (any(invalid_id)) {
    .change_manifest_error("Missing, blank, or duplicate transfer population correction_id", unique(ids[invalid_id]))
  }

  for (column in required[-1L]) {
    values <- populations[[column]]
    if (!is.null(dim(values)) ||
        (!is.numeric(values) && !(is.logical(values) && all(is.na(values))))) {
      stop("transfer_populations ", column, " must be numeric.", call. = FALSE)
    }
    invalid <- is.nan(values) | (!is.na(values) & (!is.finite(values) | values <= 0))
    if (any(invalid)) {
      .change_manifest_error(paste("Expected positive, finite values in", column), ids[invalid])
    }
  }
  invisible(populations)
}

.read_transfer_populations <- function() {
  populations <- utils::read.csv(
    .extdata_path("transfer_populations_v1.csv"),
    colClasses = c(correction_id = "character", from_population = "numeric", to_population = "numeric"),
    na.strings = c("", "NA"),
    stringsAsFactors = FALSE
  )
  .validate_transfer_populations(populations)
  populations
}

.filter_boundary_transfers <- function(changes, min_transfer_share = 0,
                                       transfer_populations = NULL, missing_transfer = "error") {
  .validate_transfer_share(min_transfer_share)
  if (!is.character(missing_transfer) || length(missing_transfer) != 1L ||
      !missing_transfer %in% c("error", "include", "exclude")) {
    stop('missing_transfer must be "error", "include", or "exclude".', call. = FALSE)
  }
  if (!is.null(transfer_populations)) {
    .validate_transfer_populations(transfer_populations)
  }

  if (min_transfer_share == 0 || !"change_type" %in% names(changes)) {
    return(changes)
  }
  is_transfer <- changes[["change_type"]] %in% "boundary_transfer"
  if (!any(is_transfer)) {
    return(changes)
  }
  if (is.infinite(min_transfer_share)) {
    return(changes[!is_transfer, , drop = FALSE])
  }

  ids <- changes[["correction_id"]][is_transfer]
  denominator <- rep(NA_real_, length(ids))
  override <- match(ids, transfer_populations[["correction_id"]])
  supplied <- !is.na(override)
  if (any(supplied)) {
    denominator[supplied] <- pmin(
      transfer_populations[["from_population"]][override[supplied]],
      transfer_populations[["to_population"]][override[supplied]]
    )
  }
  if (any(!supplied)) {
    bundled <- .read_transfer_populations()
    index <- match(ids[!supplied], bundled[["correction_id"]])
    denominator[!supplied] <- pmin(bundled[["from_population"]][index], bundled[["to_population"]][index])
  }

  residents <- changes[["residents_at_transfer"]][is_transfer]
  share <- .transfer_share(residents, denominator)
  missing <- is.na(share)
  keep_transfer <- share >= min_transfer_share
  if (any(missing)) {
    missing_ids <- unique(ids[missing])
    message <- "Missing transfer population or resident counts for correction IDs"
    if (missing_transfer == "error") {
      .change_manifest_error(message, missing_ids)
    }
    warning(
      message, ": ", paste(missing_ids, collapse = ", "),
      if (missing_transfer == "include") ". Including these transfers." else ". Excluding these transfers.",
      call. = FALSE
    )
    keep_transfer[missing] <- missing_transfer == "include"
  }

  keep <- !is_transfer
  keep[is_transfer] <- keep_transfer
  changes[keep, , drop = FALSE]
}
