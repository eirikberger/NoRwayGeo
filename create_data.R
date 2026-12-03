library(data.table)
library(jsonlite)

classification_url <- "https://data.ssb.no/api/klass/v1/classifications/131"

fetch_json <- function(urls) {
  files <- tempfile(fileext = ".json", pattern = "klass-")
  files <- paste0(files, "-", seq_along(urls))
  on.exit(unlink(files))

  for (batch in split(seq_along(urls), ceiling(seq_along(urls) / 12))) {
    status <- download.file(urls[batch], files[batch], method = "libcurl", quiet = TRUE)
    if (status != 0L || !all(file.exists(files[batch]))) {
      stop("Incomplete download from SSB Klass: ", paste(urls[batch], collapse = ", "))
    }
  }
  Map(function(file, url) {
    tryCatch(fromJSON(file), error = function(error) {
      stop("Invalid JSON from ", url, ": ", conditionMessage(error))
    })
  }, files, urls)
}

classification <- fetch_json(paste0(classification_url, "?includeFuture=true"))[[1L]]
versions <- as.data.table(classification$versions)
if (!all(c("name", "id", "validFrom") %in% names(versions)) || nrow(versions) == 0L) {
  stop("SSB Klass returned no usable municipality version metadata.")
}
if (!"validTo" %in% names(versions)) {
  versions[, validTo := NA_character_]
}
setorder(versions, validFrom)
versions[, validFrom := as.IDate(validFrom)]
versions[, validTo := as.IDate(validTo)]

# Cap an open final version at the date on which its validity was verified.
if (is.na(versions$validTo[nrow(versions)])) {
  versions[nrow(versions), validTo := as.IDate(Sys.Date()) + 1L]
}
if (anyNA(versions$validFrom) || anyNA(versions$validTo) || anyNA(versions$id) ||
    anyNA(versions$name) || anyDuplicated(versions$id) || anyDuplicated(versions$validFrom) ||
    versions$validFrom[1L] != as.IDate("1838-01-01") ||
    any(versions$validFrom >= versions$validTo) ||
    any(head(versions$validTo, -1L) != tail(versions$validFrom, -1L))) {
  stop("SSB Klass returned invalid or discontinuous municipality versions.")
}

changes_url <- paste0(
  classification_url, "/changes?from=", versions$validFrom[1L],
  "&to=", versions$validTo[nrow(versions)], "&includeFuture=true"
)
changes <- as.data.table(fetch_json(changes_url)[[1L]]$codeChanges)
required_change_fields <- c("oldCode", "newCode", "changeOccurred", "oldName", "newName")
if (!all(required_change_fields %in% names(changes)) || nrow(changes) == 0L ||
    anyNA(changes[, ..required_change_fields]) ||
    any(!grepl("^[0-9]{4}$", changes$oldCode) | !grepl("^[0-9]{4}$", changes$newCode)) ||
    anyNA(as.IDate(changes$changeOccurred))) {
  stop("SSB Klass returned missing or invalid municipality changes.")
}

# Preserve SSB labels, dates, sentinel codes and repeated rows in the raw file.
change_data <- changes[, .(
  from = as.integer(oldCode),
  to = as.integer(newCode),
  year = as.integer(substr(changeOccurred, 1, 4)),
  change_date = changeOccurred,
  tidligere_kommunenavn = oldName,
  ny_kommunenavn = newName
)]
setorder(change_data, year, from, to)

message("Downloading ", nrow(versions), " SSB municipality-code versions")
codes_urls <- paste0(classification_url, "/codesAt?date=", versions$validFrom)
future_versions <- versions$validFrom > Sys.Date()
codes_urls[future_versions] <- paste0(codes_urls[future_versions], "&includeFuture=true")
snapshots <- fetch_json(codes_urls)

code_periods <- rbindlist(lapply(seq_len(nrow(versions)), function(i) {
  version <- versions[i]
  codes <- as.data.table(snapshots[[i]]$codes)
  if (!all(c("code", "name", "notes") %in% names(codes)) || nrow(codes) == 0L ||
      anyNA(codes$code) || anyNA(codes$name) ||
      any(!grepl("^[0-9]{4}$", codes$code) | !nzchar(trimws(codes$name))) ||
      anyDuplicated(codes$code)) {
    stop("SSB Klass returned invalid municipality codes on ", version$validFrom)
  }
  codes <- codes[code != "9999"]
  if (nrow(codes) == 0L) {
    stop("SSB Klass returned no municipalities on ", version$validFrom)
  }

  codes[, .(
    municipality_number = as.integer(code),
    municipality_code = code,
    municipality_name = sub(" - .*", "", name),
    official_name = name,
    county_number = as.integer(substr(code, 1L, 2L)),
    valid_from = version$validFrom,
    valid_to = version$validTo,
    version_id = as.integer(version$id),
    version_name = version$name,
    notes = notes
  )]
}))
setorder(code_periods, valid_from, municipality_number)

# Stage both files in the destination directory before replacing either.
write_data <- function(change_data, code_periods, directory) {
  destinations <- file.path(directory, c("historical_municipalities.csv", "municipality_periods.rds"))
  staged <- tempfile(tmpdir = directory, pattern = c("changes-", "periods-"))
  backups <- tempfile(tmpdir = directory, pattern = c("changes-backup-", "periods-backup-"))
  backed_up <- installed <- rep(FALSE, length(destinations))
  committed <- FALSE
  on.exit({
    if (committed) {
      unlink(backups)
    } else {
      unlink(destinations[installed])
      for (i in which(backed_up)) {
        if (!file.rename(backups[i], destinations[i])) {
          warning("Could not restore ", destinations[i], ". Backup: ", backups[i])
        }
      }
    }
    unlink(staged)
  })

  fwrite(change_data, staged[1L])
  saveRDS(code_periods, staged[2L], compress = "xz", version = 2)
  # Move the old files aside so that each replacement has an empty destination.
  for (i in which(file.exists(destinations))) {
    backed_up[i] <- file.rename(destinations[i], backups[i])
    if (!backed_up[i]) {
      stop("Could not back up ", destinations[i])
    }
  }
  for (i in seq_along(destinations)) {
    installed[i] <- file.rename(staged[i], destinations[i])
    if (!installed[i]) {
      stop("Could not replace ", destinations[i])
    }
  }
  committed <- TRUE
}

write_data(change_data, code_periods, "inst/extdata")
message("Wrote ", nrow(change_data), " change rows and ", nrow(code_periods), " code-period rows")
