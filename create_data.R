# Load packages
library(data.table)
library(jsonlite)

# Pull municipality data directly from SSB's official Klass API.
classification_id <- 131
classification_url <- paste0(
  "https://data.ssb.no/api/klass/v1/classifications/",
  classification_id
)

fetch_json <- function(url, label) {
  tryCatch(
    fromJSON(url),
    error = function(err) {
      stop("Failed to download ", label, " from SSB API: ", conditionMessage(err))
    }
  )
}

classification <- fetch_json(classification_url, "classification metadata")
versions <- as.data.table(classification$versions)
versions <- versions[order(validFrom)]

query_from <- min(versions$validFrom, na.rm = TRUE)
query_to <- format(Sys.Date(), "%Y-%m-%d")
changes_url <- paste0(
  classification_url,
  "/changes?from=", query_from,
  "&to=", query_to
)

raw_changes <- fetch_json(changes_url, "municipality changes")
changes <- as.data.table(raw_changes$codeChanges)

# Keep the columns used by package functions and discard malformed rows.
dta <- changes[
  !is.na(oldCode) & !is.na(newCode) & !is.na(changeOccurred),
  .(
    from = as.integer(oldCode),
    to = as.integer(newCode),
    year = as.integer(substr(changeOccurred, 1, 4)),
    change_date = changeOccurred,
    tidligere_kommunenavn = oldName,
    ny_kommunenavn = newName
  )
]

dta <- dta[!is.na(from) & !is.na(to) & !is.na(year)]
dta <- dta[year >= 1838 & year <= as.integer(format(Sys.Date(), "%Y"))]
setorder(dta, year, from, to)

fwrite(dta, "inst/extdata/historical_municipalities.csv")

if (nrow(dta) == 0L) {
  warning("No rows were written to inst/extdata/historical_municipalities.csv. Check the SSB API response.")
} else {
  message(sprintf(
    "Wrote %d change rows covering years %d-%d to inst/extdata/historical_municipalities.csv",
    nrow(dta),
    min(dta$year),
    max(dta$year)
  ))
}

message(sprintf("Downloading %d SSB municipality-code versions", nrow(versions)))

code_periods <- rbindlist(lapply(seq_len(nrow(versions)), function(i) {
  version <- versions[i]
  codes_url <- paste0(
    classification_url,
    "/codesAt?date=", version$validFrom
  )

  raw_codes <- fetch_json(
    codes_url,
    paste0("municipality codes at ", version$validFrom)
  )
  codes <- as.data.table(raw_codes$codes)

  if (nrow(codes) == 0L) {
    return(data.table())
  }

  codes[
    ,
    .(
      municipality_number = as.integer(code),
      municipality_code = sprintf("%04d", as.integer(code)),
      municipality_name = sub(" - .*", "", name),
      official_name = name,
      county_number = floor(as.integer(code) / 100),
      valid_from = version$validFrom,
      valid_to = ifelse(is.na(version$validTo), "9999-12-31", version$validTo),
      version_id = version$id,
      version_name = version$name,
      notes = notes
    )
  ]
}), fill = TRUE)

code_periods <- code_periods[!is.na(municipality_number)]
code_periods <- code_periods[municipality_number != 9999]
setorder(code_periods, valid_from, municipality_number)
code_periods <- unique(code_periods)

saveRDS(code_periods, "inst/extdata/municipality_periods.rds", compress = "xz", version = 2)

if (nrow(code_periods) == 0L) {
  warning("No rows were written to inst/extdata/municipality_periods.rds. Check the SSB API response.")
} else {
  message(sprintf(
    "Wrote %d municipality-code period rows covering %s-%s to inst/extdata/municipality_periods.rds",
    nrow(code_periods),
    min(code_periods$valid_from),
    max(code_periods$valid_from)
  ))
}
