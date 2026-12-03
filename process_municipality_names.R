# Build historical spelling aliases from the two bundled Wikipedia workbook snapshots.
# Run from the package root with: Rscript process_municipality_names.R
library(data.table)
library(readxl)

extdata <- "inst/extdata"
name_key <- function(x) {
  x <- tolower(enc2utf8(x))
  gsub("[^[:alnum:]]+", "", x)
}
clean_cell <- function(x) {
  x <- gsub("[\u00a0\u202f]", " ", x)
  trimws(gsub("[[:space:]]+", " ", x))
}
clean_name <- function(x) {
  x <- trimws(gsub("[★*#◎†‡]", "", clean_cell(x)))
  sub("(?<=[[:alpha:]])[0-9]+$", "", x, perl = TRUE)
}
clean_year <- function(x) {
  x <- clean_cell(x)
  as.integer(sub("^([0-9]{4})(?:$| .*|[/.].*)", "\\1",
                 fifelse(grepl("^[0-9]{4}($|[ /.])", x), x, NA_character_),
                 perl = TRUE))
}
first_value <- function(x) x[which(!is.na(x))[1L]]
spelling_bound <- function(x) {
  # A year on its own is an attestation. Explicit endpoints can constrain validity.
  year <- grepl("^[0-9]{4}$", x)
  day <- grepl("^[0-9]{1,2}[.][0-9]{1,2}[.][0-9]{4}$", x)
  out <- rep(NA_character_, length(x))
  out[year] <- paste0(x[year], "-01-01")
  pieces <- strsplit(x[day], ".", fixed = TRUE)
  out[day] <- vapply(pieces, function(parts) {
    sprintf("%04d-%02d-%02d", as.integer(parts[3L]), as.integer(parts[2L]),
            as.integer(parts[1L]))
  }, character(1L))
  out
}
is_record_name <- function(x) {
  !is.na(x) & !grepl("^(Se|Utskilt fra|Innlemmet i|Hovedsogn)( |$)|Formannskap", x)
}

periods <- as.data.table(readRDS(file.path(extdata, "municipality_periods.rds")))
periods[, c("valid_from", "valid_to") := lapply(.SD, as.character),
        .SDcols = c("valid_from", "valid_to")]
setorder(periods, municipality_number, valid_from)
changes <- fread(file.path(extdata, "historical_municipalities.csv"),
                 colClasses = c(change_date = "character"))
former <- as.data.table(read_excel(file.path(extdata, "tidligere_kommuner.xlsx"),
                                  col_types = "text"))
former <- former[grepl("^[0-9]{3,4}$", nr),
                 .(municipality_number = as.integer(nr), navn = clean_name(Kommune),
                   created = clean_year(Fra), stopped = clean_year(Til))]
former[, key := name_key(navn)]

# A changed name can reflect a rename, or reuse after a merger, split or code gap.
# Preserve earlier spellings across ordinary renames of the same municipality.
structural <- changes[from != to]
structural_boundaries <- unique(rbind(
  structural[, .(municipality_number = from, boundary_year = year)],
  structural[, .(municipality_number = to, boundary_year = year)]
))
periods[, `:=`(key = name_key(municipality_name),
                prior_key = shift(name_key(municipality_name)),
                prior_end = shift(valid_to)), by = municipality_number]
periods[, boundary_year := as.integer(substr(valid_from, 1L, 4L))]
periods[, structural_boundary := FALSE]
periods[structural_boundaries, structural_boundary := TRUE,
        on = .(municipality_number, boundary_year)]
periods[former[!is.na(stopped)], structural_boundary := TRUE,
        on = .(municipality_number, prior_key = key, boundary_year = stopped)]
periods[, identity := cumsum(
  is.na(prior_end) | valid_from != prior_end | (key != prior_key & structural_boundary)
), by = municipality_number]
identities <- periods[, .(alias_valid_from = min(valid_from), alias_valid_to = max(valid_to)),
                      by = .(municipality_number, identity)]
official_names <- unique(periods[, .(municipality_number, identity, key)])
overrides <- fread(file.path(extdata, "municipality_period_name_overrides_v1.csv"),
                   colClasses = c(valid_from = "character", valid_to = "character"))
override_names <- merge(overrides, identities, by = "municipality_number", allow.cartesian = TRUE)
official_names <- unique(rbind(official_names, override_names[
  valid_from < alias_valid_to & valid_to > alias_valid_from,
  .(municipality_number, identity, key = name_key(official_name))
]))

workbook <- as.data.table(read_excel(file.path(extdata, "komnr.xlsx"), col_types = "text",
                                    .name_repair = "minimal"))
workbook <- workbook[, .(number = clean_cell(Nr.), navn = clean_name(Navn),
                         created = clean_year(Opprettet), spelling = clean_cell(`Historiske navn`))]
# Every nonempty number cell begins a new source block, including section headings.
# A row with both a name and a dated founding can describe reuse within a block.
workbook[, block := cumsum(!is.na(number))]
workbook[, municipality_number := {
  number_cell <- first_value(number)
  if (grepl("^[0-9]{3,4}[*#]?$", number_cell)) {
    as.integer(sub("[*#]$", "", number_cell))
  } else {
    NA_integer_
  }
}, by = block]
workbook <- workbook[!is.na(municipality_number)]
workbook[!is_record_name(navn), navn := NA_character_]
workbook[, record := cumsum(seq_len(.N) == 1L | (!is.na(navn) & !is.na(created))), by = block]
workbook[, `:=`(record_name = first_value(navn), record_start = first_value(created)),
         by = .(block, record)]
workbook <- workbook[!is.na(record_name)]
workbook[, key := name_key(record_name)]

records <- unique(workbook[, .(block, record, municipality_number, key, record_start)])
anchors <- merge(records, identities, by = "municipality_number", allow.cartesian = TRUE)
anchors[, identity_count := uniqueN(identity), by = .(block, record)]
anchors[, exact := FALSE]
anchors[official_names, exact := TRUE, on = .(municipality_number, identity, key)]
anchors[, starts_in_period := !is.na(record_start) &
          record_start >= as.integer(substr(alias_valid_from, 1L, 4L)) - 1L &
          record_start < as.integer(substr(alias_valid_to, 1L, 4L))]
anchors[, score := 2L * exact + starts_in_period]
anchors <- anchors[, .SD[score == max(score)], by = .(block, record)]
# Without a unique identity or a corroborating name/start, leave a reused code unresolved.
anchors <- anchors[, .SD[.N == 1L & (score > 0L | identity_count == 1L)], by = .(block, record)]
anchors <- anchors[, .(block, record, municipality_number, identity, alias_valid_from, alias_valid_to)]

source_aliases <- unique(rbind(
  workbook[!is.na(spelling), .(block, record, navn = record_name, spelling)],
  workbook[, .(block, record, navn = record_name, spelling = navn)]
))
source_aliases <- source_aliases[!is.na(spelling)]
source_aliases[, spelling := clean_name(sub("[,;][[:space:]]*$", "", spelling))]
source_aliases <- source_aliases[is_record_name(spelling) & !grepl("^[0-9]{3,4} ", spelling)]
# Restore cells where the source joined two separately annotated spellings.
source_aliases[, spelling := gsub("( \\([^()]+\\))(?=[[:alpha:]])", "\\1|", spelling,
                                  perl = TRUE)]
source_aliases <- source_aliases[, .(spelling = unlist(strsplit(spelling, "|", fixed = TRUE))),
                                 by = .(block, record, navn)]
source_aliases[, spelling := sub(
  " ((?:til|inntil|fra|siden|etter|før) [0-9.]+)$", " (\\1)", spelling, perl = TRUE
)]
source_aliases[, historisk_detaljer := fifelse(
  grepl(" \\([^()]+\\)$", spelling), sub("^.* \\(([^()]+)\\)$", "\\1", spelling), ""
)]
source_aliases[, spelling := sub(" \\([^()]+\\)$", "", spelling)]
# These cells list several historical forms with a common note.
source_aliases[, spelling := sub("^\\(([^()]+)\\)$", "\\1", spelling)]
source_aliases <- source_aliases[, .(historiske_navn = unlist(strsplit(
  spelling, "(?:, +|/)(?![^()]*\\))", perl = TRUE
))),
                                 by = .(block, record, navn, historisk_detaljer)]
source_aliases[, historiske_navn := trimws(historiske_navn)]
aliases <- merge(source_aliases[nzchar(name_key(historiske_navn))], anchors, by = c("block", "record"))

# Transfer a spelling only through a same-name recode with one predecessor and one
# successor. The code-period endpoints must agree with the effective date.
recodes <- structural[, .SD[.N == 1L], by = .(from, change_date)]
recodes <- recodes[structural[, .N, by = .(to, change_date)][N == 1L],
                   on = .(to, change_date), nomatch = NULL]
recodes <- recodes[name_key(tidligere_kommunenavn) == name_key(ny_kommunenavn)]
recodes <- merge(recodes, identities,
                 by.x = c("to", "change_date"), by.y = c("municipality_number", "alias_valid_from"))
recodes <- recodes[order(change_date)]
for (i in seq_len(nrow(recodes))) {
  recode <- recodes[i]
  old <- aliases[municipality_number == recode$from & alias_valid_to == recode$change_date &
                 name_key(navn) == name_key(recode$ny_kommunenavn)]
  old[, `:=`(municipality_number = recode$to, alias_valid_from = recode$change_date,
             alias_valid_to = recode$alias_valid_to, identity = recode$identity)]
  aliases <- rbind(aliases, old)
}

# Official labels already enter matching through dated code periods. Keeping
# copies as aliases could make them eligible outside their official dates.
aliases[, key := name_key(historiske_navn)]
aliases <- aliases[!official_names, on = .(municipality_number, identity, key)]

# Keep the evidence for spelling dates alongside the exact identity interval.
# A year following "til" is treated as an exclusive January 1 boundary. An
# isolated attestation (such as "1801") does not establish a validity range.
setnames(aliases, c("alias_valid_from", "alias_valid_to"),
         c("identity_valid_from", "identity_valid_to"))
aliases[, note := tolower(historisk_detaljer)]
explicit_end <- "^(?:til|inntil|før) "
explicit_start <- "^(?:fra|siden|etter) "
date_range <- "^([0-9]{4}) *[-–—] *([0-9]{4})$"
aliases[, spelling_from := spelling_bound(fifelse(
  grepl(date_range, note), sub(date_range, "\\1", note), sub(explicit_start, "", note, perl = TRUE)
))]
aliases[, spelling_to := spelling_bound(fifelse(
  grepl(date_range, note), sub(date_range, "\\2", note), sub(explicit_end, "", note, perl = TRUE)
))]
aliases[!grepl(explicit_start, note, perl = TRUE) & !grepl(date_range, note),
        spelling_from := NA_character_]
aliases[!grepl(explicit_end, note, perl = TRUE) & !grepl(date_range, note),
        spelling_to := NA_character_]
# If the workbook lists the same spelling with and without dates, the
# dated rows supply the actual spelling window.
aliases[, documented_window := any(!is.na(spelling_from) | !is.na(spelling_to)),
        by = .(municipality_number, identity, key)]
aliases <- aliases[!documented_window | !is.na(spelling_from) | !is.na(spelling_to)]
aliases[, `:=`(
  alias_valid_from = pmax(identity_valid_from, spelling_from, na.rm = TRUE),
  alias_valid_to = pmin(identity_valid_to, spelling_to, na.rm = TRUE)
)]
aliases <- unique(aliases[alias_valid_from < alias_valid_to, .(
  municipality_number, navn, historiske_navn,
  year_created = as.integer(substr(alias_valid_from, 1L, 4L)), historisk_detaljer,
  year_stopped = as.integer(substr(alias_valid_to, 1L, 4L)),
  alias_valid_from, alias_valid_to, identity_valid_from, identity_valid_to
)])
stopifnot(nrow(aliases) > 0L)
setorder(aliases, municipality_number, alias_valid_from, navn, historiske_navn, historisk_detaljer)
fwrite(aliases, file.path(extdata, "municipality_names.csv"))
