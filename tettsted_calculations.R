# Run from the repository root with sf and data.table installed.
# Usage: Rscript tettsted_calculations.R [2016-gml] [output-csv]

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 2L) {
  stop("Usage: Rscript tettsted_calculations.R [2016-gml] [output-csv]")
}

municipality_file <- file.path("tettsted", "kommuner_1951-1954.shp")
if (!file.exists(municipality_file)) {
  stop("Run from the repository root with the historical shapefile in tettsted/.")
}
output_file <- if (length(args) == 2L) args[2L] else file.path("tettsted", "joined_points.csv")

if (length(args) >= 1L) {
  settlement_file <- args[1L]
} else {
  settlement_file <- tempfile(fileext = ".gml")
  ssb_url <- paste0(
    "https://kart.ssb.no/api/mapserver/v1/wfs/tettsteder",
    "?service=WFS&version=2.0.0&request=GetFeature",
    "&typeNames=ms%3Atettsted_2016&srsName=EPSG%3A25833"
  )
  options(timeout = max(getOption("timeout"), 180))
  utils::download.file(ssb_url, settlement_file, mode = "wb")
}

settlements <- sf::st_read(settlement_file, quiet = TRUE)
settlement_fields <- c("TETTNR", "Tettstedsn")
if (!all(settlement_fields %in% names(settlements))) {
  settlement_fields <- c("tettstednummer", "tettstednavn")
}
if (!all(settlement_fields %in% names(settlements))) {
  stop("The GML must contain either the SSB WFS or Geonorge settlement fields.")
}
settlements$tettstednummer <- as.integer(settlements[[settlement_fields[1L]]])
settlements$tettstednavn <- settlements[[settlement_fields[2L]]]
settlement_ids <- unique(settlements$tettstednummer)
if (length(settlement_ids) != 990L || anyNA(settlement_ids)) {
  stop("Expected 990 distinct settlement numbers from SSB's 2016 release.")
}
settlement_ids <- sort(settlement_ids)

municipalities <- sf::st_read(municipality_file, quiet = TRUE)
municipality_fields <- c("KNR", "FNR", "KOMMNR", "KNAVN")
if (anyNA(municipalities$KNR) || !all(sf::st_is_valid(municipalities))) {
  stop("The historical shapefile contains missing codes or invalid geometries.")
}

# Use ETRS89 / UTM zone 33N for areas and centroids, as in the 2016 WFS data.
# Split multipart features before comparing the areas of their components.
settlements <- sf::st_transform(settlements[c("tettstednummer", "tettstednavn")], 25833)
if (any(sf::st_is_empty(settlements)) || !all(sf::st_is_valid(settlements))) {
  stop("The settlement data contains empty or invalid geometries.")
}
parts <- sf::st_cast(settlements, "POLYGON", warn = FALSE)
parts <- parts[order(sf::st_area(parts), decreasing = TRUE), ]
largest_parts <- parts[match(settlement_ids, parts$tettstednummer), ]
points <- sf::st_centroid(sf::st_geometry(largest_parts))
points <- sf::st_transform(points, sf::st_crs(municipalities))

# A boundary point can intersect several polygons for the same municipality.
# Count distinct municipality codes before assigning a match.
intersections <- sf::st_intersects(points, municipalities)
intersections <- lapply(intersections, function(rows) {
  rows[!duplicated(municipalities$KNR[rows])]
})
match_count <- lengths(intersections)
municipality_row <- vapply(intersections, function(rows) {
  if (length(rows) == 1L) rows else NA_integer_
}, integer(1))
match_status <- c("unmatched", "matched", "ambiguous")[pmin(match_count, 2L) + 1L]

joined <- cbind(
  sf::st_drop_geometry(largest_parts),
  sf::st_drop_geometry(municipalities[municipality_row, municipality_fields]),
  match_status = match_status
)
data.table::fwrite(joined, output_file)
message(sprintf(
  "%d settlements: %d matched, %d unmatched, %d ambiguous.",
  nrow(joined), sum(match_count == 1L), sum(match_count == 0L), sum(match_count > 1L)
))
