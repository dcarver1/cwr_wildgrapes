# Ocean rule: optional screen for occurrence points that sit in open water.
#
# Background (reviewer query of 25 Nov 2026). applyFNA() assigns each point the
# state polygon it falls in; a point outside every state polygon keeps the
# state written on the record, so an offshore point labelled "Florida" passes
# the state filter. Most points just off the coastline are genuine coastal
# records sitting on the wrong side of a 1:10m boundary, so the rule is a
# distance, not a strict land clip: a point is dropped when it lies more than
# `maxKm` from the nearest land.
#
# The rule is OFF unless `oceanRuleKm` is set before the driver is sourced
# (run_round2_20260916.R). It is not part of the published method.
#
# Land = GSHHG 2.3.7, full resolution, level 1 (boundary between land and
# ocean; Wessel and Smith 1996, J. Geophys. Res. 101: 8741-8743;
# data/geospatial_datasets/coastline/, downloaded 1 Dec 2026 from
# www.soest.hawaii.edu/pwessel/gshhg). The Natural Earth 1:10m coastline the
# rest of the pipeline uses for states does not draw barrier islands or the
# Florida Keys, so it reads genuine records there as several km offshore;
# `source = "naturalearth"` is kept only to show that difference.
# Distance is geodesic (s2), measured to the polygon boundaries.

oceanLandLayer <- function(source = c("gshhg", "naturalearth"),
                           path = "data/geospatial_datasets/coastline/GSHHS_shp/f/GSHHS_f_L1.shp",
                           # the Americas: every point the driver keeps has longitude < 0 and latitude < 70
                           bbox = c(xmin = -180, ymin = -60, xmax = -20, ymax = 85)) {
  source <- match.arg(source)
  s2State <- sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(s2State)))
  suppressMessages(sf::sf_use_s2(FALSE))
  if (source == "gshhg") {
    box <- sf::st_as_text(sf::st_as_sfc(sf::st_bbox(bbox, crs = sf::st_crs(4326))))
    polygons <- sf::st_read(path, wkt_filter = box, quiet = TRUE) |>
      sf::st_geometry() |>
      sf::st_make_valid()
  } else {
    polygons <- rnaturalearth::ne_countries(scale = 10, returnclass = "sf") |>
      sf::st_geometry() |>
      sf::st_make_valid()
  }
  polygons <- polygons[!sf::st_is_empty(polygons)]
  coast <- sf::st_combine(sf::st_cast(sf::st_boundary(polygons), "MULTILINESTRING"))
  list(polygons = polygons, coast = s2::as_s2_geography(coast), source = source)
}

# kilometres from each point to the nearest land; 0 for a point on land
kmToLand <- function(speciesPoints, land) {
  s2State <- sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(s2State)))
  suppressMessages(sf::sf_use_s2(FALSE))
  pts <- sf::st_geometry(speciesPoints)
  if (!identical(sf::st_crs(pts), sf::st_crs(land$polygons))) {
    pts <- sf::st_transform(pts, sf::st_crs(land$polygons))
  }
  onLand <- lengths(suppressMessages(sf::st_intersects(pts, land$polygons))) > 0
  km <- numeric(length(pts))
  if (any(!onLand)) {
    km[!onLand] <- as.numeric(s2::s2_distance(s2::as_s2_geography(pts[!onLand]), land$coast)) / 1000
  }
  km
}

# Records the rule must keep: valid land localities that the shoreline dataset
# places in water. Matched on sourceUniqueID; one row per record with the
# reason, so the list is the documentation.
#   Barro Colorado Island, Panama (two Missouri Botanical Garden specimens of
#   V. tiliifolia, 1934 and 1970): the island lies in Gatun Lake, a freshwater
#   reservoir on the Panama Canal. GSHHG level 1 maps the canal and the lake as
#   sea and draws the island at 13.9 km2 (it is about 15.6 km2), which leaves
#   both points 1.05 to 1.10 km "offshore". Natural Earth has them on land.
#   Found in the trial of 1 Dec 2026 (work2026/geographyFilter/
#   oceanRuleAssessment_20261201.md).
oceanRuleExempt <- data.frame(
  taxon = c("Vitis tiliifolia", "Vitis tiliifolia"),
  sourceUniqueID = c("urn:catalog:MO:Tropicos:101835729", "urn:catalog:MO:Tropicos:1423535"),
  reason = "Barro Colorado Island, Gatun Lake (Panama): on land; the shoreline dataset maps the lake as sea",
  stringsAsFactors = FALSE
)

# drop points more than maxKm from land; the dropped points are written to
# removedPath (always, so an empty file records that the rule ran). Records
# listed in `exempt` (sourceUniqueID) are kept whatever their distance.
applyOceanRule <- function(speciesPoints, land, maxKm = 1, removedPath = NULL,
                           exempt = oceanRuleExempt$sourceUniqueID) {
  km <- kmToLand(speciesPoints, land)
  id <- if ("sourceUniqueID" %in% names(speciesPoints)) speciesPoints$sourceUniqueID else rep(NA_character_, nrow(speciesPoints))
  kept <- km > maxKm & !is.na(id) & id %in% exempt
  drop <- km > maxKm & !kept
  if (!is.null(removedPath)) {
    removed <- sf::st_drop_geometry(speciesPoints[drop, ])
    xy <- sf::st_coordinates(speciesPoints[drop, ])
    removed$longitudePoint <- xy[, 1]
    removed$latitudePoint <- xy[, 2]
    removed$kmToLand <- round(km[drop], 2)
    readr::write_csv(removed, removedPath)
  }
  message(speciesPoints$taxon[1], ": ocean rule (", maxKm, " km) removed ", sum(drop), " of ", length(drop), " points",
          if (any(kept)) paste0("; ", sum(kept), " kept by exemption (", paste(round(km[kept], 2), collapse = ", "), " km)") else "")
  speciesPoints[!drop, ]
}
