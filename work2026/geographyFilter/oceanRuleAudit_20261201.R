# Which taxa would the ocean rule touch?
#
# For every gap taxon, read the points of its current source run (after the
# state filter), measure each point's distance to land with the same function
# the driver uses (R2/dataProcessing/oceanFilter.R; GSHHG full-resolution
# shoreline) and count the points beyond the threshold, and how many of those
# are presence rows of the fitted model. The distance to the Natural Earth
# 1:10m coastline is kept beside it: that coarser layer was used for the first
# count sent to the reviewer on 25 Nov 2026 and overstates the offshore points
# because it does not draw barrier islands or the Florida Keys.
#
# Run from the repo root:  Rscript work2026/geographyFilter/oceanRuleAudit_20261201.R [ruleKm]
# Outputs (this folder): oceanRule_points_20261201.csv, oceanRule_byTaxon_20261201.csv

suppressPackageStartupMessages({library(sf); library(dplyr); library(readr); library(stringr)})
options(width = 220)
args <- commandArgs(trailingOnly = TRUE)
ruleKm <- if (length(args) >= 1) as.numeric(args[1]) else 1
outDir <- "work2026/geographyFilter"

source("R2/summarize/aggregateRuns.R")
source("R2/dataProcessing/oceanFilter.R")
st <- taxonomyUpdateStatus
gap <- read_csv("data/New World Vitis.csv", col_types = cols(.default = "c"), show_col_types = FALSE) |>
  filter(`Include in gap analysis?` == "Y") |> pull(`Scientific Name`) |> sort()
land <- oceanLandLayer("gshhg")
landNE <- oceanLandLayer("naturalearth")

pts <- list()
for (t in gap) {
  status <- if (t %in% names(st$updatedRun)) "updated" else "unchanged"
  run <- if (status == "updated") st$updatedRun[[t]] else "run08282025_1k"
  f <- file.path("data/Vitis", t, run, "occurances/spatialData.gpkg")
  if (!file.exists(f)) next
  p <- st_read(f, quiet = TRUE)
  if (nrow(p) == 0) next
  km <- kmToLand(p, land)
  kmNE <- kmToLand(p, landNE)
  cc <- st_coordinates(p)
  # presence rows of the model data (points that carried climate values and survived thinning)
  inModel <- rep(NA, nrow(p))
  mf <- file.path("data/Vitis", t, run, "occurances/allmodelData.csv")
  if (file.exists(mf)) {
    m <- read_csv(mf, show_col_types = FALSE) |> filter(presence == 1)
    xy <- str_match(m$geometry, "c\\(([-0-9.]+), ([-0-9.]+)\\)")
    key <- paste(round(as.numeric(xy[, 2]), 4), round(as.numeric(xy[, 3]), 4))
    inModel <- paste(round(cc[, 1], 4), round(cc[, 2], 4)) %in% key
  }
  pts[[t]] <- tibble(taxon = t, status = status, run = run, longitude = cc[, 1], latitude = cc[, 2],
                     state = p$state, iso3 = p$iso3, type = p$type, databaseSource = p$databaseSource,
                     institutionCode = p$institutionCode, yearRecorded = as.character(p$yearRecorded),
                     sourceUniqueID = as.character(p$sourceUniqueID), kmToLand = round(km, 3), kmToLand_naturalEarth = round(kmNE, 3), inModel = inModel)
}
P <- bind_rows(pts)
byTaxon <- P |> group_by(taxon, status, run) |>
  summarise(pointsMapped = n(), offLand = sum(kmToLand > 0), beyondRule = sum(kmToLand > ruleKm),
            beyondRule_G = sum(kmToLand > ruleKm & type == "G"), beyondRule_inModel = sum(kmToLand > ruleKm & inModel %in% TRUE),
            beyond5km = sum(kmToLand > 5), farthestKm = round(max(kmToLand), 1),
            beyondRule_naturalEarth = sum(kmToLand_naturalEarth > ruleKm), .groups = "drop")
write_csv(filter(P, kmToLand > 0 | kmToLand_naturalEarth > 0), file.path(outDir, "oceanRule_points_20261201.csv"))
write_csv(byTaxon, file.path(outDir, "oceanRule_byTaxon_20261201.csv"))
cat("rule:", ruleKm, "km\n")
print(filter(byTaxon, offLand > 0), n = 50)
cat("totals\n"); print(colSums(byTaxon[, c(4:9, 11)]))
