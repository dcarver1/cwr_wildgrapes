# Effect of the ocean rule on the conservation scores.
#
# Compares, taxon by taxon, the trial run with the rule on
# (run12012026_ocean_1k) against the run the current result comes from
# (taxonomyUpdateStatus$updatedRun). Both sides use the same records and the
# same seeded driver, so any difference is the rule. A taxon whose current
# result is the published run (not seeded) is compared against a paired run
# without the rule, run12012026_base_1k.
#
# Run from the repo root:  Rscript work2026/geographyFilter/oceanRuleEffect_20261201.R
# Outputs (this folder): oceanRuleEffect_summary_20261201.csv (one row per taxon),
#   oceanRuleEffect_components_20261201.csv (every score component, long),
#   oceanRuleEffect_removedPoints_20261201.csv (the points the rule drops),
#   oceanRuleEffect_20261201.xlsx (the three tables plus the audit, one sheet each)

suppressPackageStartupMessages({library(sf); library(dplyr); library(readr); library(tidyr); library(stringr)})
options(width = 220)
outDir <- "work2026/geographyFilter"
oceanRun <- "run12012026_ocean_1k"
baseRun <- "run12012026_base_1k"
source("R2/summarize/aggregateRuns.R")
st <- taxonomyUpdateStatus

taxa <- basename(dirname(Sys.glob(file.path("data/Vitis", "*", oceanRun))))
taxa <- taxa[file.exists(file.path("data/Vitis", taxa, oceanRun, "gap_analysis/fcs_combined.csv"))]

rd <- function(taxon, run, file) {
  f <- file.path("data/Vitis", taxon, run, file)
  if (file.exists(f)) suppressWarnings(read_csv(f, show_col_types = FALSE)) else NULL
}
one <- function(taxon, run) {
  ex <- rd(taxon, run, "gap_analysis/fcs_ex.csv"); ins <- rd(taxon, run, "gap_analysis/fcs_in.csv")
  cb <- rd(taxon, run, "gap_analysis/fcs_combined.csv")
  si <- rd(taxon, run, "gap_analysis/srs_in.csv"); gi <- rd(taxon, run, "gap_analysis/grs_in.csv")
  ei <- rd(taxon, run, "gap_analysis/ers_in.csv"); ge <- rd(taxon, run, "gap_analysis/grs_ex.csv")
  ee <- rd(taxon, run, "gap_analysis/ers_ex.csv")
  ct <- rd(taxon, run, "occurances/counts.csv"); md <- rd(taxon, run, "occurances/modelDataSummary.csv")
  auc <- rd(taxon, run, "results/aucMetrics.csv"); fp <- rd(taxon, run, "occurances/inputFingerprint.csv")
  sp <- file.path("data/Vitis", taxon, run, "occurances/spatialData.gpkg")
  na <- file.path("data/Vitis", taxon, run, "results/naturalArea.gpkg")
  top <- rd(taxon, run, "occurances/topVariablesData.csv")
  num <- c(
    recordsTotal = ct$totalRecords, recordsWithCoordinates = ct$totalUseful, germplasmWithCoordinates = ct$totalGUseful,
    pointsMapped = if (file.exists(sp)) nrow(st_read(sp, quiet = TRUE)) else NA,
    pointsInModel = if (!is.null(md)) md$presenceRecords else NA,
    naturalAreaEcoregions = if (file.exists(na)) nrow(st_read(na, quiet = TRUE)) else NA,
    rangeArea_km2 = gi$SPP_AREA_km2, rangeEcoregions = ei$SPP_N_ECO,
    pointsInRange = si$NTOTAL, pointsInRangeProtected = si$ProTotal,
    SRSex = ex$SRS, GRSex = ex$GRS, ERSex = ex$ERS, FCSex = ex$FCS,
    SRSin = ins$SRS, GRSin = ins$GRS, ERSin = ins$ERS, FCSin = ins$FCS,
    FCSc_mean = cb$FCSc_mean,
    ATAUC = if (!is.null(auc)) auc$ATAUC else NA, STAUC = if (!is.null(auc)) auc$STAUC else NA)
  chr <- c(
    exSituCategory = ex$FCS_Score, inSituCategory = ins$FCS_Score, combinedCategory = cb$FCSc_mean_class,
    modelValid = if (!is.null(auc)) as.character(auc$Valid) else NA,
    inputMd5 = if (!is.null(fp)) fp$md5 else NA,
    predictors = if (!is.null(top)) paste(sort(setdiff(names(top), c("presence", "geometry"))), collapse = " ") else NA)
  list(num = num, chr = chr)
}

# model input of the two runs: are the presence rows the same, and how many
# background points do they share (the background draw shifts when the point
# set changes, even if no removed point carried climate values)
modelInput <- function(taxon, runA, runB) {
  a <- rd(taxon, runA, "occurances/allmodelData.csv"); b <- rd(taxon, runB, "occurances/allmodelData.csv")
  if (is.null(a) || is.null(b)) return(list(samePresence = NA, bgWithout = NA, bgShared = NA))
  list(samePresence = setequal(a$geometry[a$presence == 1], b$geometry[b$presence == 1]),
       bgWithout = sum(a$presence == 0),
       bgShared = length(intersect(a$geometry[a$presence == 0], b$geometry[b$presence == 0])))
}

rows <- list(); comp <- list(); removed <- list()
for (t in taxa) {
  status <- if (t %in% names(st$updatedRun)) "updated" else "unchanged"
  ref <- if (status == "updated") st$updatedRun[[t]] else baseRun
  if (!file.exists(file.path("data/Vitis", t, ref, "gap_analysis/fcs_combined.csv"))) { message("no reference run for ", t); next }
  a <- one(t, ref); b <- one(t, oceanRun)
  mi <- modelInput(t, ref, oceanRun)
  rm <- rd(t, oceanRun, "occurances/oceanRemoved.csv")
  nRemoved <- if (is.null(rm)) NA else nrow(rm)
  if (!is.null(rm) && nrow(rm) > 0) {
    removed[[t]] <- rm |> transmute(taxon = t, longitude = longitudePoint, latitude = latitudePoint, kmToLand,
                                     state = as.character(state), iso3 = as.character(iso3), type = as.character(type),
                                     databaseSource = as.character(databaseSource), institutionCode = as.character(institutionCode),
                                     yearRecorded = as.character(yearRecorded), sourceUniqueID = as.character(sourceUniqueID),
                                     localityInformation = as.character(localityInformation))
  }
  comp[[t]] <- tibble(taxon = t, component = names(a$num), withoutRule = unname(a$num), withRule = unname(b$num)) |>
    mutate(difference = withRule - withoutRule)
  rows[[t]] <- tibble(
    taxon = t, statusInUpdate = status, runWithoutRule = ref, runWithRule = oceanRun,
    sameRecords = identical(a$chr[["inputMd5"]], b$chr[["inputMd5"]]),
    pointsRemoved = nRemoved,
    pointsMapped_without = a$num[["pointsMapped"]], pointsMapped_with = b$num[["pointsMapped"]],
    pointsInModel_without = a$num[["pointsInModel"]], pointsInModel_with = b$num[["pointsInModel"]],
    samePresencePoints = mi$samePresence, backgroundPoints = mi$bgWithout, backgroundShared = mi$bgShared,
    samePredictors = identical(a$chr[["predictors"]], b$chr[["predictors"]]),
    modelValid_with = b$chr[["modelValid"]],
    FCSex_without = a$num[["FCSex"]], FCSex_with = b$num[["FCSex"]],
    FCSin_without = a$num[["FCSin"]], FCSin_with = b$num[["FCSin"]],
    FCSc_without = a$num[["FCSc_mean"]], FCSc_with = b$num[["FCSc_mean"]],
    exSitu_without = a$chr[["exSituCategory"]], exSitu_with = b$chr[["exSituCategory"]],
    inSitu_without = a$chr[["inSituCategory"]], inSitu_with = b$chr[["inSituCategory"]],
    combined_without = a$chr[["combinedCategory"]], combined_with = b$chr[["combinedCategory"]]) |>
    mutate(FCSex_change = FCSex_with - FCSex_without, FCSin_change = FCSin_with - FCSin_without,
           FCSc_change = FCSc_with - FCSc_without,
           categoryChange = exSitu_without != exSitu_with | inSitu_without != inSitu_with | combined_without != combined_with,
           anyScoreChange = abs(FCSex_change) > 1e-9 | abs(FCSin_change) > 1e-9)
}
summ <- bind_rows(rows); comp <- bind_rows(comp); removed <- bind_rows(removed)

# in-model flag for the removed points: presence rows of the reference model
if (nrow(removed) > 0) {
  removed$inModelWithoutRule <- NA
  for (t in unique(removed$taxon)) {
    ref <- summ$runWithoutRule[summ$taxon == t]
    m <- rd(t, ref, "occurances/allmodelData.csv")
    if (is.null(m)) next
    m <- filter(m, presence == 1)
    xy <- str_match(m$geometry, "c\\(([-0-9.]+), ([-0-9.]+)\\)")
    key <- paste(round(as.numeric(xy[, 2]), 4), round(as.numeric(xy[, 3]), 4))
    i <- removed$taxon == t
    removed$inModelWithoutRule[i] <- paste(round(removed$longitude[i], 4), round(removed$latitude[i], 4)) %in% key
  }
}

write_csv(summ, file.path(outDir, "oceanRuleEffect_summary_20261201.csv"))
write_csv(comp, file.path(outDir, "oceanRuleEffect_components_20261201.csv"))
write_csv(removed, file.path(outDir, "oceanRuleEffect_removedPoints_20261201.csv"))
audit <- file.path(outDir, "oceanRule_byTaxon_20261201.csv")
sheets <- list(summary = summ, components = comp, removedPoints = removed)
if (file.exists(audit)) sheets$auditAllTaxa <- read_csv(audit, show_col_types = FALSE)
openxlsx::write.xlsx(sheets, file.path(outDir, "oceanRuleEffect_20261201.xlsx"), firstRow = TRUE, colWidths = "auto")

print(summ |> select(taxon, runWithoutRule, sameRecords, pointsRemoved, pointsInModel_without, pointsInModel_with, samePresencePoints, backgroundShared, samePredictors,
                     FCSex_without, FCSex_with, FCSin_without, FCSin_with, FCSc_without, FCSc_with, categoryChange), n = 30)
print(comp |> filter(abs(difference) > 1e-9) |> mutate(across(c(withoutRule, withRule, difference), \(x) round(x, 3))), n = 200)
