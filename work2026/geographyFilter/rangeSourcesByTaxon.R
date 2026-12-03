# One row per gap taxon, one column group per source of range information:
# the list the state filter reads, FNA, Weakley, NatureServe, with point counts.
# First built 25 Nov 2026 for the reviewer; rebuilt 1 Dec 2026 after V. berlandieri
# received its list. Needs the ocean audit of the same stamp
# (oceanRuleAudit_20261201.R) for the point counts.
# Run from the repo root:  Rscript work2026/geographyFilter/rangeSourcesByTaxon.R [stamp]
suppressPackageStartupMessages({library(dplyr); library(readr); library(stringr)})
source("R2/summarize/aggregateRuns.R"); st <- taxonomyUpdateStatus
args <- commandArgs(trailingOnly = TRUE)
stamp <- if (length(args) >= 1) args[1] else "20261201"
out <- "work2026/geographyFilter"
clean <- function(x) str_squish(str_remove(str_squish(x), ",$"))

sheet <- read_csv("data/New World Vitis.csv", col_types = cols(.default = "c"), show_col_types = FALSE) |>
  filter(`Include in gap analysis?` == "Y") |>
  transmute(taxon = `Scientific Name`,
            natureServe_distribution = str_squish(Distribution),
            natureServe_conceptReference = `NatureServe Concept reference`,
            relationshipToFNA = `Relationship to FNA`)

# 1. the list the filter reads
fl <- read_csv("data/source_data/FNA_stateClassification.csv", col_types = cols(.default = "c"), show_col_types = FALSE) |>
  transmute(taxon = recode(`Taxon Name`, "Vitis bloodworthii" = "Vitis bloodworthiana"),
            states = clean(`States from FNA`), src = source, dateAdded) |>
  mutate(hasList = !is.na(states) & states != "NA" & nchar(states) > 3,
         srcType = case_when(!hasList ~ NA_character_,
                             str_starts(src, "NatureServe") ~ "NatureServe",
                             str_starts(src, "Weakley") ~ "Weakley",
                             TRUE ~ "FNA"))
applied <- fl |> transmute(taxon,
  filterApplied = ifelse(hasList, "yes", "no"),
  filter_states = ifelse(hasList, states, NA),
  filter_source = srcType,
  filter_sourceDetail = ifelse(hasList & is.na(dateAdded), "FNA list of the published run", ifelse(hasList, src, NA)),
  filter_dateAdded = dateAdded)

# 2. FNA range per taxon (as held in the file, incl. rows under the FNA name of the concept)
fnaCol <- fl |> filter(hasList, srcType == "FNA") |> transmute(taxon, FNA_states = states, FNA_treatedAs = taxon)
fnaCol$FNA_treatedAs[fnaCol$taxon == "Vitis berlandieri"] <- "Vitis cinerea var. helleri"

# 3. Weakley ranges (review emails)
wk <- read_csv("work2026/taxaReviewAnne/reviewDecisions_20261019_rangeStatesProposed.csv", show_col_types = FALSE) |>
  filter(str_starts(source, "Weakley")) |> transmute(taxon, Weakley_states = states, Weakley_wording = source)
wk$Weakley_states[wk$taxon == "Vitis rufotomentosa"] <- paste0(wk$Weakley_states[wk$taxon == "Vitis rufotomentosa"], " (Maryland added 2026-11-15 on C. T. Frye's 2023 collections)")

# 4. points: mapped, outside NatureServe (16 Nov check), more than 1 km offshore (GSHHG shoreline)
pt <- read_csv(file.path(out, paste0("oceanRule_byTaxon_", stamp, ".csv")), show_col_types = FALSE) |>
  transmute(taxon, pointsMapped, pointsOffshoreOver1km = beyondRule)
ns <- read_csv("work2026/geographyFilter/natureServe_outside_byTaxon_20261116.csv", show_col_types = FALSE) |>
  transmute(taxon, pointsOutsideNatureServe = outside, outsideNatureServe_where = as.character(detail))
# the 16 Nov check predates the berlandieri list: its two Oklahoma points are now filtered out
ns$outsideNatureServe_where[ns$taxon == "Vitis berlandieri"] <- "none since the list of 1 Dec 2026 (16 Nov check: 2 in Oklahoma)"
ns$pointsOutsideNatureServe[ns$taxon == "Vitis berlandieri"] <- 0

res <- sheet |>
  mutate(status = ifelse(taxon %in% names(st$updatedRun), "updated", "unchanged"),
         sourceRun = ifelse(status == "updated", unname(st$updatedRun[taxon]), "run08282025_1k (published)")) |>
  left_join(applied, by = "taxon") |> left_join(fnaCol, by = "taxon") |> left_join(wk, by = "taxon") |>
  left_join(pt, by = "taxon") |> left_join(ns, by = "taxon") |>
  mutate(filterApplied = coalesce(filterApplied, "no"),
         nRangeSources = (!is.na(FNA_states)) + (!is.na(Weakley_states)) + (!is.na(natureServe_distribution) & natureServe_distribution != ""),
         natureServe_distribution = na_if(natureServe_distribution, "")) |>
  select(taxon, status, sourceRun, filterApplied, filter_source, filter_states, filter_sourceDetail, filter_dateAdded,
         FNA_states, FNA_treatedAs, relationshipToFNA, Weakley_states, Weakley_wording,
         natureServe_distribution, natureServe_conceptReference, nRangeSources,
         pointsMapped, pointsOutsideNatureServe, outsideNatureServe_where, pointsOffshoreOver1km) |>
  arrange(taxon)
write_csv(res, file.path(out, paste0("rangeSourcesByTaxon_", stamp, ".csv")), na = "")
if (requireNamespace("openxlsx", quietly = TRUE)) openxlsx::write.xlsx(res, file.path(out, paste0("rangeSourcesByTaxon_", stamp, ".xlsx")), freezePane = list(firstRow = TRUE, firstCol = TRUE))
options(width = 200)
print(count(res, filterApplied, filter_source)); print(count(res, nRangeSources))
print(res |> select(taxon, filterApplied, filter_source, nRangeSources, pointsMapped) , n = 40)
print(res |> filter(filterApplied=="no", nRangeSources==0) |> pull(taxon))
