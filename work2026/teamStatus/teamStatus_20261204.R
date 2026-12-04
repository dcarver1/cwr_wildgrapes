# work2026/teamStatus/teamStatus_20261204.R
# State of the 2026 taxonomy update for the project team, version of 4 Dec 2026: the 15 Nov state plus the two changes
# made after the reviewer's query of 25 Nov 2026 on the corrected maps: V. berlandieri received a state range list
# (FNA's list for V. cinerea var. helleri; re-run 1 Dec), and the ocean rule was adopted (mapped points more than 1 km
# from land are dropped; the ten updated taxa with such points take their run with the rule on, V. bourgaeana keeps
# its published values and loses three points from its map).
# One row per gap taxon: which result it carries, where it comes from, how it compares with the published table,
# and what (if anything) could still change.
#   Rscript work2026/teamStatus/teamStatus_20261204.R [date YYYYMMDD] [combined-table date YYYYMMDD]
# Inputs
#   data/datasetsForPublication/gapAnalysisSummary_combined_<tableDate>.csv  (aggregateRuns(), one row per gap taxon)
#   data/datasetsForPublication/gapAnalysisSummary-sheet6.csv                (published table of record)
#   work2026/teamStatus/anneOpenRecords_<date>.csv                            (reviewer decisions per taxon)
#   work2026/rerun/rerunGroups_20261019.csv                                   (why each taxon was or was not re-run)
#   data/processed_occurrence/removedByReview_20261113.csv                    (reviewer- and co-author-requested removals)
#   data/Vitis/runAggregate2026_1k/aggregateSources.csv                       (mapped points removed by the ocean rule, per taxon)
# Outputs: work2026/teamStatus/teamStatus_<date>.xlsx and .csv
suppressPackageStartupMessages({library(dplyr); library(readr); library(stringr); library(tidyr); library(openxlsx)})
args <- commandArgs(trailingOnly = TRUE)
d  <- if (length(args) >= 1) args[1] else format(Sys.Date(), "%Y%m%d")
td <- if (length(args) >= 2) args[2] else "20261204"
comb <- read_csv(sprintf("data/datasetsForPublication/gapAnalysisSummary_combined_%s.csv", td), show_col_types = FALSE)
pub  <- read_csv("data/datasetsForPublication/gapAnalysisSummary-sheet6.csv", show_col_types = FALSE)
rev  <- read_csv(sprintf("work2026/teamStatus/anneOpenRecords_%s.csv", d), show_col_types = FALSE) |>
  transmute(ID, reviewRows, agree, disagree, settledByProject, open, settledNames, nonTaxonomic)
grp  <- read_csv("work2026/rerun/rerunGroups_20261019.csv", show_col_types = FALSE) |>
  transmute(ID = taxon, rerunGroup = group, rerunReason = reason, stateListSource)
rem  <- read_csv("data/processed_occurrence/removedByReview_20261113.csv", show_col_types = FALSE) |>
  count(ID = taxon, name = "removedByReviewer")
ocean <- read_csv("data/Vitis/runAggregate2026_1k/aggregateSources.csv", show_col_types = FALSE) |>
  transmute(ID = taxon, oceanPointsRemoved = oceanRemoved)
# the run each ocean-rule run replaced (same records, same seed, rule off)
oceanRuns <- c("run12012026_ocean_1k", "run12042026_ocean_1k")

pubS <- pub |> transmute(ID, pub_records = `Total Records`, pub_coords = `Records with coordinates`,
                         pub_FCSex = `FCS exsitu score`, pub_FCSex_cat = `FCSex priority category`,
                         pub_FCSin = `FCS insitu score`, pub_FCSin_cat = `FCSin priority category`,
                         pub_FCSc = `FCSc mean`, pub_FCSc_cat = `FCS mean priority category`)
status <- comb |> transmute(ID, status, sourceRun, records = `Total Records`, coords = `Records with coordinates`, G = `Total G records`, H = `Total H Records`,
                            SRSex = `SRS exsitu`, GRSex = `GRS exsitu`, ERSex = `ERS exsitu`, FCSex = `FCS exsitu score`, FCSex_cat = `FCSex priority category`,
                            SRSin = `SRS insitu`, GRSin = `GRS insitu`, ERSin = `ERS insitu`, FCSin = `FCS insitu score`, FCSin_cat = `FCSin priority category`,
                            FCSc = `FCSc mean`, FCSc_cat = `FCS mean priority category`) |>
  left_join(pubS, by = "ID") |> left_join(rev, by = "ID") |> left_join(grp, by = "ID") |> left_join(rem, by = "ID") |> left_join(ocean, by = "ID") |>
  mutate(across(c(reviewRows, agree, disagree, settledByProject, open, nonTaxonomic, removedByReviewer, oceanPointsRemoved), ~ coalesce(.x, 0)),
         oceanRule = case_when(sourceRun %in% oceanRuns ~ "run with the rule on",
                               oceanPointsRemoved > 0 ~ "published values; points taken off the map",
                               TRUE ~ "no point more than 1 km from land"),
         rerunGroup = case_when(ID == "Vitis tiliifolia" ~ "C: records removed after the review",
                                ID == "Vitis berlandieri" ~ "C: records removed after the review; B: geography",
                                sourceRun == "run11152026_1k" ~ "B: geography", TRUE ~ rerunGroup),
         rerunReason = case_when(ID == "Vitis tiliifolia" ~ "records removed at the reviewer's request (2026-10-22); re-run; run again with the ocean rule (2026-12-04)",
                                 ID == "Vitis berlandieri" ~ "two far-outlying points (and the coordinate-less duplicates of one) removed after a co-author query (2026-11-13); state range list added at the reviewer's request (2026-12-01); re-run",
                                 sourceRun == "run11152026_1k" ~ "Maryland added to the state range list after a co-author query (2026-11-15); records unchanged; re-run",
                                 sourceRun %in% oceanRuns ~ paste0(rerunReason, "; run again with the ocean rule (2026-12-01/02), records unchanged"),
                                 TRUE ~ rerunReason),
         stateListSource = case_when(sourceRun == "run11152026_1k" ~
                                       "Weakley (via the reviewer, 2026-10-19: FL, GA, SC, NC) plus Maryland (2026-11-15, project decision: C. T. Frye's 2023 Eastern Shore collections labelled V. rufotomentosa; reviewer had noted 'perhaps more widespread')",
                                     ID == "Vitis berlandieri" ~
                                       "FNA, under V. cinerea var. helleri, the name FNA treats the taxon under: Texas; Mexico (Coahuila, Nuevo León, Tamaulipas). Adopted at the reviewer's request (email of 2026-11-25; project decision 2026-12-01)",
                                     TRUE ~ stateListSource),
         records_vs_published = records - pub_records, FCSex_vs_published = round(FCSex - pub_FCSex, 2), FCSin_vs_published = round(FCSin - pub_FCSin, 2),
         FCSc_vs_published = round(FCSc - pub_FCSc, 2),
         # a taxon the published table could not score (no coordinates, no model) counts as a change when it is scored now
         categoryChanged = case_when(is.na(FCSc_cat) ~ NA, is.na(pub_FCSc_cat) ~ TRUE, TRUE ~ FCSc_cat != pub_FCSc_cat),
         componentChanged = (!is.na(FCSex_cat) & coalesce(FCSex_cat != pub_FCSex_cat, TRUE)) | (!is.na(FCSin_cat) & coalesce(FCSin_cat != pub_FCSin_cat, TRUE)),
         resultFrom = case_when(
           status == "unchanged" ~ "Published run; published table values.",
           sourceRun == "run11152026_1k" ~ "Re-run 15 Nov 2026 on the same records with Maryland added to the state range list (3 Maryland points enter the model); the SDM fails the robustness rule, so the result comes from the 50 km buffer method.",
           sourceRun == "run12012026_1k" ~ "Re-run 1 Dec 2026 with the state range list FNA gives for V. cinerea var. helleri (Texas, Coahuila, Nuevo León, Tamaulipas): 515 mapped points become 440. Records as in the 13 Nov run, which had removed two far-outlying points (4 records) at a co-author's query.",
           sourceRun == "run12042026_ocean_1k" ~ "Run of 4 Dec 2026 with the ocean rule, on the records and seed of the 22 Oct run (which followed the reviewer's request to remove the California and Florida records, 26 records). Four mapped points more than 1 km from land are dropped, none of them in the model; two Barro Colorado Island records the shoreline data place in Gatun Lake are kept.",
           sourceRun == "run12012026_ocean_1k" & ID == "Vitis shuttleworthii" ~ "Run of 1 Dec 2026 with the ocean rule, on the records and seed of the 2 Oct run it replaces.",
           sourceRun == "run12012026_ocean_1k" & ID == "Vitis rotundifolia" ~ "Run of 2 Dec 2026 with the ocean rule, on the records and seed of the 19-20 Oct run it replaces.",
           sourceRun == "run12012026_ocean_1k" & rerunGroup == "B: geography" ~ "Run of 1 Dec 2026 with the ocean rule, on the records, state range list and seed of the 19-20 Oct run it replaces.",
           sourceRun == "run12012026_ocean_1k" ~ "Run of 1 Dec 2026 with the ocean rule, on the records and seed of the 19-20 Oct run it replaces.",
           sourceRun == "run10192026_1k" & rerunGroup == "B: geography" ~ "Re-run 19-20 Oct 2026 on the final records with a state range list added.",
           sourceRun == "run10192026_1k" ~ "Re-run 19-20 Oct 2026 on the final records.",
           sourceRun == "run10022026_1k" ~ "Re-run 2 Oct 2026 after the first sheet edits; records unchanged since (fingerprint check).",
           sourceRun == "run09162026_1k" ~ "Draft run of 16 Sept 2026 stands; records identical to the final dataset (fingerprint check)."),
         whatCouldChange = case_when(
           ID == "Vitis bourgaeana" ~ "Nothing. Published values stand. Three mapped points more than 1 km from land (Veracruz; none used by the model) are taken off its map; a pair of seeded runs with and without them gives identical results.",
           status == "unchanged" ~ "Nothing. No taxonomic record change; published values stand.",
           ID == "Vitis rotundifolia" ~ "The UP to HP change comes through the model, not the counts. The 243 records that left for V. munsoniana (0.9%) change the fitted SDM: the range shrinks from 761,860 to 654,631 km2 and from 18 to 17 ecoregions, and the same nine germplasm accessions now cover 8 of 17 ecoregions instead of 6 of 18, so ERSex rises from 33 to 47 and FCSex from 12.0 to 16.9. The ocean rule dropped 37 mapped points, two of them used by the model (Lake Pontchartrain); every score moved by 0.01.",
           ID == "Vitis tiliifolia" ~ "Four more US records (Illinois 1, Louisiana 1, two with no state) are with the reviewer; removing them would mean one more re-run and no category change is expected. The ocean rule drops four mapped points that no model used; the two Barro Colorado Island records it would also have dropped are valid and kept.",
           ID %in% c("Vitis simpsonii", "Vitis baileyana") ~ "State range list taken from NatureServe; the reviewer was asked to confirm it against Weakley. A different list would mean one more re-run.",
           ID == "Vitis lincecumii" ~ "Nothing expected. State list from Weakley (via the reviewer) removed 10 points, 4 of them in Coahuila and Nuevo Leon.",
           ID == "Vitis labrusca" ~ "Nothing expected. Four 'Vitis obovata' records (none with coordinates) are excluded; the reviewer was asked whether V. obovata Raf. should return. No effect on scores either way.",
           ID == "Vitis cinerea var. tomentosa" ~ "Team decision pending. Its 11 records are identical to the published set; the SRSin change (20 to 0) is a re-fit effect only (one protected point sits just below the new threshold, median 0.577 vs 0.584). Under the rule that published values stand where records did not change, it would move to the unchanged group (published FCSc 22.0, UP; category unaffected).",
           ID == "Vitis acerifolia" ~ "Team decision pending. Its record set is identical to the published one (the reviewer kept its 3 novomexicana records); the scores come from the 2 Oct re-run. Under the rule that published values stand where records did not change, it would move to the unchanged group (published 32.2, HP; category unaffected).",
           ID == "Vitis rufotomentosa" ~ "With the 3 Maryland points the 17-point SDM fails the robustness rule (STAUC 0.22 > 0.15), so this is the one taxon of the update on the 50 km buffer method, as the methods describe for such cases. Categories unchanged (UP / HP / UP). A list without Maryland (the 19 Oct state) gave a valid 14-point SDM and FCSc 19.0.",
           ID == "Vitis berlandieri" ~ "Nothing expected. The state range list closes the question of 15 Nov: the 75 mapped points outside Texas, Coahuila, Nuevo León and Tamaulipas (Jalisco 29, Veracruz 14, San Luis Potosí 7, Michoacán 5, Oklahoma 2, others) no longer reach the model. All three categories are HP, as published.",
           TRUE ~ "Nothing expected. Review complete; every record change carries a decision."),
         pooledNote = ifelse(ID %in% c("Vitis aestivalis", "Vitis cinerea"),
                             "Record counts pool the varieties (as the model does); the published table printed species-only counts, so the record delta is not like for like. Scores are comparable.", NA)) |>
  arrange(factor(status, levels = c("updated", "unchanged")),
          factor(sourceRun, levels = c("run12042026_ocean_1k", "run12012026_ocean_1k", "run12012026_1k", "run11152026_1k", "run10192026_1k", "run10022026_1k", "run09162026_1k", "run08282025_1k")), ID)

readme <- tibble(item = c("Purpose", "status = unchanged", "status = updated", "Source runs", "Published comparison", "Category changes tab", "Review columns", "Rerun columns", "Sources", "Open items"),
  text = c("One row per gap-analysis taxon: which result it carries, the run it comes from, the published value beside it, and what could still change. Version of 4 Dec 2026: the 15 Nov state plus the V. berlandieri state range list (re-run 1 Dec 2026) and the ocean rule (adopted 4 Dec 2026), both after the reviewer's query of 25 Nov 2026 on the corrected maps.",
           "No taxonomic record change from the review. Published values stand (run08282025_1k, with the published table taking precedence).",
           "Records changed with the review (closed 2026-10-19, every row decided) and the result comes from the run in sourceRun. A taxon was re-run only when its record fingerprint changed or a state range list was added (rerunGroups_20261019.csv); otherwise the earlier run whose records are identical to the final dataset stands. V. tiliifolia was re-run once more on 22 Oct 2026 after the reviewer asked for its California and Florida records to be removed; V. berlandieri on 13 Nov 2026 after two far-outlying points were removed at a co-author's query and on 1 Dec 2026 with the state range list FNA gives for V. cinerea var. helleri; V. rufotomentosa on 15 Nov 2026 after Maryland was added to its state range list. Ocean rule (adopted 4 Dec 2026): mapped points more than 1 km from land are dropped after the state filter; the ten updated taxa with such points take the run made with the rule on, from the same records and seed as the run it replaces (oceanRule and oceanPointsRemoved columns).",
           "run12042026_ocean_1k: 4 Dec 2026 on model_data20261113.csv, ocean rule on (tiliifolia only; two Barro Colorado Island records kept). run12012026_ocean_1k: 1-2 Dec 2026 on model_data20261113.csv, ocean rule on (9 taxa). run12012026_1k: 1 Dec 2026 on model_data20261113.csv (berlandieri only; state range list). run11152026_1k: 15 Nov 2026 on model_data20261113.csv (rufotomentosa only; buffer method). run10192026_1k: 19-20 Oct 2026 on model_data20261019_2303.csv (6 taxa). run10022026_1k: 2 Oct 2026 (acerifolia). run09162026_1k: 16 Sept draft (6 taxa with identical records). run08282025_1k: published.",
           "pub_* columns are the published table (gapAnalysisSummary-sheet6.csv); *_vs_published are current minus published.",
           "Every taxon whose combined or component category differs from the published table, including a taxon the published table could not score (blank pub_* columns: V. rufotomentosa had 2 records and no coordinates, so no model ran) that is scored now.",
           "reviewRows / agree / disagree / settledByProject / open: the reviewer's decisions on this taxon's record changes (taxonChangeRawData_20260924v2.xlsx). settledByProject = rows she marked Unclear or Review, settled by project decisions on 2026-10-19 (names in settledNames). nonTaxonomic = record differences outside the review. removedByReviewer = records deleted after the review closed, at the reviewer's request (tiliifolia) or a co-author's query (berlandieri) (removedByReview_20261113.csv).",
           "rerunGroup A: records changed; B: state range list added (stateListSource says where the list came from); C: records removed after the review closed (reviewer's request or co-author query); untouched: fingerprint identical to the source run. oceanRule: whether the taxon's result comes from a run with the ocean rule on, keeps published values with points taken off its map (V. bourgaeana), or has no point more than 1 km from land; oceanPointsRemoved is the number of mapped points dropped.",
           paste0("Combined table gapAnalysisSummary_combined_", td, ".csv from aggregateRuns(); review workbook taxonChangeRawData_20260924v2.xlsx; decisions reviewDecisions_20261019.md; removals removedByReview_20261113.csv; methods notes corrigendumNotes.md."),
           "One team decision: whether V. cinerea var. tomentosa and V. acerifolia, whose records are identical to the published set, keep their published values (unchanged group). The V. berlandieri question of 15 Nov is closed by its state range list. Three questions are with the reviewer: whether V. obovata Raf. belongs in labrusca (no coordinates, no score effect); whether the NatureServe state lists for simpsonii and baileyana agree with Weakley; and whether the four remaining US records of V. tiliifolia (IL, LA, two with no state) should also go. Three spellings in the state range lists match no state polygon (Quebec, D.C, Nuevo Leon), in the published run as well; correcting them would mean re-runs and is not done. None blocks the table."))
wb <- createWorkbook()
addTab <- function(n, x) { addWorksheet(wb, n); writeData(wb, n, x, headerStyle = createStyle(textDecoration = "bold")); freezePane(wb, n, firstRow = TRUE, firstCol = TRUE); setColWidths(wb, n, 1:ncol(x), "auto") }
addTab("Read me", readme); addTab("Status", status)
addTab("Category changes", status |> filter(categoryChanged %in% TRUE | componentChanged) |>
         select(ID, sourceRun, FCSex, pub_FCSex, FCSex_cat, pub_FCSex_cat, FCSin, pub_FCSin, FCSin_cat, pub_FCSin_cat, FCSc, pub_FCSc, FCSc_cat, pub_FCSc_cat, whatCouldChange))
saveWorkbook(wb, sprintf("work2026/teamStatus/teamStatus_%s.xlsx", d), overwrite = TRUE)
write_csv(status, sprintf("work2026/teamStatus/teamStatus_%s.csv", d), na = "")
options(width = 230)
cat("\n== status counts\n"); print(count(status, status, sourceRun, rerunGroup))
cat("\n== per taxon\n"); print(status |> select(ID, sourceRun, records, pub_records, records_vs_published, FCSc, pub_FCSc, FCSc_vs_published, FCSc_cat, pub_FCSc_cat, categoryChanged) |> as.data.frame(), right = FALSE, row.names = FALSE)
cat("\n== any category change (combined or component)\n"); print(status |> filter(categoryChanged %in% TRUE | componentChanged) |>
  select(ID, FCSex, pub_FCSex, FCSex_cat, pub_FCSex_cat, FCSin, pub_FCSin, FCSin_cat, pub_FCSin_cat, FCSc, pub_FCSc, FCSc_cat, pub_FCSc_cat) |> as.data.frame(), right = FALSE, row.names = FALSE)
