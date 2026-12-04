# Corrigendum notes: methods changes in the 2026 taxonomy update

One dated entry per change to how a result is produced. Each says what changed, which taxa it touches, and what in the
published methods it affects. Appended as work proceeds. Record-level taxonomy decisions themselves live in
`work2026/taxaReviewAnne/` (the reviewer's workbook and `reviewDecisions_20261019.md`); this file tracks only what the
paper's methods text has to say differently.

## 2026-09-16: concept definitions moved to the project taxonomy sheet

- **What changed.** Each gap taxon's concept is now defined by the "Names to include" and "Names to exclude" columns of the
  New World Vitis sheet, pulled at the start of preprocessing, with GBIF names parsed from the verbatim and interpreted
  name fields together (`nameSource = "combined"`). The published build matched GBIF's interpreted name only.
- **Taxa touched.** Every taxon whose records moved between concepts: cinerea to berlandieri, baileyana, simpsonii;
  rotundifolia to munsoniana; aestivalis to lincecumii, rufotomentosa; plus synonym additions and removals across 20 taxa.
  The reviewer (Anne) signed off every concept split on 2026-10-19.
- **Methods text affected.** The taxonomic framework and data cleaning paragraph: how names were assigned to concepts, and
  that the elevated taxa (berlandieri, baileyana, simpsonii, munsoniana, lincecumii, rufotomentosa) are treated as species
  following the project sheet rather than FNA's varietal ranks.

## 2026-10-19: hybrid formulas with authorship or a cultivar before the "x"

- **What changed.** The name parser treats a standalone " x " anywhere after the binomial as a hybrid formula
  ("Vitis aestivalis Michx. x V. vulpina L.", "Muscadinia rotundifolia cv. Yuga x Carlos"); such records go to no concept.
  Previously only a bare "Vitis riparia x Vitis rupestris" was caught. 98 GBIF rows change, all crosses.
- **Taxa touched.** aestivalis (6 records fewer), labrusca (2), rotundifolia (1).
- **Methods text affected.** Data cleaning: the statement that hybrid formulas were excluded from parental taxa now holds
  for all spellings.

## 2026-10-19: state-level range lists for the six elevated taxa, from sources other than FNA

- **What changed.** The published run filtered US, Mexican and Canadian points against the state list in FNA for taxa FNA
  treats as species. The six elevated taxa have no FNA list, so under the corrected taxonomy their out-of-range points
  (notably UC Davis vineyard vouchers for simpsonii and munsoniana) would reach the model unfiltered. Lists were added to
  `data/source_data/FNA_stateClassification.csv` (new `source` and `dateAdded` columns record where each list came from):
  rufotomentosa and lincecumii from Weakley's Flora of the Southeastern US as stated by the reviewer; munsoniana from FNA's
  own row for var. munsoniana; simpsonii and baileyana from the NatureServe distribution on the project sheet (reviewer
  asked to confirm against Weakley). Berlandieri keeps no list, as in the published run, because a US-only list would drop
  its Mexican range. The filter code itself is unchanged.
- **Taxa touched.** rufotomentosa, lincecumii, munsoniana, simpsonii, baileyana.
- **Accepted** by the project lead on 2026-10-19 after the first run (run10192026_1k). Points removed against the
  previous run: simpsonii 19 (Maryland 7, Louisiana 6, Texas 3, California, DC, Missouri; the 31 Davis vouchers share one
  coordinate), lincecumii 10 (including 4 in Coahuila and Nuevo León, since neither Weakley nor NatureServe gives the taxon
  a Mexican range), baileyana 6, rufotomentosa 4, munsoniana 2. Every SDM passed the robustness rule; rufotomentosa, which
  failed it on the September draft, passes with the filtered points.
- **Methods text affected.** The sentence describing the FNA state filter needs to name the additional sources
  (Weakley; NatureServe; FNA at varietal rank) for these five taxa.

## 2026-10-19: variety-level names in V. aestivalis

- **What changed.** Following the reviewer: "Vitis bicolor" (87 records, three spellings) is included in
  V. aestivalis var. bicolor; the 9 records named "Vitis argentifolia" (species rank) are removed from the variety and kept
  at species level, where FNA places them. The 400 records named "Vitis aestivalis var. argentifolia" stay with var.
  bicolor, as in the published run (an earlier draft of this entry had them leaving too; corrected 2026-10-19 after the
  first build showed the variety losing 412 records).
- **Taxa touched.** aestivalis var. bicolor (1,412 published, 1,496 now); aestivalis (pooled model only).
- **Methods text affected.** None beyond the sheet-based concept definition above; the supplementary synonym table.

## 2026-10-19: known limitation left in place, germplasm accessions republished on GBIF typed as herbarium records

- **What it is.** GBIF dataset 07044577 (the global crop wild relative occurrence database) republishes genebank
  accessions (Bioversity, USDA NPGS) as occurrences with basis of record "OCCURRENCE". The pipeline types every GBIF
  record that is not a living specimen as H, so these count as herbarium records, while the same accessions also enter as
  G through the direct GRIN, Genesys and WIEWS pulls. 41,499 Vitis records in the download, 90 percent without
  coordinates. The published build did the same.
- **Taxa touched.** All; the ex situ sampling score (SRSex) of every taxon with such records. Most visible for x champinii,
  where 135 of 192 records are these.
- **Decision.** Not changed in this update (no method revision on main). Recorded here for the next methods pass, and as a
  limitation statement for the corrigendum.

## 2026-10-20: which taxa were re-run, and a priority change that comes through the model

- **What changed.** With the review closed, 17 taxa were re-run on 19-20 Oct 2026 (run10192026_1k, input
  model_data20261019_2303.csv): the 12 whose record set changed with the final sheet edits and the 5 elevated taxa that
  received a state range list. The other 8 updated taxa keep an earlier run whose records are byte-identical to the final
  dataset (fingerprint check: acerifolia and shuttleworthii from 2 Oct; aestivalis var. aestivalis, martineziana,
  mustangensis, x champinii, x doaniana, x novae-angliae from the 16 Sept draft). The 15 unchanged taxa keep the published
  values. Every SDM in the update passes the robustness rule; no taxon uses the buffer fallback. Source run per taxon:
  `taxonomyUpdateStatus` in R2/summarize/aggregateRuns.R; the combined table is
  data/datasetsForPublication/gapAnalysisSummary_combined_20261020.csv.
- **Priority changes against the published table.** Two taxa change combined category: V. rotundifolia UP to HP (24.7 to
  28.1) and V. x champinii MP to HP (52.6 to 46.1). V. berlandieri changes its ex situ category (HP to UP, 46.7 to 23.0)
  while the combined class holds at HP. For rotundifolia the change comes through the model rather than the counts: the
  243 records that left for V. munsoniana (0.9 percent of the taxon) change the fitted SDM, whose range shrinks from
  761,860 to 651,963 km2 and from 18 to 17 ecoregions; the same nine germplasm accessions then cover 8 of 17 ecoregions
  instead of 6 of 18, so ERSex rises from 33 to 47 and FCSex from 12.0 to 17.0. The 16 Sept draft gave the same result to
  three decimals, so this is a stable consequence of the corrected concept under the published method, not run-to-run
  noise.
- **Methods text affected.** The results paragraph that lists priority categories, and a sentence in the corrigendum
  stating that re-fitted models can move a score through the predicted range even when the record change is small.

## 2026-11-13: two far-outlying V. berlandieri records removed at a co-author's query

- **What changed.** Reviewing the updated results, a co-author asked why the geographic filter had not removed a point
  near St. Louis and one in Baja California from V. berlandieri. Both records carried the name "Vitis berlandieri
  Planch." and sat under V. cinerea in the published dataset, where the US-only FNA state list of V. cinerea kept every
  Mexican cinerea record, and so these, out of the model; the review moved them to V. berlandieri, which has no state
  list (entry of 2026-10-19 above), so they reached a model for the first time. The St. Louis record is a 1906 MO
  specimen whose locality is "Missouri Botanical Garden", a cultivated plant; the Baja California record is a 1953 UC
  collection from the Santo Domingo River, which also enters twice without coordinates (UCJEPS). All four records are
  removed as the second rule of the documented preprocessing step (`preprocessing/functions/reviewRemovals.R`; removed
  rows in `data/processed_occurrence/removedByReview_20261113.csv`), giving `model_data20261113.csv` (113,392 records;
  every other taxon is record-for-record identical to the 22 Oct file). The taxon was re-run the same day as
  run11132026_1k (SDM passes the robustness rule; no buffer fallback).
- **Effect.** Records 1,371 to 1,367 (626 with coordinates). The natural area loses the two ecoregions only those points
  reached (Ozarks; California South Coast): 21 to 19 ecoregions. Predicted range 352,132 to 251,893 km2. FCSex 23.0 to
  26.2, FCSin 39.1 to 35.9, FCSc mean 31.1 to 31.0; combined category HP throughout. The ex situ category returns to HP,
  as published (46.7), so the "HP to UP" ex situ change reported in the entry of 2026-10-20 no longer holds.
- **Still open.** The same mechanism admitted about 97 other formerly-cinerea Mexican records to V. berlandieri without
  any geographic screen (Jalisco 29, Veracruz 14, Michoacán 5, plus Chihuahua, Chiapas and others); the sheet gives the
  Mexican range only as "MEXICO". A Mexican state list for the taxon is a question for the reviewer; if one is adopted,
  it goes into `data/source_data/FNA_stateClassification.csv` with its source and the taxon is re-run again.
- **Methods text affected.** Data cleaning: the sentence on reviewer-requested removals (with the tiliifolia removal of
  2026-10-22) should name this one; the results paragraph on priority categories, where berlandieri's ex situ class is
  now unchanged from the published table.

## 2026-11-15: Maryland added to the V. rufotomentosa range list; the taxon moves to the buffer method

- **What changed.** A co-author asked why V. rufotomentosa's map showed no Maryland points when a Maryland botanist's
  collections were what prompted the correction. The records are in the dataset: six 2023 Eastern Shore sheets by
  C. T. Frye (NCU, TAWES, MARY; Idylwild Wildlife Management Area, Chesapeake State Forest, Route 50 west of Salisbury),
  all labelled V. rufotomentosa and recovered by the verbatim-name fix. The state range list adopted on 2026-10-19
  (Weakley: FL, GA, SC, NC) removed them before modelling; the reviewer had noted the taxon is "perhaps more widespread"
  and the 19 Oct message asked whether Maryland was plausible, without an answer. Maryland is now on the list
  (`data/source_data/FNA_stateClassification.csv`, source and date recorded) and the taxon was re-run on the same input
  (model_data20261113.csv) as run11152026_1k. Records unchanged (42; 20 with coordinates); modelled points 14 to 17
  (Florida 12, North Carolina 2, Maryland 3 after the 1 km thinning); the natural area gains the Chesapeake Bay Lowlands.
- **Effect.** The SDM on 17 points fails the published robustness rule (STAUC 0.22 against the 0.15 limit; ATAUC 0.78),
  so the result comes from the 50 km buffer method the methods text describes for such cases. It is the only taxon in
  the update on the buffer method; every model of the published run passed the rule, and so did the 14-point model of
  19 Oct (STAUC 0.10). Scores: FCSex 1.7 (unchanged; SRSex 5, no germplasm with coordinates), FCSin 36.3 to 43.5
  (SRSin 33 to 24, GRSin 8.8 to 7.0, ERSin 67 to 100 over 5 ecoregions), FCSc mean 19.0 to 22.6. Categories unchanged:
  UP / HP / UP. Area 17,942 to 59,479 km2 (buffer, not predicted range).
- **Methods text affected.** The state-list sentence (entry of 2026-10-19 above) gains Maryland for rufotomentosa with
  its source; the sentence on the robustness rule and buffer fallback now has one taxon to name; the results paragraph
  that says every model passed must be qualified.

## 2026-11-16: evaluation of the geographic filter and of reproducibility (no method change)

- **What was checked.** Why tomentosa differs from the published value with identical records (the published run was
  unseeded; the update's driver repeats exactly, verified by a scratch re-run), why the state filter never applied to
  berlandieri (FNA has no row for it, treating it as V. cinerea var. helleri), which 17 gap taxa run with no filter,
  where NatureServe is a hard filter (simpsonii and baileyana only, since 19 Oct), and what NatureServe would remove
  if applied to every taxon (86 points across 10 taxa, mostly states FNA lists and NatureServe does not). Full note
  with tables and the check script: `work2026/geographyFilter/geographyFilterEvaluation_20261116.md`.
- **Methods text affected.** Add to the methods: the published models were fitted without a fixed random seed, so a
  re-fit of a taxon with unchanged input gives slightly different variable selections and surfaces; the update fixes
  seeds and worker random streams, and its results repeat exactly. The range-filter sentence should say the lists are
  FNA's for the taxa FNA treats and, for the five elevated taxa, Weakley, FNA at varietal rank or NatureServe as
  recorded per taxon in the list file. Berlandieri's sentence depends on decision 2 of the note.
- **Decisions still open.** Published values for tomentosa and acerifolia; a range list for berlandieri (FNA var.
  helleri is the ready-made option); Weakley check of the simpsonii and baileyana lists.

## 2026-11-18: all-taxa products leave out the two species assessed through their varieties

- **What changed.** Every product summed or selected over taxa (the predicted richness map, the GA50 and ERS gap
  richness maps, the points- and richness-per-protected-area tables, the optimal protected-area selection) now stacks
  one layer per taxon and leaves out V. aestivalis and V. cinerea, whose records are the pooled records of their
  varieties (`genusLevelTaxa()` in R2/summarize/speciesRichnessMap.R, applied in generateRunSummaries() and in the
  dataset compile script). The published run stacked the pooled species beside their varieties: its richness map had
  38 layers (the caption said 36), and cells where a species and one of its varieties both predicted presence were
  counted twice (3.1 million of 7.9 million cells with any richness; the maximum of 10 came only from such cells, 9
  without them). The ERS gap richness maps were already free of the pooled species, by a file-matching accident the
  code now states explicitly; the species lists written beside them named the pooled species anyway. Per-taxon results
  are untouched. Decision by the core team on the Correction draft (co-author comment, 2026-11-18).
- **Taxa touched.** None individually. All-taxa layers and tables: 37 taxa (36 SDMs, V. jaegeriana, V. rubriflora and
  V. rufotomentosa by the 50 km buffer); V. novogranatensis has no georeferenced record and is in no map.
- **Methods text affected.** The description of the richness and gap-richness maps and of the protected-area summaries
  should state that species with assessed varieties are represented by the varieties only. Figure 1 caption: 37 taxa,
  not 36 models. The published Figures 1 and 4 and SI pages 9 to 11 therefore change for this reason as well as for
  the taxonomy.
- **Size of the effect on SI page 10** (maximum predicted richness per WDPA polygon, 66,535 rows; script
  `work2026/figureData/sheet10Decomposition.R`, output `sheet10Decomposition_20261118.txt`). Published to published
  with the pooled layers removed: 18,718 polygons change, all downward, maximum 10 to 9. Published to the 15 Nov table
  (taxonomy only): 9,539 change, 5,419 up and 4,120 down, maximum stays 10. Published to the 18 Nov table (both):
  18,601 change, 1,390 up and 17,211 down, maximum 9 (19 polygons). Between the two genus-level tables (taxonomy
  alone, correctly counted): 9,711 change, 5,098 up and 4,613 down. The points-per-polygon table loses 172 polygons
  whose only records were the pooled species' own (2,887 to 2,715 polygons with points). The optimal protected-area
  selection (greedy) changes almost entirely with either input change, 6 areas in common with the published 17.
- **Protected-area layer.** WDPA polygons coded fully marine (MARINE = 2) are excluded and terrestrial (0) and
  coastal (1) polygons kept, in the rasterized layer behind the in situ scores and in the polygon tables alike
  (published preprocessing, unchanged). Coastal polygons are 2,165 of the 58,299 in the layer; 242 of them have a
  predicted richness above 0 (maximum 9). The compact 7,900-row table shipped as "sheet 9" in packages before 18 Nov
  came from one of the three WDPA download parts only (`wdpa_1.gpkg`) and is not a published page; the published
  pages 9 and 10 are the all-polygon tables.

## 2026-12-01: V. berlandieri receives a state range list (FNA, under V. cinerea var. helleri)

- **What changed.** The reviewer, checking the corrected maps, pointed to V. berlandieri points outside Texas and
  north-eastern Mexico and quoted FNA's range for the name FNA treats the taxon under, V. cinerea var. helleri: "Tex.;
  Mexico (Coahuila, Nuevo León, Tamaulipas)" (email of 2026-11-25). The taxon had run without a list in the published
  analysis and in the update so far (entries of 2026-10-19, 2026-11-13 and 2026-11-16). That list is now its row in
  `data/source_data/FNA_stateClassification.csv` (source and date recorded; project decision 2026-12-01) and the taxon
  was re-run on the same input (`model_data20261113.csv`) as run12012026_1k. The filter code is unchanged. Records are
  unchanged (1,367; 626 with coordinates), since the state filter acts on the mapped points and not on the record
  counts; mapped and modelled points 515 to 440 (Texas 383, Tamaulipas 25, Nuevo León 18, Coahuila 14). The 75 points
  dropped are Jalisco 29, Veracruz 14, San Luis Potosí 7, Michoacán 5, Durango 3, Puebla 3, Querétaro 3, Chihuahua 2,
  Colima 2, Hidalgo 2, Oklahoma 2 and one each in Chiapas, Nayarit and Zacatecas; none is a germplasm accession (all
  62 mapped G points are in Texas or the three listed Mexican states). This closes the "still open" item of the
  2026-11-13 entry. The two records removed by hand on 13 Nov (Missouri Botanical Garden, Baja California) also fall
  outside the list; their removal rule stays in place, so they remain out of the record count as well.
- **Effect.** SDM passes the robustness rule (ATAUC 0.96, STAUC 0.016). Natural area 19 to 9 ecoregions; predicted
  range 251,893 to 166,777 km2 over 7 ecoregions (18 before). Ex situ: SRSex 17.8 (unchanged), GRSex 32.9 to 49.4,
  ERSex 27.8 to 71.4 (the same germplasm now covers 5 of 7 ecoregions instead of 5 of 18), FCSex 26.2 to 46.2. In
  situ: SRSin 11.4 to 9.9, GRSin 7.4 to 6.8, ERSin 88.9 to 85.7, FCSin 35.9 to 34.1. FCSc mean 31.0 to 40.2. All
  three categories stay HP. Against the published table (FCSex 46.7, FCSin 25.8, FCSc mean 36.3, HP) the ex situ
  score is now nearly unchanged and the in situ score higher.
- **Methods text affected.** The range-filter sentence: V. berlandieri is filtered with FNA's list for V. cinerea
  var. helleri. The sentence drafted on 16 Nov for the case "no list is adopted" is no longer needed. The results
  paragraph on priority categories is unaffected (HP throughout).
- **Not yet rebuilt.** The aggregate folder, the all-taxa layers, the SI and figure packages, the team status note and
  the website pages still carry run11132026_1k for this taxon; they are rebuilt once, after the team decides on the
  ocean rule (trial runs of 2026-12-01, `work2026/geographyFilter/`).

## 2026-12-02: trial of an ocean rule for points in open water (no method change; decision with the partners)

- **What was tried.** A reviewer asked about occurrence points in the sea (email of 2026-11-25). A point outside every
  state polygon keeps the state written on its record and so passes the state filter. The trial drops a point more
  than 1 km (geodesic) from the nearest land of the GSHHG 2.3.7 full-resolution shoreline (Wessel and Smith 1996),
  after the state filter (`R2/dataProcessing/oceanFilter.R`; driver switch `oceanRuleKm`, off by default, which is the
  published method). 65 points in 11 taxa qualify, none a germplasm accession; 4 carry climate values and reach a
  model (V. rotundifolia 2, V. tiliifolia 2). The count given on 25 Nov (about 175 to 182 points) used the Natural
  Earth 1:10m coastline, which omits barrier islands and the Florida Keys.
- **Runs.** The 11 taxa were run with the rule on as run12012026_ocean_1k, from the same input
  (`model_data20261113.csv`) and seed as their current results; V. bourgaeana, whose current result is the unseeded
  published run, also without the rule as run12012026_base_1k. These runs are not registered in
  `taxonomyUpdateStatus` and feed no table or package. V. rotundifolia was run on 2 Dec: its first attempt ran out
  of memory because the shoreline layer stayed in the session through variable selection; the driver now reads the
  layer inside the ocean step and releases it (peak 44 GB of 48 on the repeat).
- **Effect.** No priority category changes. Seven taxa are identical to the last decimal. Largest change in a final
  score: V. tiliifolia FCSin 53.61 to 53.54. V. rotundifolia: FCSex 16.96 to 16.95, FCSin 39.31 to 39.29, FCSc mean
  28.13 to 28.12, modelled range 651,964 to 654,631 km2; its two in-model points are iNaturalist observations 11 and
  13 km from shore in Lake Pontchartrain. The two V. tiliifolia in-model points are on Barro Colorado Island, Panama,
  where the shoreline dataset treats Gatun Lake as sea: valid records, to be exempted if the rule is adopted.
  V. shuttleworthii (FCSin -0.04) and V. labrusca (FCSin +0.005) change although their model points do not: the
  background sample shifts when the point set changes (the thinning call in `generateModelData()` uses a
  point-dependent amount of the random stream before the background is drawn).
- **Status.** Not adopted and not rejected: the assessment for the partners is
  `work2026/geographyFilter/oceanRuleAssessment_20261201.md` (workbook `oceanRuleEffect_20261201.xlsx`). Both versions
  of the 11 taxa are kept so either can be built. The rebuild of the aggregate, packages, status note and website
  waits for that decision.

## 2026-12-04: ocean rule adopted; mapped points more than 1 km from land are dropped

- **What changed.** The rule tried on 1 and 2 Dec (entry above) is adopted (project decision 2026-12-04): after the
  state filter, a mapped point more than 1 km (geodesic) from the nearest land of the GSHHG 2.3.7 full-resolution
  shoreline (Wessel and Smith 1996) is dropped (`R2/dataProcessing/oceanFilter.R`; driver default `oceanRuleKm = 1`
  from this date, `NULL` reproduces the published method). Like the state filter, it acts on the mapped points, not
  on the record counts, so record counts and SRS ex situ cannot change. 63 points leave the maps, in 11 taxa:
  V. rotundifolia 37, V. shuttleworthii 6, V. tiliifolia 4, V. aestivalis 3, V. bourgaeana 3, V. vulpina 3,
  V. labrusca 2, V. simpsonii 2, V. cinerea 1, V. munsoniana 1, V. riparia 1. None is a germplasm accession. Two were
  used by a model (V. rotundifolia, iNaturalist observations 11 and 13 km from shore in Lake Pontchartrain); the
  other 61 fall outside the climate rasters. The remaining 29 gap taxa have no such point.
- **One exemption.** Two Missouri Botanical Garden specimens of V. tiliifolia from Barro Colorado Island, Panama
  (1934, 1970) are kept: the island lies in Gatun Lake, which the shoreline dataset maps as sea and which leaves the
  points 1.05 and 1.10 km "offshore". The exemption is a list of record identifiers with the reason
  (`oceanRuleExempt` in the same file).
- **Runs.** The nine updated taxa other than V. tiliifolia take their trial runs (run12012026_ocean_1k, same records
  and seed as the runs they supersede: run10192026_1k for eight, run10022026_1k for V. shuttleworthii). V. tiliifolia
  was run again with the exemption (run12042026_ocean_1k); it reproduces its 22 Oct result in every score and raster
  and differs only in the four mapped points dropped. V. bourgaeana is in the unchanged group and keeps its published
  values (its seeded runs with and without the rule, run12012026_base_1k and run12012026_ocean_1k, are identical);
  its three points are taken off the copy of its mapped points in the aggregate folder and off the maps of its
  summary document (`buildAggregateRun()`, `utilities/removeMapPointsFromSummary.py`), nothing else in its
  published material is touched.
- **Effect.** No priority category changes. Three taxa change in the results table, all at the second decimal:
  V. rotundifolia FCSex 16.96 to 16.95, FCSin 39.31 to 39.29, FCSc mean 28.13 to 28.12 (predicted range 651,964 to
  654,631 km2; 17 ecoregions, 8 with germplasm, as before); V. shuttleworthii FCSin 45.46 to 45.43, FCSc mean 22.94
  to 22.92; V. labrusca FCSex 10.89 to 10.90, FCSin 38.04 to 38.05, FCSc mean 24.47 to 24.47. In the last two the
  modelled points are the same with and without the rule: the change is the background sample, which shifts when the
  point set changes (entry above; `~/work/sdm_gapAnalysis/docs/method_tests.md`, finding 7). The other eight taxa,
  V. tiliifolia included, are identical to their previous results.
- **Methods text affected.** The range-filter sentence gains the rule and its data source: occurrence points more
  than 1 km from land (GSHHG full-resolution shoreline, version 2.3.7; Wessel and Smith 1996) were removed, apart
  from two records on an island in a freshwater reservoir that the shoreline data map as sea. Reference to add:
  Wessel P, Smith WHF (1996) A global, self-consistent, hierarchical, high-resolution shoreline database. Journal of
  Geophysical Research 101: 8741-8743.
- **Rebuilt.** Aggregate folder, combined table (`gapAnalysisSummary_combined_20261204.csv`), all-taxa layers,
  five-size buffer table (12 taxa recomputed: these 11 and V. berlandieri, whose table rows still came from its
  13 Nov run), SI and figure packages of 4 Dec 2026, team status note of 4 Dec, and the website documents of the 11
  taxa and the two all-taxa pages. This build is also the first package to carry the V. berlandieri state range list
  (entry of 2026-12-01).
