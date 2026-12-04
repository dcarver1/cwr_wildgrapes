# Vitis gap analysis, 2026 taxonomy update: what changed for each taxon (4 Dec 2026)

This replaces the note of 15 Nov 2026. Two things are new, both answers to Anne's review of the corrected maps
(email of 25 Nov): V. berlandieri now has a state range list and was re-run on 1 Dec, and occurrence points in open
water are now removed (the "ocean rule", adopted 4 Dec). The figure and SI data packages of 4 Dec 2026
(`data/publicationUpdate_20261204.zip`, `data/datasetsForPublication_20261204.zip`) carry this state, and so do the
website documents of the 12 taxa concerned and the two all-taxa pages.

Companion files: `teamStatus_20261204.xlsx` (one row per gap taxon, current and published values side by side, the
reviewer's decisions, why it was or was not re-run, and what the ocean rule did), `taxonEffects_20261204.csv` (the
same, compact), `data/datasetsForPublication/gapAnalysisSummary_combined_20261204.csv` (the combined results table),
the aggregate run folder `data/Vitis/runAggregate2026_1k/`, and the occurrence dataset
`data/processed_occurrence/model_data20261113.csv` (113,392 records, unchanged since 13 Nov).

## Why the maps Anne saw still showed the old points

The public website did not update between 30 Oct and 3 Dec: every deploy after 30 Oct failed on GitHub (a change in
the build image), so the pages for V. berlandieri and V. rufotomentosa and the all-taxa pages stayed at their
30 Oct versions while the corrected ones sat in the repository. The V. berlandieri map on the site on 25 Nov
therefore still had the St. Louis and Baja California points removed on 13 Nov. The deploy was repaired on 3 Dec and
the site now shows the current documents.

## V. berlandieri: state range list (run12012026_1k)

FNA treats V. berlandieri as V. cinerea var. helleri and gives its range as "Tex.; Mexico (Coahuila, Nuevo León,
Tamaulipas)". That list is now the taxon's state range list (Anne's request, 25 Nov; project decision 1 Dec). The
records are those of the 13 Nov run (1,367; 626 with coordinates); the list acts on the mapped points, which go from
515 to 440 (Texas 383, Tamaulipas 25, Nuevo León 18, Coahuila 14). The 75 points dropped are Jalisco 29, Veracruz 14,
San Luis Potosí 7, Michoacán 5, Durango 3, Puebla 3, Querétaro 3, Chihuahua 2, Colima 2, Hidalgo 2, Oklahoma 2 and
one each in Chiapas, Nayarit and Zacatecas; none is a germplasm accession. This closes the "Mexican state list"
question of the 15 Nov note.

| | Published | 13 Nov run | 1 Dec run |
|---|---|---|---|
| Records / with coordinates | 736 / 359 | 1,367 / 626 | 1,367 / 626 |
| Mapped and modelled points | | 515 | 440 |
| Natural area ecoregions | 8 | 19 | 9 |
| Predicted range (km2) | 137,908 | 251,893 | 166,777 |
| FCSex (category) | 46.7 (HP) | 26.2 (HP) | 46.2 (HP) |
| FCSin (category) | 25.8 (HP) | 35.9 (HP) | 34.1 (HP) |
| FCSc mean (category) | 36.3 (HP) | 31.0 (HP) | 40.2 (HP) |

The ex situ score returns to its published level: the same germplasm now covers 5 of 7 ecoregions of the predicted
range instead of 5 of 18. All three categories are HP, as published.

## The ocean rule

A point that falls outside every state polygon keeps the state written on its record, so a point in the sea labelled
"Florida" passes the state filter. The rule adopted on 4 Dec drops any mapped point more than 1 km from land
(GSHHG full-resolution shoreline, version 2.3.7; geodesic distance), after the state filter. Like the state filter it
acts on the mapped points and not on the record counts. The 1 km margin keeps the 110 points that sit just off a
coastline (coordinate rounding, shoreline detail).

- 63 points leave the maps, in 11 taxa: V. rotundifolia 37, V. shuttleworthii 6, V. tiliifolia 4, V. aestivalis 3,
  V. bourgaeana 3, V. vulpina 3, V. labrusca 2, V. simpsonii 2, V. cinerea 1, V. munsoniana 1, V. riparia 1. All are
  herbarium or observation records from GBIF; none is a germplasm accession. The other 29 taxa have no such point.
- Two of the 63 were used by a model: iNaturalist observations of V. rotundifolia placed 11 and 13 km from shore in
  Lake Pontchartrain. The other 61 fall outside the climate rasters and never reached a model.
- Two V. tiliifolia records on Barro Colorado Island, Panama, are kept. The island is in Gatun Lake, which the
  shoreline dataset maps as sea; the records are valid.
- No priority category changes. Three taxa change in the results table, each at the second decimal:

| Taxon | FCSex, before / after | FCSin, before / after | FCSc mean, before / after | Categories |
|---|---|---|---|---|
| V. rotundifolia | 16.96 / 16.95 | 39.31 / 39.29 | 28.13 / 28.12 | UP / HP / HP, unchanged |
| V. shuttleworthii | 0.41 / 0.41 | 45.46 / 45.43 | 22.94 / 22.92 | UP / HP / UP, unchanged |
| V. labrusca | 10.89 / 10.90 | 38.04 / 38.05 | 24.47 / 24.47 | UP / HP / UP, unchanged |

  V. shuttleworthii and V. labrusca lose no modelled point; their change is the model's random background sample,
  which shifts slightly when the point set changes. The other eight taxa, V. tiliifolia included, are identical to
  their previous results.
- The ten updated taxa take a run made with the rule on, from the same records and seed as the run it replaces
  (`sourceRun` run12012026_ocean_1k, and run12042026_ocean_1k for V. tiliifolia). V. bourgaeana is in the unchanged
  group and keeps its published values; its three points (Veracruz, 15 to 108 km out, none used by its model) are
  taken off its map and its mapped points.

The assessment written before the decision, with the full point list, is
`work2026/geographyFilter/oceanRuleAssessment_20261201.md` and `oceanRuleEffect_20261201.xlsx`.

## The 40 gap taxa in two groups

| Group | Taxa | What it means |
|---|---:|---|
| Unchanged | 15 | No taxonomic record change. Published values stand exactly. |
| Updated | 25 | Records changed with the review, or a state list was added. The result comes from the run named in `sourceRun`. |

| Source run | Taxa | Why |
|---|---:|---|
| run12042026_ocean_1k (4 Dec) | 1 | Ocean rule, two island records kept: tiliifolia. Same result as its 22 Oct run. |
| run12012026_ocean_1k (1-2 Dec) | 9 | Ocean rule: aestivalis, cinerea, labrusca, munsoniana, riparia, rotundifolia, shuttleworthii, simpsonii, vulpina. Same records and seed as the 19-20 Oct runs they replace (2 Oct for shuttleworthii). |
| run12012026_1k (1 Dec) | 1 | State range list added: berlandieri. |
| run11152026_1k (15 Nov) | 1 | Maryland added to the state range list: rufotomentosa (buffer method). |
| run10192026_1k (19-20 Oct) | 6 | Records changed with the final sheet edits (aestivalis var. bicolor, cinerea var. cinerea, cinerea var. tomentosa, popenoei) or a state range list added (baileyana, lincecumii). |
| run10022026_1k (2 Oct) | 1 | Re-run after the first sheet edits, records unchanged since: acerifolia. |
| run09162026_1k (16 Sept draft) | 6 | Records identical to the final dataset: aestivalis var. aestivalis, martineziana, mustangensis, x champinii, x doaniana, x novae-angliae. |

## What changes against the published table

| Taxon | Records | FCS combined | Category | Why |
|---|---|---|---|---|
| V. rotundifolia | 27,551 to 27,308 | 24.7 to 28.1 | UP to HP | Through the re-fitted model, not the counts (see the 6 Nov note). The ocean rule moved the score by 0.01. |
| V. x champinii | 126 to 192 | 52.6 to 46.1 | MP to HP (ex situ LP to MP) | 66 genebank accessions republished on GBIF under the hybrid name; all agreed by Anne. |
| V. rufotomentosa | 2 to 42 | not scored to 22.6 | not scored to UP (ex situ UP, in situ HP) | Scored for the first time; buffer method (15 Nov note). |
| V. berlandieri | 736 to 1,367 | 36.3 to 40.2 | HP, unchanged in every category | 627 records moved in from V. cinerea, all agreed; with the state range list the ex situ score is back at its published level (46.7 to 46.2) and the in situ score is higher (25.8 to 34.1). |

These are the same three category changes as on 15 Nov.

## Open items (none blocks the table)

**One team decision.** V. cinerea var. tomentosa and V. acerifolia have a final record set identical to the published
one; both carry re-run values (18.0 UP and 35.1 HP). Under the rule that published values stand where records did not
change they would report 22.0 (UP) and 32.2 (HP). No category changes either way.

**State names that match no polygon.** Three spellings in the state range lists match no state polygon, so the
filter drops points it should keep: "Quebec" (V. riparia, 584 records with coordinates in Québec), "D.C"
(V. aestivalis 38, V. vulpina 37, V. labrusca 15, V. riparia 10, V. rupestris 4) and "Nuevo Leon" (V. arizonica 12,
7 of them germplasm). The published run has the same behaviour. Correcting the spellings would mean re-running six
taxa, two of them in the unchanged group; not done, for the team to decide.

**With the reviewer.** Whether V. obovata Raf. belongs in labrusca (no coordinates, no score effect); whether the
NatureServe state lists for simpsonii and baileyana agree with Weakley; whether the four remaining US records of
V. tiliifolia (IL, LA, two with no state) should also go; and which other species showed points outside their range
on 25 Nov, now that the site is current.

Methods notes for the corrigendum are in `work2026/corrigendumNotes.md` (entries of 1, 2 and 4 Dec added).
