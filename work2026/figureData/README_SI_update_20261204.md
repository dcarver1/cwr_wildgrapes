# Supplementary information, 2026 taxonomy update: pages as of 4 Dec 2026

Folder `data/SI_update_20261204/`: one workbook per supplementary page, a single sheet each, numbered as in the
published SI workbook (12 pages). It replaces the package of 18 Nov 2026. The values come from the publication
dataset build `data/datasetsForPublication_20261204/` (README there). Built by
`work2026/figureData/packagePublicationUpdate.R`.

What is new since 18 Nov: V. berlandieri has a state range list (Texas, Coahuila, Nuevo León, Tamaulipas; FNA under
V. cinerea var. helleri) and was re-run, and mapped points more than 1 km from land are removed (63 points in 11
taxa). The records did not change. No priority category changes. Four taxa change in the per-taxon pages:
V. berlandieri (FCSc mean 31.0 to 40.2, HP throughout) and, at the second decimal, V. rotundifolia,
V. shuttleworthii and V. labrusca.

| Page | File | Changed since the published SI? | What to expect |
|---|---|---|---|
| 1 | sheet01_allSpeciesOccurrences.xlsx | Yes | 113,392 records (published 112,983). As on 18 Nov. |
| 2 | sheet02_modelVariables.xlsx | No | |
| 3 | sheet03_modelData.xlsx | Yes | Presence rows of the 25 re-fitted models: 61,472 rows (61,549 on 18 Nov; V. berlandieri 515 to 440, V. rotundifolia 20,388 to 20,386). |
| 4 | sheet04_variableSelections.xlsx | Yes | Rows of the re-fitted models. Since 18 Nov the rows of four taxa change (V. berlandieri, V. labrusca, V. rotundifolia, V. shuttleworthii). |
| 5 | sheet05_modelEvaluations.xlsx | Yes | As page 4. |
| 6 | sheet06_modelEvaluations2.xlsx | Yes | Robustness rule per model (ATAUC, STAUC, ASD15, Valid): 37 models, one fails (V. rufotomentosa, buffer method). Since 18 Nov the rows of the same four taxa change; all four pass. |
| 7 | sheet07_gapAnalysisSummary.xlsx | Yes | The corrected Table 1 values with status and source run per taxon. Since 18 Nov: V. berlandieri FCSex 26.2 to 46.2, FCSin 35.9 to 34.1, FCSc mean 31.0 to 40.2; V. rotundifolia, V. shuttleworthii and V. labrusca change by at most 0.04; categories as on 18 Nov. |
| 8 | sheet08_exsituCollectionSummary.xlsx | Yes | As on 18 Nov. |
| 9 | sheet09_pointsInProtectedAreas.xlsx | Yes | 66,535 WDPA rows; 2,712 with occurrence points (published 2,884; 2,715 on 18 Nov), 13,586 points (published 14,669), maximum 6 taxa per polygon (published 7). Since 18 Nov 12 rows change: V. berlandieri points outside its range list, and four V. tiliifolia points that sat in the sea inside coastal protected areas. |
| 10 | sheet10_predictedInProtectedAreas.xlsx | Yes | 66,535 WDPA rows; maximum predicted richness 9 in 19 polygons (published 10 in 33). 18,649 rows change against the published page (1,347 up, 17,302 down); 227 since 18 Nov, from the smaller V. berlandieri range. |
| 11 | sheet11_optimalProtectedAreas.xlsx | Yes | 16 areas (published 17), 6 in common with the published set; the same 16 as on 18 Nov. |
| 12 | sheet12_multipleBufferSizes.xlsx | Yes | Five buffer sizes (1, 5, 20, 50, 100 km) x two projections, 39 taxa, 390 rows (published 38 taxa, 380 rows). The 14 unchanged taxa reproduce the published rows exactly; largest FCSc-mean differences V. x champinii (6.8) and V. berlandieri (4.8). Since 18 Nov the rows of V. berlandieri change, and those of V. rotundifolia, V. shuttleworthii and V. labrusca by less than 0.02. |

Helper files: `gapAnalysisSummary-sources.csv` (status and source run per taxon), `pointsInProtectedAreas-sheet8.csv`
(compact occurrence-points-per-area table from the run folder), `multipleBufferSizes-sheet11.csv` (the older
three-size buffer table).
