# Datasets for the figures, 2026 taxonomy update: build of 4 Dec 2026

Folder: `data/datasetsForPublication_20261204/` (zip of the same name). It replaces the build of 18 Nov 2026
(`data/datasetsForPublication_20261118_genus/`, README kept beside this one) and keeps the published file names, so
the figure scripts can be pointed at this folder. Built by `work2026/figureData/rebuildAggregateSummaries.R` (the
all-taxa products of the aggregate run), `variableBufferAnalysis_2026.R` (the buffer-size comparison),
`compileFigureData.R` (this folder) and `packagePublicationUpdate.R` (the SI workbooks and figure material folders).

## Why a new build

Two changes to the mapped points, both after the reviewer's check of the corrected maps (25 Nov 2026). The records
are unchanged: sheet 1 is the same 113,392 records as on 18 Nov. Both changes act on the points that are mapped and
modelled, the way the state range filter does.

**V. berlandieri has a state range list.** FNA treats the taxon as V. cinerea var. helleri and gives its range as
Texas and Coahuila, Nuevo León and Tamaulipas. With that list its mapped and modelled points go from 515 to 440 and
it was re-run on 1 Dec (run12012026_1k). Predicted range 251,893 to 166,777 km2; FCSex 26.2 to 46.2, FCSin 35.9 to
34.1, FCSc mean 31.0 to 40.2; HP in all three categories, as before and as published.

**Points in open water are removed (the ocean rule).** After the state filter, a mapped point more than 1 km from land
is dropped (GSHHG full-resolution shoreline, version 2.3.7; Wessel and Smith 1996; geodesic distance). 63 points
leave the maps, in 11 taxa: V. rotundifolia 37, V. shuttleworthii 6, V. tiliifolia 4, V. aestivalis 3,
V. bourgaeana 3, V. vulpina 3, V. labrusca 2, V. simpsonii 2, V. cinerea 1, V. munsoniana 1, V. riparia 1. None is a
germplasm accession, and only two were used by a model (V. rotundifolia). Two V. tiliifolia records on Barro
Colorado Island, Panama, which the shoreline data place in Gatun Lake, are kept. The ten updated taxa take a run made
with the rule on, from the same records and seed as the run it replaces (`sourceRun` run12012026_ocean_1k;
run12042026_ocean_1k for V. tiliifolia). V. bourgaeana keeps its published values; its three points are taken off its
mapped points. No priority category changes. Three taxa change in sheet 6, each at the second decimal:

| Taxon | FCSex | FCSin | FCSc mean |
|---|---|---|---|
| V. rotundifolia | 16.96 to 16.95 | 39.31 to 39.29 | 28.13 to 28.12 |
| V. shuttleworthii | 0.41 (unchanged) | 45.46 to 45.43 | 22.94 to 22.92 |
| V. labrusca | 10.89 to 10.90 | 38.04 to 38.05 | 24.47 to 24.47 |

V. shuttleworthii and V. labrusca lose no modelled point; their change is the model's random background sample,
which shifts slightly when the point set changes. The other eight taxa are identical to their previous results.

## What changed against the 18 Nov build

| File | Change |
|---|---|
| allSpeciesOccurrences-sheet1.csv, modelVaraible-sheet2.csv, exsituCollectionSummary-sheet7.csv, multipleBufferSizes-sheet11.csv, the four species lists of the richness maps (37, 19, 37 and 37 taxa) | Identical to 18 Nov. |
| modelData-sheet3.csv, environementalDataForBoxPlots.csv | 61,472 rows (were 61,549): V. berlandieri 515 to 440, V. rotundifolia 20,388 to 20,386. Rows of every other taxon identical. |
| variableSelections-sheet4.csv, modelEvaluations-sheet5.csv, SDM_testConditions.csv | Rows of four re-fitted models change (V. berlandieri, V. labrusca, V. rotundifolia, V. shuttleworthii). 37 models, one fails the robustness rule (V. rufotomentosa, buffer method), as before. |
| gapAnalysisSummary-sheet6.csv, summaryTable_runAggregate2026_1k.csv | Values change for the same four taxa (above). 40 rows, 15 unchanged and 25 updated, as before. |
| gapAnalysisSummary-sources.csv, aggregateSources.csv | `sourceRun` changes for 11 taxa (V. berlandieri and the ten ocean-rule runs). aggregateSources.csv has a new column, `oceanRemoved`: mapped points the rule dropped. |
| variable_buffer_raw_results.csv | 390 rows as before. Rows of the same four taxa change; V. berlandieri by up to 9.9 in FCSc mean (8 of its 10 rows change in at least one category), the other three by less than 0.02. The 14 unchanged taxa still reproduce the published rows to machine precision (V. bourgaeana included, with its three points dropped). Against the published table the largest FCSc-mean differences are now V. x champinii (6.8) and V. berlandieri (4.8); 11 of 240 updated-taxon rows change category. |
| speciesrichness_1km.tif | Maximum 9 as before; 166,759 cells change (29,495 up, 137,264 down), almost all in the former V. berlandieri range in Mexico. |
| ga50_speciesrichness_1km.tif | Maximum 4; 10,186 cells change. |
| ersexRichness.tif, ersinRichness.tif | Maxima 8 and 1; 96,373 and 75 cells change. |
| grsEX_map.tif, grsIn_map.tif | Maximum 9; 156,573 and 147,415 cells change. |
| pointsInProtectedAreasUpdate.csv | 2,712 rows with points (were 2,715), 13,586 points (were 13,616); 12 rows change. Eight lose V. berlandieri points outside its range list (for example Sierra de Manantlán 34 to 26). Four lose a V. tiliifolia point that sat in the sea inside a coastal protected area (Santa Rosa, Area de Conservación Guanacaste, Cayo Levisa, Archipiélago de los Colorados); three of those polygons now hold no point. Maximum taxa per polygon 6, as before. |
| rastInProtectedAreasUpdate.csv | Maximum 9 in 19 polygons, as before; 227 of 66,535 rows change (33 up, 194 down). Against the published table 18,649 rows change (1,347 up, 17,302 down). |
| pointsInProtectedAreas-sheet8.csv | Compact per-run table, 2,707 areas (were 2,710). |
| predictedInProtectedAreas-sheet9.csv | Compact per-run table, 7,900 areas; not a published page (see the 18 Nov README). |
| optimalProtectedAreas-sheet10.csv | Greedy selection re-run: the same 16 areas as on 18 Nov. |
| runAggregate2026_1k_Summary.html, runAggregate2026_1k_boxPlotSummary.html | Re-rendered. |

## Checks made

- Every one of the 11 taxa: the mapped points in the aggregate folder equal the previous mapped points minus the
  points listed in its `occurances/oceanRemoved.csv`; no mapped point of any of the 40 taxa is more than 1 km from
  land apart from the two exempted records.
- V. tiliifolia: the run with the rule on reproduces its 22 Oct result in every score table and in the threshold
  raster.
- The published gap maps in `data/datasetsForPublication/` are untouched (restored after each render).
- Sheet 1 has 113,392 records, sheet 6 has 40 rows (15 unchanged, 25 updated).

The figure material folder (`data/figureMaterial_20261204/`) holds the all-taxa layers and tables of this package with
a copy of this README; the update zip extracts into one folder, `publicationUpdate_20261204/`, holding it and the SI
folder. For the file-by-file description of the package see `README_datasetsForPublication_20261020.md`; for the
one-layer-per-taxon rule and the five-size buffer table see `README_datasetsForPublication_20261118_genus.md`.
