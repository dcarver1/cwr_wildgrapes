# Ocean rule: effect on the conservation scores

Trial of 1 December 2026, for a decision by the project partners.
All 11 trial runs are complete (*V. rotundifolia* was run on 2 December).

**Outcome, 4 December 2026: the rule was adopted**, with the two Barro Colorado Island records kept, as recommended
below. 63 points leave the maps in 11 taxa. *V. tiliifolia* was run again with the two records kept and reproduces
its earlier result exactly, so three taxa change in the results table (*V. rotundifolia*, *V. shuttleworthii*,
*V. labrusca*), each at the second decimal and none in category. *V. bourgaeana* keeps its published values and loses
its three points from its map. The rest of this document is the assessment as written before the decision; the tables
below show the trial runs, in which the *V. tiliifolia* run had removed the two island records.

## The question

Some occurrence points sit in the sea (reviewer's email of 25 November). Should the
analysis drop them? The rule tested here removes any point more than 1 km from land
before the points are mapped and modelled. Nothing in the current results uses this
rule; the trial runs are kept apart so either version can be built.

## Summary

- 65 points in 11 taxa are more than 1 km from land. None is a germplasm record. Four
  of them carry climate values and so are used by a model (*V. rotundifolia* 2,
  *V. tiliifolia* 2); the other 61 fall outside the climate rasters and never reach a
  model.
- No priority category changes in any of the 11 taxa, and no final score moves by more
  than 0.07 points (scale 0 to 100). Seven of the 11 are identical to the last decimal.
- *V. rotundifolia* has the most offshore points (37) and loses two from its model, both
  in the middle of Lake Pontchartrain, Louisiana. Its scores move by 0.01.
- The two *V. tiliifolia* points that the rule takes out of the model are on Barro
  Colorado Island, Panama. They are real land localities; the coastline dataset treats
  Gatun Lake as sea and draws the island too small. If the rule is adopted these two
  should be kept.

## How the rule was applied

- Land: GSHHG version 2.3.7, full-resolution shoreline (Wessel and Smith 1996). Distance
  is the geodesic distance from the point to the nearest shoreline; a point on land is
  0 km.
- Threshold 1 km. 175 points are off land at all; 110 of them are within 1 km of the
  shore (coordinate rounding, coastline detail) and are kept.
- Each of the 11 taxa was run again with the rule switched on, from the same records and
  the same random seed as its current result, so the difference between the two runs is
  the rule. *V. bourgaeana* still carries its published 2025 result, which was not
  seeded, so it was run twice (with and without the rule) for a like-for-like pair.
- Record counts and the ex situ sampling score (SRS ex situ) are calculated before any
  geographic filter and cannot change.

## Offshore points by taxon

| Taxon | Points mapped | More than 1 km from land | Of those, in the model | Distance range (km) | Where |
|---|---|---|---|---|---|
| *V. rotundifolia* | 22,064 | 37 | 2 | 1.0 to 38.7 | Florida 26, Georgia 2, Louisiana 2, Virginia 2, five other states 1 each |
| *V. shuttleworthii* | 625 | 6 | 0 | 2.6 to 17.4 | Florida |
| *V. tiliifolia* | 1,788 | 6 | 2 | 1.1 to 29.8 | Panama 2, Honduras, Cuba, Mexico, Costa Rica |
| *V. aestivalis* | 4,824 | 3 | 0 | 1.7 to 8.5 | Georgia, Mississippi, Connecticut |
| *V. bourgaeana* | 305 | 3 | 0 | 14.9 to 107.6 | Veracruz |
| *V. vulpina* | 1,970 | 3 | 0 | 3.2 to 12.9 | Maryland, South Carolina, Virginia |
| *V. labrusca* | 1,755 | 2 | 0 | 1.4 to 2.3 | Maryland, Massachusetts |
| *V. simpsonii* | 339 | 2 | 0 | 2.5 to 4.0 | Virginia |
| *V. cinerea* | 1,266 | 1 | 0 | 2.0 | Florida |
| *V. munsoniana* | 68 | 1 | 0 | 3.0 | Florida |
| *V. riparia* | 11,853 | 1 | 0 | 5.5 | Connecticut |

All 65 are herbarium or observation records from GBIF. 10 are 1 to 2 km out, 25 are 2 to
5 km, 13 are 5 to 10 km, 16 are 10 to 50 km and one is 108 km out. Where a locality
description exists it names a place on land (for example a botanical garden in Xalapa
for the point 108 km into the Gulf), so these are coordinate errors, not plants on
unmapped islands. The exception is the pair on Barro Colorado Island (below).

The full list, with coordinates, source, collector institution and locality, is the
`removedPoints` sheet of `oceanRuleEffect_20261201.xlsx`.

## Effect on the scores

FCS is the final conservation score (0 to 100); categories are UP (urgent), HP (high),
MP (medium), LP (low priority).

| Taxon | FCS ex situ, without / with | FCS in situ, without / with | Combined FCS, without / with | Category change | Modelled range (km²), without / with |
|---|---|---|---|---|---|
| *V. rotundifolia* | 16.96 / 16.95 | 39.31 / 39.29 | 28.13 / 28.12 | none | 651,964 / 654,631 |
| *V. tiliifolia* | 8.45 / 8.46 | 53.61 / 53.54 | 31.03 / 31.00 | none | 838,766 / 834,105 |
| *V. shuttleworthii* | 0.41 / 0.41 | 45.46 / 45.43 | 22.94 / 22.92 | none | 46,065 / 46,866 |
| *V. labrusca* | 10.89 / 10.90 | 38.04 / 38.05 | 24.47 / 24.47 | none | 248,151 / 245,638 |
| *V. aestivalis* | 0.33 / 0.33 | 37.08 / 37.08 | 18.71 / 18.71 | none | identical |
| *V. bourgaeana* | 0.00 / 0.00 | 39.90 / 39.90 | 19.95 / 19.95 | none | identical |
| *V. cinerea* | 9.92 / 9.92 | 35.39 / 35.39 | 22.65 / 22.65 | none | identical |
| *V. munsoniana* | 0.00 / 0.00 | 40.08 / 40.08 | 20.04 / 20.04 | none | identical |
| *V. riparia* | 6.35 / 6.35 | 36.71 / 36.71 | 21.53 / 21.53 | none | identical |
| *V. simpsonii* | 0.30 / 0.30 | 42.43 / 42.43 | 21.37 / 21.37 | none | identical |
| *V. vulpina* | 6.72 / 6.72 | 35.28 / 35.28 | 21.00 / 21.00 | none | identical |

Why four taxa move at all:

- *V. rotundifolia*: the model loses two iNaturalist observations (2021 and 2024) placed
  11 and 13 km from shore in Lake Pontchartrain (20,388 to 20,386 points). The lake is
  open to the Gulf and the shoreline dataset maps it as sea, correctly for this purpose:
  no plant grows there. The modelled range grows by 0.4% and every score moves by 0.01.
  Part of that is the background sample (see *V. shuttleworthii* below): 9,571 of 9,767 background
  points are the same in the two runs.
- *V. tiliifolia*: the model loses the two Barro Colorado Island points (1,724 to 1,722
  points). The modelled range shrinks by 0.6% and the in situ score falls by 0.07.
- *V. shuttleworthii* and *V. labrusca*: the points in the model are exactly the same
  with and without the rule. The change comes from the random background sample, which
  shifts slightly when the point set changes (48 of 9,915 background points differ for
  *V. shuttleworthii*, 8 of 9,735 for *V. labrusca*). This is run-to-run noise of the
  method, not an effect of the removed points, and it is at the second decimal.

The component scores behind each number (SRS, GRS, ERS, range area, ecoregion counts,
points in protected areas, model AUC) are on the `components` sheet of the workbook.

## The Barro Colorado Island points

Two Missouri Botanical Garden specimens of *V. tiliifolia* (1934 and 1970, localities
"Barro Colorado Island, Peña Blanca Peninsula" and "Barro Colorado Island, Front
Lighthouse") are 1.05 and 1.10 km from land by the rule. Barro Colorado is an island in
Gatun Lake, a freshwater reservoir on the Panama Canal. GSHHG maps the canal and lake as
sea and draws the island at 13.9 km² (it is about 15.6 km²), which leaves both points
just outside. The coarser Natural Earth map has them on land. These are valid records;
the rule as tested removes them in error. If the rule is adopted, the two points should
be exempted, and *V. tiliifolia* would then show no model change from the rule.

## Correction to the counts given on 25 November

The first count (about 175 to 182 points more than 1 km from land, 120 of them
*V. rotundifolia*, about 21 in a model) used the Natural Earth 1:10 million coastline.
That map leaves out barrier islands and the Florida Keys, so points on those islands
were counted as offshore. With the full-resolution shoreline the figures are 65 points,
37 of them *V. rotundifolia*, 4 in a model.

## What each choice means

**Adopt the rule.** The 11 taxa take their trial runs as results. Scores and categories
are unchanged for practical purposes. The maps and the occurrence
tables no longer show points in the sea. The methods text gains one sentence and one data
source. *V. bourgaeana* is otherwise reported at its published values; because its two
paired runs are identical, it can keep them, with the three offshore points simply
dropped from its map.

**Do not adopt the rule.** Current results stand. The 65 points stay on the maps; 61 of
them have no influence on any model or score, and the four that do move no score by
more than 0.07. The points can be listed in the
supplementary material as known coordinate errors.

## Files

In `work2026/geographyFilter/`:

- `oceanRuleEffect_20261201.xlsx`: sheets `summary` (one row per taxon), `components`
  (every score component with and without the rule), `removedPoints`, `auditAllTaxa`
  (all 40 taxa, counts of points off land).
- `oceanRule_points_20261201.csv`: every point off land with its distance.
- `oceanRuleAudit_20261201.R`, `oceanRuleEffect_20261201.R`, `runOceanTrial_20261201.sh`:
  the scripts that produced the above.

Trial runs are stored as `run12012026_ocean_1k` (and `run12012026_base_1k` for
*V. bourgaeana*) and are not part of any published table or package.
