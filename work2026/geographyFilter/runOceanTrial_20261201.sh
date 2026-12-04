#!/usr/bin/env bash
# Trial runs of the ocean rule (1 Dec 2026): every taxon with a point more than
# 1 km from land (work2026/geographyFilter/oceanRule_byTaxon_20261201.csv) is
# re-run with oceanRuleKm = 1 under its own run version, so the current results
# stay untouched and both versions exist side by side.
#
#   run12012026_ocean_1k  ocean rule on, input model_data20261113.csv
#   run12012026_base_1k   ocean rule off, same input and driver; only for
#                         V. bourgaeana, whose current result is the published
#                         (unseeded) run and cannot serve as the comparison
#
# One taxon at a time (V. rotundifolia peaks near 34 GB; concurrent renders of
# the same summary Rmd would also share intermediate files). Small taxa first.
# Run from the repo root:  bash work2026/geographyFilter/runOceanTrial_20261201.sh
set -u
input="data/processed_occurrence/model_data20261113.csv"
logDir="data/Vitis/runLogs_20261201_oceanTrial"
mkdir -p "$logDir"

runTaxon () {  # taxon, runVersion, extra R statements
  local taxon="$1" run="$2" extra="$3"
  local log="$logDir/${run}_${taxon// /_}.log"
  echo "$(date '+%F %T') start $taxon ($run)" >> "$logDir/queue.log"
  Rscript -e "runVersion <- \"$run\"; speciesToRun <- \"$taxon\"; overwrite <- TRUE; checkTaxonomy <- FALSE; allDataPath <- \"$input\"; $extra source(\"run_round2_20260916.R\")" > "$log" 2>&1
  # status is taken here: inside the echo, $? would be the exit status of the
  # date call, which is how the first queue logged "exit 0" for a run that the
  # kernel had killed (V. rotundifolia, 1 Dec 23:21, out of memory)
  local status=$?
  echo "$(date '+%F %T') end   $taxon ($run) exit $status" >> "$logDir/queue.log"
}

# With taxon names as arguments only those are run, with the rule on (repeat of
# a failed run):  bash work2026/geographyFilter/runOceanTrial_20261201.sh "Vitis rotundifolia"
if [ "$#" -gt 0 ]; then
  for taxon in "$@"; do
    runTaxon "$taxon" run12012026_ocean_1k "oceanRuleKm <- 1;"
  done
  echo "$(date '+%F %T') queue finished ($# named)" >> "$logDir/queue.log"
  exit 0
fi

# (rule off by name: the driver default became oceanRuleKm = 1 on 4 Dec 2026)
runTaxon "Vitis bourgaeana" run12012026_base_1k "oceanRuleKm <- NULL;"
for taxon in "Vitis munsoniana" "Vitis shuttleworthii" "Vitis simpsonii" "Vitis bourgaeana" \
             "Vitis labrusca" "Vitis cinerea" "Vitis vulpina" "Vitis aestivalis" "Vitis tiliifolia" \
             "Vitis riparia" "Vitis rotundifolia"; do
  runTaxon "$taxon" run12012026_ocean_1k "oceanRuleKm <- 1;"
done
echo "$(date '+%F %T') queue finished" >> "$logDir/queue.log"
