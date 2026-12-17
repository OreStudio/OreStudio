#!/bin/bash
# For each report's latest completed run, print the analytics its ore.xml asked
# for and the output files other than the market build reports.
#
# Usage: survey_latest_completed_runs.sh <storage-root> <runs-file>
#   storage-root  the environment's publish/storage/ores directory
#   runs-file     the output of latest_completed_runs.sql: name|run id|state
R=$1
RUNS=$2
while IFS='|' read -r name id state; do
  [ -z "$id" ] && continue
  pkg=$R/ore/packages/$id/ore_package.tar.gz
  out=$R/reporting/runs/$id/output.tar.gz
  an="(no package)"; files="(no output)"
  if [ -f "$pkg" ]; then
    an=$(tar -xzOf "$pkg" Input/ore.xml 2>/dev/null | tr -d '\n' | grep -o '<Analytics.*</Analytics>\|<Analytics/>' | grep -o 'Analytic type="[^"]*"' | sed 's/Analytic type=//;s/"//g' | tr '\n' ',')
    [ -z "$an" ] && an="EMPTY"
  fi
  if [ -f "$out" ]; then
    files=$(tar -tzf "$out" 2>/dev/null | sed 's|.*/||' | grep -v '^$' | grep -v 'todaysmarketcalibration\|fixings.csv\|marketdata.csv\|log.txt\|runtimes.csv\|pricingstats.csv\|dividends.csv' | tr '\n' ',')
    [ -z "$files" ] && files="ONLY market build files"
  fi
  printf '%-45s | %-30s | %s\n' "$name" "$an" "$files"
done < "$RUNS"
