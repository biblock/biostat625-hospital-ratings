#!/bin/sh
# Download all SPARCS years at once. Health Data NY builds each CSV export on
# the fly and limits each connection to roughly 1.4 MB/s, so running several
# downloads in parallel is much faster than one at a time.
# Usage (from the project root):  caffeinate -i sh scripts/00_download_parallel.sh
# Set JOBS to change how many run at once (default 6). Re-running skips
# years that finished; a year that failed or was interrupted starts over.
cd "$(dirname "$0")/../data/raw" || exit 1
JOBS=${JOBS:-6}
grep -v '^#' ../../scripts/sparcs_ids.txt | xargs -P "$JOBS" -n 2 sh -c '
  f="sparcs_inpatient_$0.csv"
  if [ -f "$f.done" ]; then echo "$0: already done"; exit 0; fi
  echo "$0: started"
  if curl -sS --fail --compressed -o "$f" \
       "https://health.data.ny.gov/api/views/$1/rows.csv?accessType=DOWNLOAD"; then
    date > "$f.done"; echo "$0: done ($(du -h "$f" | cut -f1))"
  else
    rm -f "$f"; echo "$0: FAILED (re-run the script to retry)"
  fi'
echo "All downloads finished. Files:"; ls -lh sparcs_inpatient_*.csv
