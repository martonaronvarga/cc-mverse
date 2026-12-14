#!/usr/bin/env bash
# Fetch a finished --tables-only publication, never the processed cache or raw trials.
set -euo pipefail
umask 077
if [[ $# != 2 || $1 == -* || $1 != *:/* ]]; then
  echo "Usage  $0 HOST:/absolute/path/to/run NEW_LOCAL_DIRECTORY" >&2
  exit 2
fi
root=$(cd "$(dirname "$0")/../.." && pwd)
source_run=${1%/}
destination=$2
if [[ -e "$destination" ]]; then
  echo "Choose a new local report directory" >&2
  exit 1
fi
tmp=$(mktemp -d)
trap 'rm -rf -- "$tmp"' EXIT
rsync -rtz --protect-args --no-links \
  --include=/manifest.csv --include=/resolved.yaml --include=/execution.csv \
  --include=/branches.csv --include=/chunks.csv --include=/simulation_plan.csv \
  --include=/report/ --include='/report/*.csv' --exclude='*' \
  "$source_run/" "$tmp/"
test -s "$tmp/manifest.csv" || { echo "No completed publication in $source_run" >&2; exit 1; }
case "$destination" in
  /*) ;;
  *) destination="$PWD/$destination" ;;
esac
cd "$root"
exec_path=${RSCRIPT:-Rscript}
"$exec_path" --vanilla R/bin/render_run.R "$tmp" "$destination"
