#!/usr/bin/env bash
# Read-only access to the December Atlasz submission.
set -euo pipefail
repo=$(cd "$(dirname "$0")/.." && pwd)
cd "$repo"
remote='cd "$HOME/cc-mverse/R/launch-20261214/production" || exit 1'
atlasz_read() {
  ssh -o BatchMode=yes -o ConnectTimeout=12 atlasz "$remote
$1"
}
case "${1:-status}" in
  status)
    atlasz_read '
      tail -n 12 launch.log
      if test -f exit-status; then cat exit-status; fi
      squeue -h -u "$USER" -o "%i %j %T %M %R %S" | awk "\$2 ~ /^cse-/" | head -15
    '
    exit 0 ;;
  canary|empirical) stage=$1 ;;
  *) echo "Usage  $0 [status|canary|empirical] [NEW_LOCAL_DIRECTORY]" >&2; exit 2 ;;
esac
# The launcher prints Manifest only after its independent verification
# and any canary error checks have succeeded.
run=$(atlasz_read "test -s '$stage.log' && sed -n 's|^Manifest \(.*\)/manifest.csv$|\1|p' '$stage.log'" || true)
if [[ ! $run =~ ^/[^[:space:]]+/production/out/runs/hpc-(canary-)?[a-f0-9]+$ ]]; then
  echo "No verified $stage publication available. Check connection and launch status." >&2
  exit 1
fi
exec R/bin/fetch_report.sh "atlasz:$run" "${2:-R/outputs/atlasz/${run##*/}}"
