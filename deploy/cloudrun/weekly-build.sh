#!/usr/bin/env bash
# The weekly update of the API: build master's tip and deploy it, unless that
# commit is already the one answering (docs/api-hosting.md, 4b).
#
# It runs INSIDE Cloud Build, from a fresh checkout of master, started each
# week by the Cloud Scheduler job that deploy/cloudrun/schedule-weekly-build.sh
# makes. The job holds only "clone master and run this file", so a change to
# what the weekly update does is a change to this file and never to the job.
#
# The build and the deploy themselves are cloudbuild.yaml's, the same file a
# deploy by hand uses. A new revision cuts nobody off: requests in flight
# finish on the old one.
#
#   bash deploy/cloudrun/weekly-build.sh <commit>
#
# By hand, from Cloud Shell, it does the same thing:
#   cd ~/stanpumpR && git fetch origin && git checkout origin/master \
#     && bash deploy/cloudrun/weekly-build.sh "$(git rev-parse HEAD)"

set -euo pipefail

SHA="${1:-}"
P="${PROJECT:-stanpumpr-api}"
HOST="${API_HOST:-https://api.stanpumpr.io}"

if ! printf '%s' "$SHA" | grep -Eq '^[0-9a-f]{40}$'; then
  echo "Give the commit to build, 40 hexadecimal characters: got '$SHA'." >&2
  exit 1
fi

# The build the service answers with now. No answer is not a reason to stop:
# the deploy may be what brings the service back.
liveBuild() {
  curl -s --max-time 60 "$HOST/health" 2>/dev/null \
    | sed -n 's/.*"build"[[:space:]]*:[[:space:]]*"\([0-9a-f]*\)".*/\1/p' || true
}

live="$(liveBuild)"
echo "Master is at $SHA"
echo "$HOST answers with build ${live:-(no answer)}"
if [ "$live" = "$SHA" ]; then
  echo "That commit is already live. Nothing to build."
  exit 0
fi

gcloud builds submit --project "$P" \
  --config deploy/cloudrun/cloudbuild.yaml \
  --substitutions="_COMMIT=$SHA" .

# A 200 proves nothing, so the check is the commit the service names. A new
# revision takes a moment to take the traffic.
for attempt in 1 2 3 4 5 6; do
  live="$(liveBuild)"
  if [ "$live" = "$SHA" ]; then
    echo "$HOST now answers with build $SHA."
    exit 0
  fi
  echo "Attempt $attempt: $HOST answers with build ${live:-(no answer)}; waiting."
  sleep 20
done
echo "The build finished, and $HOST still does not answer with $SHA." >&2
exit 1
