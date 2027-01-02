#!/usr/bin/env bash
# Set up the weekly update of the API (docs/api-hosting.md, 4b): a Cloud
# Scheduler job that, once a week, starts a Cloud Build which clones master
# and runs deploy/cloudrun/weekly-build.sh. Run it once, from Cloud Shell:
#
#   cd ~/stanpumpR && git pull && bash deploy/cloudrun/schedule-weekly-build.sh
#
# It shows what it will do and asks before doing it. Running it again updates
# the job in place. It builds and deploys nothing itself; at the end it prints
# the commands that run the job now, pause it and remove it.

set -euo pipefail

P="${PROJECT:-stanpumpr-api}"
R="${REGION:-us-central1}"
JOB="${JOB:-stanpumpr-api-weekly}"
# Sunday, 11:45 PM Pacific. A deploy cuts nobody off, so the hour only keeps
# the build out of the working day.
SCHEDULE="${SCHEDULE:-45 23 * * 0}"
ZONE="${ZONE:-America/Los_Angeles}"
REPO="${REPO:-https://github.com/StevenLShafer/stanpumpR.git}"

# The account the builds run as starts the weekly build too. It is read from
# the latest build, as use-runtime-account.sh reads it.
build="$(gcloud builds list --project "$P" --limit 1 --format="value(serviceAccount)")"
build="${build##*/}"
if [ -z "$build" ]; then
  echo "Could not read which account the builds run as. Nothing was changed." >&2
  exit 1
fi

# What the job sends to Cloud Build each week. $$ is Cloud Build's way of
# writing a dollar sign that it should leave for the shell.
body="$(cat <<JSON
{
  "steps": [
    {
      "name": "gcr.io/cloud-builders/git",
      "entrypoint": "bash",
      "args": ["-c", "git clone --depth 1 --branch master $REPO repo && git -C repo rev-parse HEAD > commit"]
    },
    {
      "name": "gcr.io/google.com/cloudsdktool/cloud-sdk:slim",
      "entrypoint": "bash",
      "dir": "repo",
      "env": ["PROJECT=$P"],
      "args": ["-c", "bash deploy/cloudrun/weekly-build.sh \"\$\$(cat ../commit)\""]
    }
  ],
  "timeout": "3600s",
  "options": {"logging": "CLOUD_LOGGING_ONLY"}
}
JSON
)"

if gcloud scheduler jobs describe "$JOB" --location "$R" --project "$P" >/dev/null 2>&1; then
  verb=update
  exists="exists already and will be updated"
else
  verb=create
  exists="will be created"
fi

cat <<PLAN

Job        $JOB ($R, project $P): $exists
Runs       $SCHEDULE ($ZONE)
Starts     a Cloud Build, as $build
Which      clones master of $REPO
           and runs deploy/cloudrun/weekly-build.sh: build and deploy that
           commit unless it is already the one answering

Setting this up builds and deploys nothing.
PLAN
read -r -p "Type yes to go ahead: " answer
if [ "$answer" != "yes" ]; then
  echo "Nothing was changed."
  exit 0
fi

gcloud services enable cloudscheduler.googleapis.com --project "$P"

if [ "$verb" = "create" ]; then headers=--headers; else headers=--update-headers; fi
gcloud scheduler jobs "$verb" http "$JOB" --location "$R" --project "$P" \
  --schedule "$SCHEDULE" --time-zone "$ZONE" \
  --uri "https://cloudbuild.googleapis.com/v1/projects/$P/builds" \
  --http-method POST \
  "$headers" "Content-Type=application/json" \
  --message-body "$body" \
  --oauth-service-account-email "$build" \
  --description "Weekly: build and deploy master to the API unless it is already live"

echo
gcloud scheduler jobs describe "$JOB" --location "$R" --project "$P" \
  --format="table[no-heading](name.basename(), schedule, timeZone, state)"
cat <<DONE

The job is set. It has not run.
  Run it now   gcloud scheduler jobs run $JOB --location $R --project $P
  Its builds   gcloud builds list --project $P --limit 5
  Pause it     gcloud scheduler jobs pause $JOB --location $R --project $P
  Resume it    gcloud scheduler jobs resume $JOB --location $R --project $P
  Remove it    gcloud scheduler jobs delete $JOB --location $R --project $P
DONE
