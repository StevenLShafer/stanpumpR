#!/usr/bin/env bash
# Read-only review of the Google Cloud project that hosts the API.
# It changes nothing. Run it in Cloud Shell:
#
#   cd ~/stanpumpR && git pull && bash deploy/cloudrun/review-project.sh
#
# The result is written to ~/review.txt, which can be downloaded from Cloud
# Shell's three-dot menu. It holds account email addresses and the service's
# environment variables as they are set: read section 2 before passing the
# file on if the service has ever been given a secret that way.

P="${PROJECT:-stanpumpr-api}"
R="${REGION:-us-central1}"
S="${SERVICE:-stanpumpr-api}"
OUT="${OUT:-$HOME/review.txt}"

{
  echo "== 0. When, and which project"
  date -u +"%Y-%m-%dT%H:%M:%SZ"
  echo "project $P, region $R, service $S"

  echo "== 1. Who can do what in the project (one line per role and member)"
  gcloud projects get-iam-policy "$P" --flatten="bindings[].members" \
    --format="table[no-heading](bindings.role, bindings.members)"

  echo "== 2. What the service runs as, and its settings"
  gcloud run services describe "$S" --region "$R" --project "$P" \
    --format="yaml(spec.template.spec.serviceAccountName, spec.template.spec.containerConcurrency, spec.template.spec.timeoutSeconds, spec.template.spec.containers[0].image, spec.template.spec.containers[0].env, spec.template.spec.containers[0].resources, spec.template.metadata.annotations, metadata.annotations, status.latestReadyRevisionName, status.traffic)"

  echo "== 3. Who can call the service"
  gcloud run services get-iam-policy "$S" --region "$R" --project "$P"

  echo "== 4. Service accounts, who may act as each, and any downloadable keys"
  gcloud iam service-accounts list --project "$P" --format="table[no-heading](email, disabled)"
  for sa in $(gcloud iam service-accounts list --project "$P" --format="value(email)"); do
    echo "-- $sa: who may act as it"
    gcloud iam service-accounts get-iam-policy "$sa" --project "$P" \
      --flatten="bindings[].members" --format="table[no-heading](bindings.role, bindings.members)"
    echo "-- $sa: keys"
    gcloud iam service-accounts keys list --iam-account "$sa" --project "$P" --managed-by=user
  done

  echo "== 5. Enabled APIs"
  gcloud services list --enabled --project "$P" --format="value(config.name)"

  echo "== 6. Image repositories and storage buckets"
  gcloud artifacts repositories list --project "$P" --location=all
  gcloud storage buckets list --project "$P" \
    --format="table(name, location, public_access_prevention, uniform_bucket_level_access)"

  echo "== 7. Recent builds and who ran them"
  gcloud builds list --project "$P" --limit 5 \
    --format="table(id, createTime, status, serviceAccount)"

  echo "== 8. Where logs go"
  gcloud logging sinks list --project "$P"
} > "$OUT" 2>&1

echo "Wrote $(wc -l < "$OUT") lines to $OUT. Nothing was changed."
