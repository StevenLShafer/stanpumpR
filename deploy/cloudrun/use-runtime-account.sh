#!/usr/bin/env bash
# Run the API as a service account that has no roles, in place of the project's
# default compute account (which has Editor on the whole project). If code ever
# ran inside the container, this is what decides how far it reaches.
#
# It CHANGES the service: one new revision. Requests in flight finish on the
# old one. Do not run it while an auditor is working on the live service.
#
#   cd ~/stanpumpR && git pull && bash deploy/cloudrun/use-runtime-account.sh
#
# It shows what it will do and asks before doing it. Running it again when the
# switch is already made does nothing. To go back, it prints the one command.

set -euo pipefail

P="${PROJECT:-stanpumpr-api}"
R="${REGION:-us-central1}"
S="${SERVICE:-stanpumpr-api}"
NAME="${RUNTIME_ACCOUNT:-stanpumpr-api-run}"
SA="$NAME@$P.iam.gserviceaccount.com"
# Where the checks at the end are sent: API_HOST if given, the public address
# for the service this script is written for, else the service's own URL.
HOST="${API_HOST:-}"
if [ -z "$HOST" ] && [ "$S" = "stanpumpr-api" ] && [ "$P" = "stanpumpr-api" ] \
   && [ "$R" = "us-central1" ]; then
  HOST="https://api.stanpumpr.io"
fi

current="$(gcloud run services describe "$S" --region "$R" --project "$P" \
  --format="value(spec.template.spec.serviceAccountName)")"
revision="$(gcloud run services describe "$S" --region "$R" --project "$P" \
  --format="value(status.latestReadyRevisionName)")"

if [ "$current" = "$SA" ]; then
  echo "The service already runs as $SA (revision $revision). Nothing to do."
  exit 0
fi

# The account that builds and deploys must be allowed to deploy the service
# as the new account. It is read from the latest build.
build="$(gcloud builds list --project "$P" --limit 1 --format="value(serviceAccount)")"
build="${build##*/}"
if [ -z "$build" ]; then
  echo "Could not read which account the builds run as. Nothing was changed." >&2
  exit 1
fi

if gcloud iam service-accounts describe "$SA" --project "$P" >/dev/null 2>&1; then
  exists="exists already"
  # An account that exists may have been given roles since. The point of the
  # switch is an account with none, so say what it holds and stop.
  roles="$(gcloud projects get-iam-policy "$P" --flatten="bindings[].members" \
    --filter="bindings.members:serviceAccount:$SA" --format="value(bindings.role)")"
  if [ -n "$roles" ]; then
    echo "$SA already holds roles in the project:" >&2
    echo "$roles" >&2
    echo "Nothing was changed. Remove them, or name another account in RUNTIME_ACCOUNT." >&2
    exit 1
  fi
else
  exists="will be created, with no roles"
fi

cat <<PLAN

Service      $S ($R, project $P)
Runs as now  $current   (revision $revision)
Will run as  $SA   ($exists)
Builds as    $build   (will be allowed to deploy as the new account)

This makes one new revision of the live service.
PLAN
read -r -p "Type yes to go ahead: " answer
if [ "$answer" != "yes" ]; then
  echo "Nothing was changed."
  exit 0
fi

if [ "$exists" != "exists already" ]; then
  gcloud iam service-accounts create "$NAME" --project "$P" \
    --display-name "stanpumpR API runtime (no roles)"
fi

gcloud iam service-accounts add-iam-policy-binding "$SA" --project "$P" \
  --member "serviceAccount:$build" --role roles/iam.serviceAccountUser >/dev/null
echo "Allowed $build to deploy as $SA."

# Said before the change, so it is on the screen whatever happens next.
echo
echo "To go back to the earlier account at any time:"
echo "  gcloud run services update $S --region $R --project $P --service-account $current"
echo

gcloud run services update "$S" --region "$R" --project "$P" --service-account "$SA"

if [ -z "$HOST" ]; then
  HOST="$(gcloud run services describe "$S" --region "$R" --project "$P" \
    --format="value(status.url)")"
fi

echo
echo "== After the switch"
gcloud run services describe "$S" --region "$R" --project "$P" \
  --format="value(spec.template.spec.serviceAccountName, status.latestReadyRevisionName)"
echo "Traffic (it should all be on the latest revision):"
gcloud run services describe "$S" --region "$R" --project "$P" \
  --format="table[no-heading](status.traffic.revisionName, status.traffic.percent, status.traffic.latestRevision)"
echo "Checking $HOST"
failed=0
for path in /health /tci/v1/health /gas/v1/health /tdm/v1/health /digests/v1/health; do
  code="$(curl -s -o /dev/null -w '%{http_code}' --max-time 60 "$HOST$path" || true)"
  printf '%s  %s\n' "$path" "${code:-no answer}"
  [ "$code" = "200" ] || failed=1
done
printf '/digests/v1/search  '
card="$(curl -s --max-time 60 -w '\n%{http_code}' "$HOST/digests/v1/search?q=propofol&limit=1" || true)"
code="${card##*$'\n'}"
printf '%s  %s\n' "${code:-no answer}" "${card:0:200}"
[ "$code" = "200" ] || failed=1
echo
if [ "$failed" -ne 0 ]; then
  echo "A check did not answer 200. The service now runs as $SA." >&2
  echo "To go back to the earlier account:" >&2
  echo "  gcloud run services update $S --region $R --project $P --service-account $current" >&2
  exit 1
fi
echo "Every check answered 200. The service now runs as $SA."
echo "To go back to the earlier account:"
echo "  gcloud run services update $S --region $R --project $P --service-account $current"
echo "(Going back leaves $build allowed to deploy as $SA, which does no harm"
echo " while that account has no roles.)"
