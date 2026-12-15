#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# Build the attachment for the external audit of the Bayesian update and
# Suggest a schedule (docs/audits/bayesian-schedule-audit/PROMPT.md): the code,
# the statistics and the mathematics, not the UI.  Written 2026-12-15 at
# Steven L. Shafer's request ("I want an adversarial audit of the code, the
# statistics, and the mathematics. Not the UI.").
#
# An auditor that can read the public repository (Devin) needs no bundle: the
# prompt names the commit.  One that cannot (Gemini in Antigravity, ChatGPT)
# is given this zip.  It holds only files from the public repository, at the
# PINNED commit so that every line number an auditor cites can be checked
# against the same text: no paper, no digest card, no patient data.
#
# Writes OUTDIR/stanpumpR-bayesian-schedule-audit-<commit>/ and its zip:
#   stanpumpR/...             the files below, as committed at the pinned commit
#   CORE-NUMBERED.txt         the files an auditor must read, concatenated,
#                             every line numbered, the path repeated every 100
#                             lines
#   SUPPLEMENT-NUMBERED.txt   the rest the same way (the engine around them,
#                             constants, example drug models, AGENTS.md)
#   INDEX.md                  every file with its permalink and line count, and
#                             every function and constant with its line
#   MANIFEST.sha256           checksums
# Antigravity takes no zip of more than 100 files (Shafer, 2026-12-02): the
# script stops if the bundle would hold more.
#
# Usage:
#   docs/audits/bayesian-schedule-audit/make-bundle.sh OUTDIR
# Environment:
#   STANPUMPR_COMMIT  default the commit PROMPT.md names
# -----------------------------------------------------------------------------
set -euo pipefail

STANPUMPR_COMMIT="${STANPUMPR_COMMIT:-99a5e360b22fd82dfe27aefafcdf599e0c8b586a}"
STANPUMPR_URL="https://github.com/StevenLShafer/stanpumpR"
MAX_FILES=100

OUT="${1:?usage: make-bundle.sh OUTDIR}"
REPO="$(git -C "$(dirname "$0")" rev-parse --show-toplevel)"
STANPUMPR_COMMIT="$(git -C "$REPO" rev-parse "${STANPUMPR_COMMIT}^{commit}")"
NAME="stanpumpR-bayesian-schedule-audit-${STANPUMPR_COMMIT:0:7}"
DEST="$OUT/$NAME"

# The files an auditor must read
CORE=(
  R/bayesian.R
  R/bayesian-server.R
  R/tdm-schedule.R
  R/tdm-schedule-server.R
  R/simulationTimeGrid.R
  R/drug-pipeline.R
  tests/testthat/test-bayesian.R
  tests/testthat/test-tdm-schedule.R
  tests/testthat/test-tdm-schedule-course.R
  tests/testthat/test-tdm-schedule-review.R
  tests/testthat/test-tdm-schedule-scenarios.R
  tests/testthat/test-tdm-schedule-physiology.R
  docs/tdm-dose-schedule.md
  docs/bayesian-tdm-review.md
  inst/app-help/models/bayesian.md
  inst/app-help/models/tdm-schedule.md
  inst/app-help/scenarios/warfarin-bayesian-inr.md
  inst/app-help/scenarios/amiodarone-level-taper.md
  inst/app-help/scenarios/methotrexate-individualized-course.md
)
# What they call or read: the engine's entry points, the schedule rules, the
# constants, the example drugs, the app's wiring and the project's notes
SUPPLEMENT=(
  AGENTS.md
  R/constants.R
  R/getDrugPK.R
  R/simCpCe.R
  R/scheduled.R
  R/stop-administration.R
  R/inr.R
  R/modelSelection.R
  R/drugs_amiodarone.R
  R/drugs_vancomycin.R
  R/drugs_warfarin.R
  R/drugs_lamotrigine.R
  R/drugs_methotrexateIbarra.R
  R/drugs_methotrexatePediatric.R
  R/app_server.R
  R/help-scenarios.R
  tests/testthat/helpers.R
  tests/testthat/test-api-pk-multipliers.R
)

rm -rf "$DEST" "$OUT/$NAME.zip"
mkdir -p "$DEST"
for p in "${CORE[@]}" "${SUPPLEMENT[@]}"; do
  mkdir -p "$DEST/stanpumpR/$(dirname "$p")"
  git -C "$REPO" show "$STANPUMPR_COMMIT:$p" > "$DEST/stanpumpR/$p"
done

# --- INDEX.md ----------------------------------------------------------------
{
  echo "# Index of the audit bundle: the Bayesian update and Suggest a schedule"
  echo
  echo "stanpumpR at \`$STANPUMPR_COMMIT\` ($STANPUMPR_URL/tree/$STANPUMPR_COMMIT)."
  echo "Cite a line as \`R/tdm-schedule.R:376\` (the path in the repository)."
  echo
  echo "## Files"
  echo
  echo "| File | Lines | Read as | Permalink |"
  echo "|---|---|---|---|"
  for p in "${CORE[@]}"; do
    echo "| \`$p\` | $(wc -l < "$DEST/stanpumpR/$p") | core | $STANPUMPR_URL/blob/$STANPUMPR_COMMIT/$p |"
  done
  for p in "${SUPPLEMENT[@]}"; do
    echo "| \`$p\` | $(wc -l < "$DEST/stanpumpR/$p") | supplement | $STANPUMPR_URL/blob/$STANPUMPR_COMMIT/$p |"
  done
  echo
  echo "## Functions and constants (file:line: definition)"
  echo
  echo '```'
  (cd "$DEST/stanpumpR" && grep -n -E '^[A-Za-z.][A-Za-z0-9._]* *(<-|=) *function|^[A-Z][A-Z0-9_]{2,} *<-' \
     $(printf '%s\n' "${CORE[@]}" "${SUPPLEMENT[@]}" | grep '^R/.*\.R$') | cut -c1-160)
  echo '```'
} > "$DEST/INDEX.md"

# --- Numbered text -----------------------------------------------------------
numbered() {  # $1 output file, $2 title, then the repository paths
  local out="$1" title="$2"; shift 2
  {
    echo "stanpumpR audit bundle (the Bayesian update and Suggest a schedule): $title."
    echo "Every line numbered. stanpumpR commit $STANPUMPR_COMMIT."
    echo "Cite lines as <path>:<line>, e.g. R/tdm-schedule.R:376."
    for p in "$@"; do
      echo
      echo "===== FILE: $p ($(wc -l < "$DEST/stanpumpR/$p") lines) ====="
      awk -v p="$p" '
        NR > 1 && (NR - 1) % 100 == 0 { print "----- " p " continues -----" }
        { printf "%d: %s\n", NR, $0 }' "$DEST/stanpumpR/$p"
    done
  } > "$DEST/$out"
}
numbered CORE-NUMBERED.txt "core files" "${CORE[@]}"
numbered SUPPLEMENT-NUMBERED.txt "supplementary files" "${SUPPLEMENT[@]}"

# --- Manifest and zip --------------------------------------------------------
(cd "$DEST" && find . -type f ! -name MANIFEST.sha256 | LC_ALL=C sort | xargs sha256sum > MANIFEST.sha256)
count="$(find "$DEST" -type f | wc -l)"
if [ "$count" -gt "$MAX_FILES" ]; then
  echo "the bundle holds $count files, more than the $MAX_FILES Antigravity takes" >&2
  exit 1
fi
(cd "$OUT" && zip -qr "$NAME.zip" "$NAME")
echo "$OUT/$NAME.zip ($count files; CORE-NUMBERED.txt $(wc -c < "$DEST/CORE-NUMBERED.txt") bytes, SUPPLEMENT-NUMBERED.txt $(wc -c < "$DEST/SUPPLEMENT-NUMBERED.txt") bytes)"
