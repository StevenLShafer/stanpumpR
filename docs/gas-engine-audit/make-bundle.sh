#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# Build the attachment for the external audit of the inhaled-gas engine:
# round 1 (docs/gas-engine-audit/PROMPT.md, stanpumpR c90c33e, 2026-11-23),
# round 2 (PROMPT-2.md, stanpumpR 8c1ea1b, 2026-11-26), round 3 (PROMPT-3.md,
# 2026-11-30, after the gas engine expansion), round 4 (PROMPT-4.md,
# 2026-12-02, the whole of it: engine, physiology controls, Visualizer and
# documents) or round 5 (PROMPT-5.md, 2026-12-03: the Visualizer in every
# view, the mathematics, the events and the teaching scenarios), chosen by
# ROUND.
# Round 2 adds the files the changes since round 1 touched and
# CHANGES-SINCE-ROUND-1.diff, the diff of the gas engine's code and pages from
# c90c33e to the round-2 commit.  Round 3 adds the expansion's files (carbon
# dioxide, the volume conversions, the blood gas panels, the mathematics
# document and, where the commit has it, the physiology review) and
# CHANGES-SINCE-ROUND-2.diff, from 8c1ea1b to the round-3 commit.  Round 4 adds
# the Visualizer's JavaScript, the greenhouse calculation, the physiology
# table, the round-3 record and CHANGES-SINCE-ROUND-3.diff, and moves the
# Visualizer's R side and the dose-table rules into CORE-NUMBERED.txt.  Round 4
# has no default commit: give STANPUMPR_COMMIT, the commit its prompt names.
# Round 5 adds the whole of the Visualizer's source (JavaScript, CSS, HTML, its
# build script and every browser test), the machine screen's run and plan where
# the commit has them, the code an event passes through for the intravenous
# drugs (the event engine, convertState(), the PK rebuild, the bookmark, the
# workbook), every teaching scenario's page, the help's pictures (in the zip
# only: a binary file is never numbered), every test-gas-*.R the commit has,
# the round-4 record and CHANGES-SINCE-ROUND-4.diff, and reads the plot, the
# scenarios and the event path as core.  It has no default commit either.
#
# Writes, from PINNED commits so that every line number the auditors cite can
# be checked against the same text:
#   stanpumpR/...                the gas engine and everything around it, as
#                                committed at STANPUMPR_COMMIT
#   gasman/...                   GasMan's API source at GASMAN_COMMIT
#                                (github.com/rasman/gasmanonline, GPL-3.0)
#   CORE-NUMBERED.txt            the files an auditor must read, concatenated,
#                                each line numbered, the path repeated every 100
#                                lines (about 1 MB: fits a long-context model)
#   SUPPLEMENT-NUMBERED.txt      the rest of the stanpumpR files the same way
#                                (AGENTS.md, app_server.R, the IV physiology,
#                                the drug table, results CSVs, ...)
#   INDEX.md                     every file with its permalink and line count,
#                                and every function and constant with its line
#   MANIFEST.sha256              checksums
# then zips the folder.  The Eger chapter is not in the repository (it is a
# manuscript on the maintainer's Drive); pass its PDF as the second argument
# to include it.
#
# Usage:
#   docs/gas-engine-audit/make-bundle.sh OUTDIR [EGER_CHAPTER.pdf]
# Environment:
#   ROUND             1, 2, 3, 4 or 5 (default 3)
#   STANPUMPR_COMMIT  default the commit that round's prompt names
#   GASMAN_COMMIT     default the commit both prompts name
#   MAX_FILES         also write the bundle as NAME-part1.zip, -part2.zip, ...
#                     of at most this many files each (100 for Antigravity)
#   GASMAN_REPO       a local clone of rasman/gasmanonline to read from instead
#                     of fetching (it must contain GASMAN_COMMIT)
# -----------------------------------------------------------------------------
set -euo pipefail

ROUND="${ROUND:-3}"
ROUND1_COMMIT="c90c33e50346380960d5d86c5a991ca1bf35a1ff"
ROUND2_COMMIT="8c1ea1bd3610181226f087c2598ae48f5a17b0aa"
ROUND3_COMMIT="964b6feba251e86a814abd22f209cbc6ead3d2fb"
ROUND4_COMMIT="7259ecd68a85ca325a96a78da98e1622b32c9888"
case "$ROUND" in
  1) DEFAULT_COMMIT="$ROUND1_COMMIT" ;;
  2) DEFAULT_COMMIT="$ROUND2_COMMIT" ;;
  3) DEFAULT_COMMIT="$ROUND3_COMMIT" ;;
  4|5) DEFAULT_COMMIT="" ;;
  *) echo "ROUND must be 1, 2, 3, 4 or 5" >&2; exit 1 ;;
esac
STANPUMPR_COMMIT="${STANPUMPR_COMMIT:-$DEFAULT_COMMIT}"
if [ -z "$STANPUMPR_COMMIT" ]; then
  echo "round $ROUND has no default commit: set STANPUMPR_COMMIT" >&2
  exit 1
fi
STANPUMPR_COMMIT="$(git -C "$(dirname "$0")" rev-parse "${STANPUMPR_COMMIT}^{commit}")"
GASMAN_COMMIT="${GASMAN_COMMIT:-d3a2dd36f6be4582cdb7c26ccb860164d9f9983a}"
GASMAN_URL="https://github.com/rasman/gasmanonline"
STANPUMPR_URL="https://github.com/StevenLShafer/stanpumpR"

OUT="${1:?usage: make-bundle.sh OUTDIR [EGER_CHAPTER.pdf]}"
CHAPTER="${2:-}"
REPO="$(git -C "$(dirname "$0")" rev-parse --show-toplevel)"
SHORT="${STANPUMPR_COMMIT:0:7}"
if [ "$ROUND" = 1 ]; then
  NAME="stanpumpR-gas-audit-${SHORT}"
else
  NAME="stanpumpR-gas-audit-r${ROUND}-${SHORT}"
fi
DEST="$OUT/$NAME"

if [ -e "$DEST" ]; then
  echo "$DEST already exists; remove it or choose another OUTDIR" >&2
  exit 1
fi
mkdir -p "$DEST/stanpumpR" "$DEST/gasman"

git -C "$REPO" cat-file -e "${STANPUMPR_COMMIT}^{commit}" 2>/dev/null || {
  echo "stanpumpR commit $STANPUMPR_COMMIT is not in $REPO; fetch it first" >&2
  exit 1
}

# --- stanpumpR files ---------------------------------------------------------
# The engine, the physiology that reaches it, the MAC interactions, the code
# that carries the Patient Profile to it, its documentation, its validation
# record and its tests.
STANPUMPR_FILES=(
  AGENTS.md
  DESCRIPTION
  R/advanceClosedFormGas.R
  R/advanceGasManBaseline.R
  R/gasProperties.R
  R/gasDrugEntries.R
  R/gasRecovery.R
  R/altitude.R
  R/arterialOxygen.R
  R/endobronchial.R
  R/physiology.R
  R/physiologyEvents.R
  R/opioidMacInteraction.R
  R/modelInteraction.R
  R/simulateDrugsWithCovariates.R
  R/pkSizeFactors.R
  R/lbmJames.R
  R/viewerRun.R
  R/constants.R
  R/app_server.R
  R/help-drugs.R
  inst/extdata/drugDefaults_global.csv
  inst/extdata/pregnancyRegistry.csv
  inst/app-help/inhaled-agents.md
  inst/app-help/patient-profile.md
  inst/app-help/validation.md
  inst/app-help/models/overview.md
  inst/app-help/models/gas-engine.md
  inst/app-help/models/gas-differences.md
  inst/app-help/models/opioid-mac.md
  inst/app-help/models/interaction.md
  inst/app-help/models/meac.md
  inst/app-help/models/physiology.md
  inst/app-help/models/physiology-and-pharmacokinetics.md
  inst/app-help/models/recovery.md
  inst/app-help/drugs/sevoflurane.md
  inst/app-help/drugs/isoflurane.md
  inst/app-help/drugs/desflurane.md
  inst/app-help/drugs/nitrousOxide.md
  inst/app-help/drugs/oxygen.md
  inst/app-help/drugs/air.md
  inst/app-help/drugs/ventilation.md
  docs/weight-adjustment.md
  tests/testthat/helpers.R
  tests/testthat/test-gas-engine.R
  tests/testthat/test-gas-convergence.R
  tests/testthat/test-gas-entries.R
  tests/testthat/test-gas-recovery.R
  tests/testthat/test-gas-routing.R
  tests/testthat/test-gas-scenarios.R
  tests/testthat/test-gasman-baseline.R
  tests/testthat/test-altitude.R
  tests/testthat/test-arterial-oxygen.R
  tests/testthat/test-endobronchial.R
  tests/testthat/test-physiology.R
  tests/testthat/test-physiology-events.R
  tests/testthat/test-opioid-mac.R
  tests/testthat/test-ui-audit-carbon3-gas.R
  tests/testthat/test-ui-audit-carbon4-gas.R
  tests/testthat/test-coderabbit-730-gas.R
)
# Round 2: what the changes since round 1 added or touched, the record of
# round 1, and the gas scenarios' pages (James Philip will read them)
if [ "$ROUND" -ge 2 ]; then
  STANPUMPR_FILES+=(
    R/physiologyRibbon.R
    R/derivedSeries.R
    R/simulationPlot.R
    R/help-scenarios.R
    inst/app-help/models/fat-free-mass.md
    inst/app-help/scenarios/emergence-desflurane.md
    inst/app-help/scenarios/emergence-sevoflurane.md
    inst/app-help/scenarios/mac-and-age.md
    inst/app-help/scenarios/opioid-mac-interaction.md
    inst/app-help/scenarios/second-gas-effect.md
    inst/app-help/scenarios/sevoflurane-washin.md
    inst/app-help/scenarios/visualizer-nitrous-oxide.md
    inst/app-help/scenarios/visualizer-sevoflurane-emergence.md
    inst/app-help/scenarios/visualizer-sevoflurane-overpressure.md
    inst/app-help/scenarios/visualizer-sevoflurane-washin.md
    docs/gas-engine-audit/chatgpt-2026-11-23-assessment.md
    docs/gas-engine-audit/gemini-2026-11-23-assessment.md
    tests/testthat/test-brain-mac.R
    tests/testthat/test-gas-body-composition.R
    tests/testthat/test-physiology-ribbon.R
    tests/testthat/test-gas-audit-chatgpt.R
    tests/testthat/test-gas-audit-gemini.R
    tests/testthat/test-coderabbit-858.R
  )
fi
# Round 3: the gas engine expansion (pieces 1 to 9), its mathematics, the
# record of round 2, and the code that carries the gases to the plot and the
# dose table
if [ "$ROUND" -ge 3 ]; then
  STANPUMPR_FILES+=(
    R/gasCarbonDioxide.R
    R/input-tables.R
    R/startup-drugs.R
    R/patient-fields.R
    docs/gas-engine-mathematics.tex
    docs/gas-engine-expansion.md
    docs/gas-engine-expansion-mathematics.md
    docs/gas-engine-audit/PROMPT-2.md
    docs/gas-engine-audit/chatgpt-2026-11-26-round2-assessment.md
    inst/app-help/graph-options.md
    inst/app-help/references.md
    tests/testthat/test-gas-audit-chatgpt-r2.R
    tests/testthat/test-gas-volumes.R
    tests/testthat/test-gas-shunt.R
    tests/testthat/test-gas-solubility.R
    tests/testthat/test-gas-fresh-gas-ventilation.R
    tests/testthat/test-gas-metabolism.R
    tests/testthat/test-gas-carbon-dioxide.R
    tests/testthat/test-oxygen-dissociation.R
    tests/testthat/test-gas-blood-gases.R
    tests/testthat/test-input-tables.R
    tests/testthat/test-startup-drugs.R
    tests/testthat/test-draw-dosed-drugs.R
    tests/testthat/test-viewer.R
  )
  # In the bundle only where the commit has it: the physiology review was
  # written with the round-3 prompt, so a commit before its merge lacks it.
  for f in docs/gas-engine-physiology.tex; do
    if git -C "$REPO" cat-file -e "$STANPUMPR_COMMIT:$f" 2>/dev/null; then
      STANPUMPR_FILES+=("$f")
    fi
  done
fi
# Round 4: the Visualizer's JavaScript, the greenhouse calculation, the
# physiology table, the record of round 3, and the tests since
if [ "$ROUND" -ge 4 ]; then
  STANPUMPR_FILES+=(
    R/gasGreenhouse.R
    inst/extdata/physiologyParameters.csv
    inst/app-help/models/compartments.md
    tools/viewer/README.md
    tools/viewer/tests/viewer-injection.test.mjs
    docs/gas-engine-audit/PROMPT-3.md
    docs/gas-engine-audit/devin-2026-11-30-round3-assessment.md
    docs/gas-engine-audit/round3-synthesis.md
    tests/testthat/test-gas-audit-round3.R
    tests/testthat/test-gas-circle-volume.R
    tests/testthat/test-gas-fresh-gas-compensation.R
    tests/testthat/test-gas-greenhouse.R
    tests/testthat/test-hypoxia-stop.R
    tests/testthat/test-ui-audit-carbon3-viewer.R
  )
  mapfile -t VIEWER < <(git -C "$REPO" ls-tree -r --name-only "$STANPUMPR_COMMIT" -- tools/viewer/src |
    grep -E '\.js$')
  STANPUMPR_FILES+=("${VIEWER[@]}")
  # In the bundle only where the commit has it
  for f in tests/testthat/test-gas-vaporizer.R; do
    if git -C "$REPO" cat-file -e "$STANPUMPR_COMMIT:$f" 2>/dev/null; then
      STANPUMPR_FILES+=("$f")
    fi
  done
fi
# Round 5: the Visualizer whole (every view, the windows that play in step,
# the build and the browser tests), the path of an event through the
# intravenous drugs, the plot, the bookmark and the workbook, the teaching
# scenarios with their pages and pictures, the record of round 4, and every
# gas test the commit has
if [ "$ROUND" -ge 5 ]; then
  STANPUMPR_FILES+=(
    R/advanceClosedForm1.R
    R/convertState.R
    R/simCpCe.R
    R/getDrugPK.R
    R/drug-pipeline.R
    R/bookmark-restore.R
    R/sendSlide.R
    R/utils-time.R
    R/help-server.R
    R/deep-links.R
    tools/viewer/build/build.mjs
    docs/visualizer-machine-screen/README.md
    docs/gas-engine-audit/PROMPT-4.md
    docs/gas-engine-audit/round4-assessment.md
    tests/testthat/test-help-scenarios.R
    tests/testthat/test-deep-links.R
  )
  # Whole directories and patterns, whatever the commit holds of them
  mapfile -t ROUND5 < <(
    git -C "$REPO" ls-tree -r --name-only "$STANPUMPR_COMMIT" -- \
      tools/viewer/src tools/viewer/tests inst/app-help/scenarios inst/www/help tests/testthat |
      grep -E '^tools/viewer/src/.*\.(js|css|html)$|^tools/viewer/tests/|^inst/app-help/scenarios/.*\.md$|^inst/www/help/.*\.png$|^tests/testthat/test-gas-.*\.R$')
  STANPUMPR_FILES+=("${ROUND5[@]}")
  # In the bundle only where the commit has it: the machine screen was being
  # built while the round-5 prompt was written.
  for f in R/gasMachine.R tests/testthat/test-gas-machine.R; do
    if git -C "$REPO" cat-file -e "$STANPUMPR_COMMIT:$f" 2>/dev/null; then
      STANPUMPR_FILES+=("$f")
    fi
  done
  # A file an earlier round listed and a pattern here both name is taken once
  mapfile -t STANPUMPR_FILES < <(printf '%s\n' "${STANPUMPR_FILES[@]}" | awk '!seen[$0]++')
fi
# Whole directories
mapfile -t VALIDATION < <(git -C "$REPO" ls-tree -r --name-only "$STANPUMPR_COMMIT" -- inst/validation)
STANPUMPR_FILES+=("${VALIDATION[@]}")

for f in "${STANPUMPR_FILES[@]}"; do
  if ! git -C "$REPO" cat-file -e "$STANPUMPR_COMMIT:$f" 2>/dev/null; then
    echo "missing at $STANPUMPR_COMMIT: $f" >&2
    exit 1
  fi
  mkdir -p "$DEST/stanpumpR/$(dirname "$f")"
  git -C "$REPO" show "$STANPUMPR_COMMIT:$f" > "$DEST/stanpumpR/$f"
done

# --- GasMan files ------------------------------------------------------------
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
if [ -n "${GASMAN_REPO:-}" ]; then
  GM="$GASMAN_REPO"
else
  GM="$TMP/gasmanonline"
  git init -q "$GM"
  git -C "$GM" remote add origin "$GASMAN_URL"
  GIT_LFS_SKIP_SMUDGE=1 git -C "$GM" fetch -q --depth 1 origin "$GASMAN_COMMIT"
fi
git -C "$GM" cat-file -e "${GASMAN_COMMIT}^{commit}" || {
  echo "GasMan commit $GASMAN_COMMIT not found in $GM" >&2
  exit 1
}
mapfile -t GASMAN_FILES < <(
  git -C "$GM" ls-tree -r --name-only "$GASMAN_COMMIT" -- LICENSE README.md gasman_api |
    grep -v '/importLibraries/' |
    grep -E '\.(cpp|h|ini|md|json|R|py|m|txt)$|/LICENSE$|^LICENSE$|CMakeLists\.txt$|Makefile$'
)
for f in "${GASMAN_FILES[@]}"; do
  mkdir -p "$DEST/gasman/$(dirname "$f")"
  git -C "$GM" show "$GASMAN_COMMIT:$f" > "$DEST/gasman/$f"
done

# --- The chapter -------------------------------------------------------------
if [ -n "$CHAPTER" ]; then
  cp "$CHAPTER" "$DEST/$(basename "$CHAPTER")"
fi

# --- What changed since the round before -----------------------------------
# The diff, from the round-1 commit to this one, of the bundled files that
# existed at both (a file added since is in the bundle whole), leaving out the
# CSVs and the files whose changes are mostly elsewhere in the program
# (AGENTS.md, docs/, constants.R, help-drugs.R), so the auditor can see what
# the fixes and the features since round 1 changed.
if [ "$ROUND" -ge 2 ]; then
  PREVIOUS=$((ROUND - 1))
  case "$ROUND" in
    2) PREVIOUS_COMMIT="$ROUND1_COMMIT" ;;
    3) PREVIOUS_COMMIT="$ROUND2_COMMIT" ;;
    4) PREVIOUS_COMMIT="$ROUND3_COMMIT" ;;
    *) PREVIOUS_COMMIT="$ROUND4_COMMIT" ;;
  esac
  git -C "$REPO" cat-file -e "${PREVIOUS_COMMIT}^{commit}" 2>/dev/null || {
    echo "round-$PREVIOUS commit $PREVIOUS_COMMIT is not in $REPO; fetch it first" >&2
    exit 1
  }
  # (round 4 audits the documents and the physiology table too, so their
  # changes are in its diff: the two LaTeX documents and the table, with
  # AGENTS.md; CodeRabbit on PR 1171)
  if [ "$ROUND" -ge 4 ]; then
    NOT_DIFFED='^inst/extdata/(drugDefaults_global|pregnancyRegistry)\.csv$|^inst/validation/|^docs/gas-engine-audit/|^docs/gas-engine-expansion|^docs/weight-adjustment\.md$|^R/constants\.R$|^R/help-drugs\.R$'
  else
    NOT_DIFFED='\.csv$|^AGENTS\.md$|^docs/|^R/constants\.R$|^R/help-drugs\.R$'
  fi
  # (round 5: a picture has no diff to read; getDrugPK.R is diffed, its
  # pkRebuildArgs() fix being one of Part E's two, CodeRabbit on PR 1188)
  if [ "$ROUND" -ge 5 ]; then
    NOT_DIFFED="$NOT_DIFFED"'|\.png$'
  fi
  mapfile -t DIFFED < <(printf '%s\n' "${STANPUMPR_FILES[@]}" | grep -v -E "$NOT_DIFFED")
  {
    echo "# Changes to the gas engine's files from round $PREVIOUS to round $ROUND"
    echo "# git diff --diff-filter=M ${PREVIOUS_COMMIT:0:7} ${STANPUMPR_COMMIT:0:7}"
    echo "# Files added since round $PREVIOUS are in the bundle whole and not repeated here."
    echo "# Paths are repository paths; in the bundle they are under stanpumpR/."
    echo "# The commits that touched these files:"
    git -C "$REPO" log --format='#   %h %s' "$PREVIOUS_COMMIT..$STANPUMPR_COMMIT" -- "${DIFFED[@]}"
    echo
    git -C "$REPO" diff --diff-filter=M "$PREVIOUS_COMMIT" "$STANPUMPR_COMMIT" -- "${DIFFED[@]}"
  } > "$DEST/CHANGES-SINCE-ROUND-$PREVIOUS.diff"
fi

# --- INDEX.md ----------------------------------------------------------------
permalink() {  # bundle path -> permalink at the pinned commit
  case "$1" in
    stanpumpR/*) echo "$STANPUMPR_URL/blob/$STANPUMPR_COMMIT/${1#stanpumpR/}" ;;
    gasman/*)    echo "$GASMAN_URL/blob/$GASMAN_COMMIT/${1#gasman/}" ;;
  esac
}
{
  echo "# Index of the gas-engine audit bundle (round $ROUND)"
  echo
  echo "- stanpumpR at \`$STANPUMPR_COMMIT\` ($STANPUMPR_URL/tree/$STANPUMPR_COMMIT)"
  echo "- GasMan at \`$GASMAN_COMMIT\` ($GASMAN_URL/tree/$GASMAN_COMMIT)"
  echo
  echo "Cite a line as \`stanpumpR/R/file.R:123\` or \`gasman/gasman_api/gasmanAPI/GasDoc.cpp:123\`."
  echo
  echo "## Files"
  echo
  echo "| File | Lines | Permalink |"
  echo "|---|---|---|"
  (cd "$DEST" && find stanpumpR gasman -type f | LC_ALL=C sort) | while read -r p; do
    case "$p" in
      *.png) echo "| \`$p\` | binary, $(wc -c < "$DEST/$p") bytes | $(permalink "$p") |" ;;
      *)     echo "| \`$p\` | $(wc -l < "$DEST/$p") | $(permalink "$p") |" ;;
    esac
  done
  echo
  echo "## stanpumpR functions and constants (file:line: definition)"
  echo
  echo '```'
  (cd "$DEST" && grep -n -E '^[A-Za-z.][A-Za-z0-9._]* *(<-|=) *function|^[A-Z][A-Z0-9_]{2,} *<-' \
     $(find stanpumpR/R -name '*.R' | LC_ALL=C sort) | cut -c1-160)
  echo '```'
  echo
  echo "## GasMan functions (file:line: definition)"
  echo
  echo '```'
  (cd "$DEST" && grep -n -E '^[A-Za-z].*[A-Za-z_]+::~?[A-Za-z_]+\(' \
     $(find gasman -name '*.cpp' | LC_ALL=C sort) | cut -c1-160)
  echo '```'
} > "$DEST/INDEX.md"

# --- Numbered text ----------------------------------------------------------
# Files left out of CORE-NUMBERED.txt: large, or read only for one check.
# They are in the zip, in INDEX.md and, for stanpumpR, in SUPPLEMENT-NUMBERED.txt.
SUPPLEMENT_RE='^stanpumpR/(AGENTS\.md|R/app_server\.R|R/viewerRun\.R|R/constants\.R|R/help-drugs\.R|R/simulationPlot\.R|R/help-scenarios\.R|R/input-tables\.R|R/startup-drugs\.R|R/patient-fields\.R|docs/gas-engine-audit/.*|docs/gas-engine-expansion.*\.md|inst/app-help/references\.md|inst/app-help/graph-options\.md|tests/testthat/test-input-tables\.R|tests/testthat/test-startup-drugs\.R|tests/testthat/test-draw-dosed-drugs\.R|tests/testthat/test-viewer\.R|inst/extdata/drugDefaults_global\.csv|inst/extdata/pregnancyRegistry\.csv|inst/validation/.*\.csv|inst/app-help/models/physiology-and-pharmacokinetics\.md|docs/weight-adjustment\.md|tests/testthat/test-physiology\.R|tests/testthat/test-physiology-events\.R|tests/testthat/helpers\.R)$'
# Round 4 reads the Visualizer's R side and the dose-table rules as core, and
# keeps the tests, the physiology table and the long viewer test as supplement
if [ "$ROUND" -ge 4 ]; then
  SUPPLEMENT_RE="${SUPPLEMENT_RE/R\/viewerRun\\.R|/}"
  SUPPLEMENT_RE="${SUPPLEMENT_RE/R\/input-tables\\.R|/}"
  SUPPLEMENT_RE="${SUPPLEMENT_RE%)\$}|tests/testthat/.*|tools/viewer/tests/.*|inst/extdata/physiologyParameters\.csv)\$"
fi
# Round 5 audits the events, the scenarios and the Visualizer's own tests, so
# the plot, the scenario list and the browser tests are core; the intravenous
# code an event passes through is core too, except getDrugPK.R (large, read
# for one function, pkRebuildArgs()), the workbook and the time helpers
if [ "$ROUND" -ge 5 ]; then
  SUPPLEMENT_RE="${SUPPLEMENT_RE/R\/simulationPlot\\.R|/}"
  SUPPLEMENT_RE="${SUPPLEMENT_RE/R\/help-scenarios\\.R|/}"
  SUPPLEMENT_RE="${SUPPLEMENT_RE/|tools\/viewer\/tests\/.\*/}"
  SUPPLEMENT_RE="${SUPPLEMENT_RE%)\$}|R/getDrugPK\.R|R/sendSlide\.R|R/utils-time\.R|R/simCpCe\.R|R/drug-pipeline\.R|R/help-server\.R|R/deep-links\.R|tools/viewer/build/.*)\$"
fi
# Round 5 has no GasMan part and no interaction part, so what only those
# read moves to the supplement, with the pages of the scenarios that have no
# inhaled agent and no ventilator (found by their text), to keep
# CORE-NUMBERED.txt near round 4's size
SUPPLEMENT_EXTRA=()
if [ "$ROUND" -ge 5 ]; then
  SUPPLEMENT_RE="${SUPPLEMENT_RE%)\$}|R/advanceGasManBaseline\.R|R/opioidMacInteraction\.R|R/modelInteraction\.R|R/pkSizeFactors\.R|R/lbmJames\.R|R/derivedSeries\.R|inst/validation/.*|inst/app-help/validation\.md|inst/app-help/patient-profile\.md|inst/app-help/models/(overview|opioid-mac|interaction|meac|fat-free-mass)\.md)\$|^gasman/"
  mapfile -t SUPPLEMENT_EXTRA < <(cd "$DEST" &&
    grep -L -i -E 'sevoflurane|isoflurane|desflurane|nitrous|ventilat' \
      stanpumpR/inst/app-help/scenarios/*.md || true)
fi
# Never numbered: GasMan's licence text, build tooling and examples, and any
# binary file (round 5's pictures are in the zip and in INDEX.md only)
UNNUMBERED_RE='^gasman/(LICENSE|gasman_api/(examples|run|convert|GasManWeb)/.*|.*CMake.*|.*Makefile)$|\.(png|jpg|jpeg|gif|pdf)$'

numbered() {  # $1 output file, $2 title, then the bundle paths
  local out="$1" title="$2"; shift 2
  {
    echo "stanpumpR gas-engine audit bundle: $title. Every line numbered."
    echo "stanpumpR commit $STANPUMPR_COMMIT; GasMan commit $GASMAN_COMMIT."
    echo "Cite lines as <path>:<line>, e.g. stanpumpR/R/advanceClosedFormGas.R:572."
    for p in "$@"; do
      echo
      echo "===== FILE: $p ($(wc -l < "$DEST/$p") lines) ====="
      awk -v p="$p" '
        NR > 1 && (NR - 1) % 100 == 0 { print "----- " p " continues -----" }
        { printf "%d: %s\n", NR, $0 }' "$DEST/$p"
    done
  } > "$DEST/$out"
}
mapfile -t ALLPATHS < <(cd "$DEST" && find stanpumpR gasman -type f | LC_ALL=C sort)
CORE=(); SUPP=()
for p in "${ALLPATHS[@]}"; do
  if [[ "$p" =~ $UNNUMBERED_RE ]]; then continue
  elif [[ "$p" =~ $SUPPLEMENT_RE ]] ||
       [[ " ${SUPPLEMENT_EXTRA[*]} " == *" $p "* ]]; then SUPP+=("$p")
  else CORE+=("$p"); fi
done
if [ "$ROUND" -ge 5 ]; then
  numbered CORE-NUMBERED.txt "core files (engine, events, plot, Visualizer, scenarios, documentation)" "${CORE[@]}"
  numbered SUPPLEMENT-NUMBERED.txt "supplementary files (the rest of stanpumpR, the tests, GasMan's source)" "${SUPP[@]}"
else
  numbered CORE-NUMBERED.txt "core files (engine, GasMan source, documentation, gas tests)" "${CORE[@]}"
  numbered SUPPLEMENT-NUMBERED.txt "supplementary stanpumpR files" "${SUPP[@]}"
fi

# --- Manifest and zip --------------------------------------------------------
(cd "$DEST" && find . -type f ! -name MANIFEST.sha256 | LC_ALL=C sort | xargs sha256sum > MANIFEST.sha256)
(cd "$OUT" && zip -qr "$NAME.zip" "$NAME")
echo "$OUT/$NAME.zip"
# An auditor that cannot take a zip of more than so many files (Antigravity:
# 100; Steven L. Shafer, 2026-12-02) is given the same folder in parts,
# MAX_FILES files at most in each: part 1 has the numbered text, the index,
# the diff and the manifest, which are all an auditor that runs no code
# needs, and the parts unzip into one folder.
if [ -n "${MAX_FILES:-}" ]; then
  LIST="$TMP/files.txt"
  (cd "$OUT" && { find "$NAME" -maxdepth 1 -type f | LC_ALL=C sort
                  find "$NAME" -mindepth 2 -type f | LC_ALL=C sort; }) > "$LIST"
  # Only the numbered parts this script writes, never a copy saved under
  # another name beside them (Devin on PR 1174).
  for old in "$OUT/$NAME"-part*.zip; do
    case "${old##*-part}" in
      *[!0-9]*.zip|.zip) ;;
      *) rm -f "$old" ;;
    esac
  done
  split -l "$MAX_FILES" -d -a 2 "$LIST" "$TMP/part"
  n=0
  for part in "$TMP"/part[0-9][0-9]; do
    n=$((n + 1))
    (cd "$OUT" && zip -q "$NAME-part$n.zip" -@ < "$part")
    echo "$OUT/$NAME-part$n.zip ($(wc -l < "$part") files)"
  done
fi
echo "$(find "$DEST" -type f | wc -l) files; CORE-NUMBERED.txt $(wc -c < "$DEST/CORE-NUMBERED.txt") bytes, SUPPLEMENT-NUMBERED.txt $(wc -c < "$DEST/SUPPLEMENT-NUMBERED.txt") bytes"
