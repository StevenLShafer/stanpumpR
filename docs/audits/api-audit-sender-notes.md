# Sending the API audit prompt

Notes for whoever sends `api-audit-prompt.md` to an auditor. The prompt itself is sent whole, as it is; nothing in it is addressed to the sender.

This is the first of two audits of the public API. It asks whether the live service does what its documentation says and whether its numbers are right. The security audit is a separate prompt, written after the fixes from this one.

## Before each auditor

1. **Check the build has not moved.** `curl -s https://api.stanpumpr.io/health` must report `build` `e59fe924fa18b6968fe108c6e944e4ed28792496` (the build for the third auditor, Devin; the first, ChatGPT, read `90c8d70`, and the second, Gemini, `a7ac4eb`; their findings are in `api-audit-chatgpt-2026-12-26.md` and `api-audit-gemini-2026-12-26.md`). If the service was redeployed between auditors (to fix what the last one found), change the commit in section 1 of the prompt to the new one and make a new bundle of files at that commit.
2. **Give it the files, as files, at that commit.** Earlier audits went wrong where an auditor rebuilt a file from memory. The list is section 3 of the prompt. An auditor that can read GitHub may read the repository at that commit instead; say which in the cover note.
3. **Part B, the live service, is wanted from every auditor.** One with no way to send HTTP requests can do Parts A and C only and must say so at the top of its report. Do not accept a Part B written without requests actually sent.
4. **One auditor at a time.** Section 8 sends slow requests on purpose, and each instance answers one request at a time; two auditors at once would each report the other's delay.
5. **Retention.** The bundle holds no paper and no digest card, and the package is MIT. The auditor does read digest cards, through the public API, and a card is a derivative of a copyrighted paper, so Steven Shafer's rule for external audits applies: before sending, confirm on the account being used that the provider does not retain or train on the content. The cards themselves are public since 2026-12-25, by his decision, which is why reading them through the API is allowed at all.
6. Antigravity (Gemini) takes no zip of more than 100 files. and Gemini no upload over 8 MB. The bundle is well under both.

## Making the bundle

From a checkout of the repository:

```
COMMIT=e59fe924fa18b6968fe108c6e944e4ed28792496   # the `build` that /health reports
git archive --format=zip -o "api-audit-${COMMIT:0:7}.zip" "$COMMIT" \
  R/api-engines.R R/digests.R plumber.R R/tci-api-server.R R/tci-api.R inst/plumber/plumber.R \
  R/api.R R/api-docs.R R/gasEngineApi.R R/tdmEngineApp.R \
  inst/apidocs/api.md inst/app-help/apis.md inst/app-help/simulation-api.md inst/app-help/tci-api.md \
  inst/app-help/scripting.md docs/tci-api.md inst/api/openapi.json docs/api-hosting.md \
  deploy/cloudrun/Dockerfile deploy/cloudrun/cloudbuild.yaml .dockerignore \
  tests/testthat/test-api-engines.R tests/testthat/test-digests.R tests/testthat/test-api.R
```

`git archive` takes the files as they were at that commit, whatever the checkout holds now. The prompt is not in the archive, so that an older copy of it never travels beside the one sent: paste the current `docs/audits/api-audit-prompt.md` as the message.

## After each report

The report goes back to the Claude session that maintains the API. Every finding is reproduced before anything is changed; a finding that cannot be reproduced is set aside and said so. Fixes are merged and the service redeployed before the next auditor starts, so that each auditor reads a build with the last one's findings already fixed.

## The security audit

`api-security-audit-prompt.md` is the second audit: an authorized attack on the live service, written after the three functional audits' fixes were merged. It was first run on build `e5e23ac4411ac30a59ed295e583bbf5080f913e0` (ChatGPT, 2026-12-26, one finding, fixed in #1447) and is pinned now to the build with that fix, `e5e23ac4411ac30a59ed295e583bbf5080f913e0`, for a second run. The rules above hold for it too (check `/health` first, files at that commit, one auditor at a time, the retention check), with these differences:

- **Its build is its own.** For this audit `/health` must report `e5e23ac4411ac30a59ed295e583bbf5080f913e0`, which takes the place of the commit in step 1 above; that step's commit was the third functional auditor's.

- It sends hostile requests. Section 1 of the prompt holds the auditor to the three `api.` hosts, to about 3,000 requests one at a time, and to the least harmful proof of anything critical. Watch the Cloud Run request count and the billing alert while it runs.
- Do not redeploy while it runs.
- Its bundle is larger: it adds `R/constants.R`, the files where a drug's name becomes a model and a request becomes work (`R/getDrugPK.R`, `R/simulateDrugsWithCovariates.R`, `R/drug-pipeline.R`, `R/simCpCe.R`, `R/bayesian.R`), the security and TCI HTTP tests, the three functional audits' records and the first security audit's. The several hundred drug model files are left out; the prompt sends the auditor to the repository at the commit for those.

```
COMMIT=e5e23ac4411ac30a59ed295e583bbf5080f913e0
git archive --format=zip -o "api-security-audit-${COMMIT:0:7}.zip" "$COMMIT" \
  R/api-engines.R R/digests.R plumber.R R/tci-api-server.R R/tci-api.R inst/plumber/plumber.R \
  R/api.R R/api-docs.R R/gasEngineApi.R R/tdmEngineApp.R R/constants.R \
  R/getDrugPK.R R/simulateDrugsWithCovariates.R R/drug-pipeline.R R/simCpCe.R R/bayesian.R \
  inst/apidocs/api.md docs/tci-api.md inst/api/openapi.json docs/api-hosting.md \
  deploy/cloudrun/Dockerfile deploy/cloudrun/cloudbuild.yaml .dockerignore \
  tests/testthat/test-security-hardening.R tests/testthat/test-api-engines.R tests/testthat/test-digests.R \
  tests/testthat/test-api.R tests/testthat/test-tci-api-http.R \
  docs/audits/api-audit-chatgpt-2026-12-26.md docs/audits/api-audit-gemini-2026-12-26.md \
  docs/audits/api-audit-devin-2026-12-26.md docs/audits/api-security-audit-chatgpt-2026-12-26.md
```
