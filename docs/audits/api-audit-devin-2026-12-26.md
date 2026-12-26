# The API audit: Devin's report, 2026-12-26

The third of three auditors of `api-audit-prompt.md`, of the live build
`e59fe924fa18b6968fe108c6e944e4ed28792496` (the fixes for ChatGPT's and
Gemini's findings in it). Its verdict: pass with three live findings. Each
was reproduced here before anything was changed, and its quoted lines are in
the files as quoted.

## Findings, and what was done

| Finding | Reproduced | Done |
|---|---|---|
| B1. `POST /tdm/v1/fit` for mannitol: `levels[].Population` moves with the measured levels (19.99 against 43.09 for one patient and one dose) | Yes, and it is the design, not a leak: a level of mannitol is its osmolar gap, and the population line stands on the patient's own gap, as the app's panel draws it (`osmolarGapBaselineOf()`: "the baseline is the patient's, not the model's"). `Population` less `BaselineGap` was identical in the two requests (6.700 and 4.378) | The guide now says so (C2). No code change; a test holds the invariant |
| B2. `%00` in `/digests/v1/search` and `/digests/v1/cards/{id}` is a 500, the search's without `notice` | Yes, and wider than reported: a `%00` in the query string of ANY path of the Simulation, gas, TDM and digest APIs was plumber's own 500, in plumber's shape, because plumber decodes the query before any route. `%ZZ` in a card's name was a 500 too | The outer router has an error handler (`apiRouterError()`): an unreadable query string is a 400 in the APIs' shape, with the notice under `/digests/`. A card name that cannot be decoded is "not a card's name" (400) |
| B3. `/digests/v1/search` drops the words of `q` after the tenth without saying so | Yes (`utils::head(terms, 10)`): every word is required, so a dropped word returned cards that do not hold it | More than 10 different words is refused (400), as a value over 200 characters is. `digestSearch()` raises the same error for an R caller |
| C1, C2 (documentation) | The two sentences above | Rewritten in `inst/apidocs/api.md`; the status table gains the 400 for a query string |

## Not changed, and why

- **`/tci/v1` and an unreadable query string**: the TCI API's error codes are
  a closed list with none for a query string, and a meaning or a code is not
  added there without Steven Shafer's decision. Under that prefix the answer
  is now the TCI API's own 500 `INTERNAL`, in its shape, where it was
  plumber's. (A `%00` in a path segment there was already a clean 404.)

## Still for Steven Shafer to decide

- Whether `/tci/v1` should answer an unreadable query string with a 400, and
  under which code.
- The three TCI contract questions of the first audit
  (`api-audit-chatgpt-2026-12-26.md`).
- For the security audit: the three observations in
  `api-audit-gemini-2026-12-26.md`. Devin saw no version, path or stack trace
  in any header or error body, and its path-traversal attempts on
  `/digests/v1/cards/{id}` were refused.
