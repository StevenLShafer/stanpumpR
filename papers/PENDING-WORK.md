# Work that is waiting on a paper

`pending-work.csv` is the register of work that is **ready to do except that a paper is not here
yet**. Its purpose is narrow and worth stating plainly: it lets a pull request whose work is
*mostly* done be merged and closed without losing the part that could not be finished.

It is not a way of reviving an old branch. Steven L. Shafer, 2026-11-17:

> The key is that if a PR is archived, but more work is pending additional papers, nothing is lost
> in the archiving step.

So when the paper arrives, the work is done in a **new** pull request, written against whatever
master looks like then. Nothing is parked, nothing is rebased, nothing rots. The only thing that has
to survive is the *description* of what to do — which is why every row must stand on its own.

## Why not just `to_obtain`?

The registries' `to_obtain` column is the same idea and came first, and where a registry row exists
it remains the right place — it sits beside the readiness and the blocking issue, and
`_build/arrivals.py` already reads it. But `to_obtain` only exists where there is a registry row.
Pending work often is not one: a help page that cannot be written, a covariate that cannot be
applied, a card whose question the paper would answer, a band with no source. Those have nowhere
else to live.

So: **a registry row's pending paper goes in that row's `to_obtain`; everything else goes here.**
Do not write the same paper in both — `arrivals.py` reports from both and would say it twice.

## The columns

| Column | What goes in it |
|---|---|
| `pmid` | The PubMed id. One per row; a piece of work needing two papers gets two rows, because they arrive separately. |
| `drug` | The drug, or `-` where it is not about one. |
| `what_the_paper_would_let_us_do` | **The row's whole value.** Written so somebody who has never seen the original pull request can act on it: what is missing now, what the paper is expected to supply, and what changes once it does. "Confirm the parameters" is not enough; "the apparent volume is derived from the abstract's Vss and would be read directly from Table 2" is. |
| `where` | The files or rows it would touch, so the future session can find its footing. |
| `raised_in` | The pull request it came from — provenance, not a thing to reopen. |
| `raised_on` | ISO date. |
| `status` | `pending` until the paper arrives; `done` with the new PR number once the work lands, or `dropped` with the reason. A row that waits on a paper's **supplement**, the paper itself being archived, says `pending supplement`, or `pending supplement: <suffix>` for one file (`pending supplement: ESM1`): `_build/arrivals.py` then reports it as awaiting the supplement, not as ready, until such a file is filed (the download queue is keyed by PMID and cannot ask for a supplement; 2026-12-09). Rows are **not deleted**: a dropped row is the record that the question was asked and answered. |

## How a row gets acted on

`_build/arrivals.py` in the paper archive reads this file from `origin/master` along with every
registry's `to_obtain`, and reports a `pending` row whose PMID is now in the archive. That is the
only trigger; nothing watches a branch.

**Merge the row before archiving the pull request.** `arrivals.py` reads `origin/master`, so a row
that is still on the closed branch is invisible — which would lose exactly what this file exists to
keep.

## Appending to it, and the check that no row leaves

Every session appends at the end, so concurrent pull requests conflict here constantly. On
2026-11-30 five open pull requests appended within about two hours (#1094, #1100, #1102, #1103,
#1104) and one one-line pull request had to resolve this single file three times. **Every
resolution is an opportunity to drop another session's row**, and until that day nothing would have
noticed.

Two things reduce it. First, **key a new row by the pair** `(pmid, drug)`: a pmid may appear several
times under different drugs — `27458798` appears four times — and keying by the pair is what keeps
your append from contending with another session's in-place edit of the same paper (`11719729 /
ketamine` was added beside the existing `11719729 / esketamine` for exactly that reason). Second,
when you do resolve a conflict here, **keep both sides**: the file is append-only in spirit, so a
resolution almost never has to choose.

**And resolve it before you commit.** The check fails, strict or not, on a register that still holds
git's conflict markers (`<<<<<<<`, `=======`, `>>>>>>>`), naming the lines: read as CSV, the markers
become rows and both sides are kept, so a register committed with its conflict unresolved used to
pass with every key present (PR 1271, 2026-12-13). An earlier commit that holds markers is read as
the resolution that keeps both sides, so a conflict committed by mistake can be fixed forward in
the next commit, and fixing it by dropping a row still fails.

The check is `checkPendingWorkKeys()` in `data-raw/pendingWork.R`, which CI runs on every push and
pull request (`.github/workflows/fda-labels.yaml`). The rule it enforces is that **a merge never
loses a key**: for every merge on your side of history — the one CI checks out, and every merge
inside your own branch — it reads the register as each parent held it and as their merge base did,
and fails if any `(pmid, drug)` key carries fewer rows afterwards. An ordinary commit is free to
rewrite its own branch's rows, so correcting a pmid a commit after you added it is editing and not
losing; a merge is judged, because resolving a conflict here is the one moment you read another
session's row and decide its fate. Rows are not deleted, so there is nothing legitimate for it to
trip on: a row that is finished or unwanted keeps its key and changes its status.

Two of its rules are about counts, because a key may carry several rows. It demands the most any
parent carried, and — where the parents have a single merge base — also
`sum(parents) - (parents - 1) * base`, the three-way count, which is what notices that **both**
sides appended a different row under one key. Two papers with no PubMed ID both land under
`('-','-')`, and keeping only one of them used to pass.

To run it yourself, from the repository root:

```r
source("data-raw/pendingWork.R")
checkPendingWorkKeys()
```

The moment to run it is just after merging master into your branch, which is when this file's
conflict gets resolved: the merge's parents are then both sides, and it tells you whether your
resolution kept them. (`checkPendingWorkKeys("origin/master")` additionally asserts that *all* of
master's rows are present, which is true only once master has been merged in; on a branch that is
merely behind master it lists every row that landed meanwhile, and those are not losses.)

If it fails, the message names the key and prints every row the base held under it, so you can see
which one went. Put the row back. If a `pmid` or `drug` was itself wrong, restore the row, mark it
`dropped: <reason>`, and add the corrected row beside it — the record of the question survives
either way, which is the whole point of the file. The register's *shape* is checked separately, in
`tests/testthat/test-pending-work-register.R`, which also unit-tests the comparison.
