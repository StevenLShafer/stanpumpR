# Rebuild the catalog of digest cards the package ships,
# inst/extdata/digestIndex.csv (R/digests.R): one row per card in
# papers/digests, from its header and its title.  The Help tab's drug pages
# list a drug's cards from it, and a server without the cards searches it.
#
# Run from the repository's root:
#   Rscript data-raw/digestIndex.R
#
# It is run weekly by .github/workflows/digest-index.yaml, not with every
# pull request that adds a card (Steven L. Shafer, 2026-12-25).

source("R/fda-labels.R")   # DIGESTS_URL
source("R/digests.R")

n <- digestCatalogWrite("papers/digests", "inst/extdata/digestIndex.csv")
cat(n, "digest cards in inst/extdata/digestIndex.csv\n")
