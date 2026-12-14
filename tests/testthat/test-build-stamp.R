# The commit a running copy reports (stanpumpRBuild()), and its last resort:
# reading it out of the checkout (commitFromCheckout()).
#
# This exists for a host that PUBLISHES FROM GIT and so runs neither deploy
# workflow -- Posit Connect Cloud writes no config.yml, so a session there said
# "commit not recorded" and could not be matched to a build, which an audit or
# a clinical report of a wrong number needs (measured on the soak,
# 2026-12-10).  Shafer's rule is that the publish sets the stamp and not a
# person (2026-12-13); on such a host the checkout IS what the publish left.

newRepo <- function(dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  run <- function(...) system2("git", c("-C", shQuote(dir), ...), stdout = TRUE, stderr = TRUE)
  run("init", "-q")
  run("config", "user.email", "t@example.com")
  run("config", "user.name", "T")
  writeLines("x", file.path(dir, "a.txt"))
  run("add", "a.txt")
  run("commit", "-q", "-m", "one")
  trimws(system2("git", c("-C", shQuote(dir), "rev-parse", "HEAD"), stdout = TRUE)[[1]])
}

test_that("the commit is read from a checkout without calling git", {
  skip_if(nchar(Sys.which("git")) == 0, "git is not on PATH")
  dir <- file.path(tempdir(), paste0("stamp-", as.integer(runif(1, 1e6, 9e6))))
  on.exit(unlink(dir, recursive = TRUE, force = TRUE), add = TRUE)
  sha <- newRepo(dir)
  expect_match(sha, "^[0-9a-f]{40}$")
  # a ref-based HEAD, which an ordinary checkout has
  expect_identical(commitFromCheckout(dir), sha)

  # a detached HEAD, which a publish usually leaves
  system2("git", c("-C", shQuote(dir), "checkout", "-q", "--detach", "HEAD"),
          stdout = TRUE, stderr = TRUE)
  expect_identical(commitFromCheckout(dir), sha)

  # a packed ref, where the loose ref file is gone
  system2("git", c("-C", shQuote(dir), "checkout", "-q", "-"), stdout = TRUE, stderr = TRUE)
  system2("git", c("-C", shQuote(dir), "pack-refs", "--all"), stdout = TRUE, stderr = TRUE)
  expect_identical(commitFromCheckout(dir), sha)
})

test_that("a worktree reads its own HEAD against the repository's refs", {
  skip_if(nchar(Sys.which("git")) == 0, "git is not on PATH")
  dir <- file.path(tempdir(), paste0("stamp-wt-", as.integer(runif(1, 1e6, 9e6))))
  on.exit(unlink(dir, recursive = TRUE, force = TRUE), add = TRUE)
  newRepo(dir)
  wt <- paste0(dir, "-tree")
  on.exit(unlink(wt, recursive = TRUE, force = TRUE), add = TRUE)
  system2("git", c("-C", shQuote(dir), "worktree", "add", "-q", shQuote(wt), "-b", "other"),
          stdout = TRUE, stderr = TRUE)
  want <- trimws(system2("git", c("-C", shQuote(wt), "rev-parse", "HEAD"), stdout = TRUE)[[1]])
  # Its .git is a FILE naming the real directory, and its refs live in the
  # repository it was cut from, which `commondir` names
  expect_true(file.exists(file.path(wt, ".git")))
  expect_false(dir.exists(file.path(wt, ".git")))
  expect_identical(commitFromCheckout(wt), want)
})

test_that("anything unreadable is no commit at all, never an error", {
  expect_true(is.na(commitFromCheckout(tempdir())))        # no .git
  expect_true(is.na(commitFromCheckout("/no/such/place"))) # no directory
  bare <- file.path(tempdir(), paste0("stamp-bad-", as.integer(runif(1, 1e6, 9e6))))
  dir.create(file.path(bare, ".git"), recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(bare, recursive = TRUE, force = TRUE), add = TRUE)
  expect_true(is.na(commitFromCheckout(bare)))             # .git with no HEAD
  writeLines("ref: refs/heads/gone", file.path(bare, ".git", "HEAD"))
  expect_true(is.na(commitFromCheckout(bare)))             # a ref that is not there
  writeLines("not a sha", file.path(bare, ".git", "HEAD"))
  expect_true(is.na(commitFromCheckout(bare)))             # junk
})

test_that("the checkout is the LAST resort, after config.yml and RemoteSha", {
  cfg <- function(...) list(...)
  expect_identical(stanpumpRBuild(description = list(Version = "1", RemoteSha = "aaaaaaaaaa"),
                                  config = cfg(commit = "cccccccccc"), soak = NULL,
                                  checkout = "dddddddddd")$commit, "cccccccccc")
  expect_identical(stanpumpRBuild(description = list(Version = "1", RemoteSha = "aaaaaaaaaa"),
                                  config = cfg(), soak = NULL,
                                  checkout = "dddddddddd")$commit, "aaaaaaaaaa")
  expect_identical(stanpumpRBuild(description = list(Version = "1"), config = cfg(), soak = NULL,
                                  checkout = "dddddddddd")$commit, "dddddddddd")
  # ... and with none of the three the label says so, as it did before
  expect_match(stanpumpRBuild(description = list(Version = "1"), config = cfg(), soak = NULL,
                              checkout = NA_character_)$label, "commit not recorded", fixed = TRUE)
})
