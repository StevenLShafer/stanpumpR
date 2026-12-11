# The build the app names in its debug log and the Source link's tooltip
# (stanpumpRBuild(), R/app_globals.R).  (Claude Code, 2026-10-14.)

test_that("the commit comes from the deploy's config first, then the DESCRIPTION, else is not recorded", {
  # soak = NULL throughout: these are about the commit, and the shipped marker
  # would otherwise add itself to every label.
  desc <- list(Version = "1.2.3", RemoteSha = "0c2bf5439c1b46a49e877e268a0f5fab1db6a75d")
  b <- stanpumpRBuild(desc, config = list(commit = "4da8bf7abcdef0123456789"), soak = NULL)
  expect_equal(b$version, "1.2.3")
  expect_equal(b$commit, "4da8bf7abcdef0123456789")
  expect_equal(b$label, "stanpumpR 1.2.3, commit 4da8bf7")

  b <- stanpumpRBuild(desc, config = list(debug = 0), soak = NULL)
  expect_equal(b$commit, "0c2bf5439c1b46a49e877e268a0f5fab1db6a75d")
  expect_equal(b$label, "stanpumpR 1.2.3, commit 0c2bf54")

  b <- stanpumpRBuild(list(Version = "1.2.3"), config = NULL, soak = NULL)
  expect_true(is.na(b$commit))
  expect_equal(b$label, "stanpumpR 1.2.3, commit not recorded")
  # An empty commit setting is no commit
  expect_true(is.na(stanpumpRBuild(list(Version = "1.2.3"), config = list(commit = ""))$commit))
})

test_that("the installed package has a version and the label is one line", {
  b <- stanpumpRBuild()
  expect_false(is.na(b$version))
  expect_match(b$label, "^stanpumpR \\S+, commit ")
})

# The soak deployment's marker (soakDeploy(), R/app_globals.R): a build number
# for a host that publishes from git and so records no commit, which is what an
# audit report has to name.  (Claude Code, 2026-12-11.)

writeDeployJson <- function(text) {
  path <- tempfile(fileext = ".json")
  writeLines(text, path)
  path
}

test_that("a soak marker is read only when it carries a build above zero", {
  expect_null(soakDeploy(file.path(tempdir(), "no-such-deploy-file.json")))
  expect_null(soakDeploy(NA_character_))
  expect_null(soakDeploy(character(0)))

  # The value the repository holds between audits: present, and no marker
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": 0, "soakRound": 0}')))

  # Malformed, or a build that is not a number, is no marker rather than an error
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": ')))
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": "not a number"}')))
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": {"nested": 1}}')))
  expect_null(soakDeploy(writeDeployJson('[1, 2, 3]')))
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": -2}')))

  s <- soakDeploy(writeDeployJson(
    '{"soakBuild": 3, "soakRound": 2, "soakPublished": "2026-12-14"}'))
  expect_equal(s$build, 3L)
  expect_equal(s$round, 2L)
  expect_equal(s$published, "2026-12-14")

  # A marker with no publish date is still a marker
  s <- soakDeploy(writeDeployJson('{"soakBuild": 1}'))
  expect_equal(s$build, 1L)
  expect_true(is.na(s$round))
  expect_true(is.na(s$published))
})

test_that("the label names the soak build where there is one, and is unchanged where there is not", {
  desc <- list(Version = "1.2.3")

  expect_equal(stanpumpRBuild(desc, config = NULL, soak = NULL)$label,
               "stanpumpR 1.2.3, commit not recorded")

  # The case this exists for: Connect Cloud, which records no commit
  expect_equal(
    stanpumpRBuild(desc, config = NULL,
                   soak = list(build = 1L, round = 1L, published = "2026-12-11"))$label,
    "stanpumpR 1.2.3, commit not recorded, soak build 1 of 2026-12-11")

  # A commit and a soak build are not exclusive, and the commit still leads
  expect_equal(
    stanpumpRBuild(desc, config = list(commit = "4da8bf7abcdef0123456789"),
                   soak = list(build = 2L, round = 1L, published = NA_character_))$label,
    "stanpumpR 1.2.3, commit 4da8bf7, soak build 2")

  expect_equal(stanpumpRBuild(desc, config = NULL, soak = NULL)$soak, NULL)
})

test_that("the shipped marker parses, and ships with no build", {
  path <- system.file("extdata", "deploy.json", package = "stanpumpR")
  skip_if(!nzchar(path), "deploy.json is not in the installed package")
  value <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  expect_true(is.list(value))
  expect_true(all(c("soakBuild", "soakRound", "soakPublished", "pendingDeploy") %in% names(value)))
  build <- suppressWarnings(as.integer(value$soakBuild))
  expect_false(is.na(build))
  expect_gte(build, 0L)
  # The soak publishes from master, so master carries the marker: it is bumped
  # in the commit before each republish and mapped to its commit in
  # docs/audits/ui-soak/README.md.  A build above 0 names the day it went up.
  if (build > 0L)
    expect_match(as.character(value$soakPublished), "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
})
