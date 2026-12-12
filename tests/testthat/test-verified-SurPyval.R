context("Verified: SurPyval")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/verified/.

test_that("RecurrentEventAnalysis (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "verified", "SurPyval.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("RecurrentEventAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["coefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-coefficients")

  # The fitted confidence bounds differ slightly on macOS.
  confidenceBounds <- if (Sys.info()[["sysname"]] == "Darwin")
    list(at1.lower1 = c(atol = 1e-6), at1.upper1 = c(atol = 1e-6))

  snapshotTableNode <- results[["results"]][["cumulativeEventsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-cumulative-events", columns = confidenceBounds)

  snapshotTableNode <- results[["results"]][["eventIntensityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-event-intensity", columns = confidenceBounds)

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-summary")

})

test_that("RecurrentEventAnalysis (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "verified", "SurPyval.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("RecurrentEventAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["coefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-coefficients")

  snapshotTableNode <- results[["results"]][["cumulativeEventsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-cumulative-events")

  snapshotTableNode <- results[["results"]][["eventIntensityTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-event-intensity")

  snapshotTableNode <- results[["results"]][["instantaneousMeanTimeBetweenEventsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-instantaneous-mean-time-between-events")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-summary")

})

