context("Library: Leukemia")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/library/.

test_that("NonParametricSurvivalAnalysis results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "library", "Leukemia.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("NonParametricSurvivalAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["LifeTableContainer"]][["collection"]][["LifeTableContainer_table1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "life-table-1")

  snapshotTableNode <- results[["results"]][["LifeTableContainer"]][["collection"]][["LifeTableContainer_table2"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "life-table-2")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "summary")

  plotName <- results[["results"]][["surivalPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_survival-plot")

  snapshotTableNode <- results[["results"]][["testsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "tests")

})

