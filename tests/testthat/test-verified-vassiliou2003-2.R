context("Verified: vassiliou2003-2")

# Source: Vassiliou & Mettas (2003), Understanding Accelerated Life-Testing Analysis, #2003RM-100.
# https://www.tce.edu/sites/default/files/PDF/Mech-Reliability-Engg.pdf
# Printed p. 11, section 10.1.2/Table 3: shape 5.874, A = 0.0000597, humidity b = 0.281, temperature phi = 5630.330.
# Published rounded point estimates are the external anchors; the higher-precision
# estimates and confidence limits below are regression expectations from the fixture.

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/verified/.

test_that("ParametricSurvivalAnalysis results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "verified", "vassiliou2003-2.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("ParametricSurvivalAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["coefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "coefficients")

  plotName <- results[["results"]][["meanSurvivalTimePlot"]][["collection"]][["meanSurvivalTimePlot_axis1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_jaspcolumn1")

  plotName <- results[["results"]][["meanSurvivalTimePlot"]][["collection"]][["meanSurvivalTimePlot_axis2"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_jaspcolumn2")

  snapshotTableNode <- results[["results"]][["modelEquations"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-equations")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "summary")

})

