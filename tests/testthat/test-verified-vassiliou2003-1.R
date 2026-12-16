context("Verified: vassiliou2003-1")

# Source: Vassiliou & Mettas (2003), Understanding Accelerated Life-Testing Analysis, #2003RM-100.
# https://www.tce.edu/sites/default/files/PDF/Mech-Reliability-Engg.pdf
# Printed p. 10, section 9.3.3/Table 2: Weibull shape 4.291, C = 58.984, B = 1861.618.
# Published rounded point estimates are the external anchors; the higher-precision
# estimates and confidence limits below are regression expectations from the fixture.

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/verified/.

test_that("ParametricSurvivalAnalysis results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("vassiliou2003-1.jasp", source = "verified")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("ParametricSurvivalAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["coefficientsTable"]]
  table <- snapshotTableNode[["data"]]
  # The fitted scale SE differs by up to 2.3e-8 relative on Ubuntu.
  jaspTools::expect_snapshot_table(snapshotTableNode, "coefficients",
    columns = list(se = list(rtol = 5e-8)))

  snapshotTableNode <- results[["results"]][["modelEquations"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-equations")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "summary")

})

