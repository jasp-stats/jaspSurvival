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
  # Ubuntu's scale SE and confidence limits differ by less than 5e-8
  # relative. The Wald tail probability amplifies the small change in z.
  slope <- table[[3L]]
  expect_equal(slope$z, slope$est / slope$se, tolerance = 1e-10)
  expect_equal(slope$pValue, 2 * stats::pnorm(-abs(slope$z)), tolerance = 1e-10)
  jaspTools::expect_snapshot_table(snapshotTableNode, "coefficients",
    columns = list(se = list(rtol = 5e-8), lower = list(rtol = 1e-7), upper = list(rtol = 1e-7),
                   z = list(rtol = 3e-8), pValue = list(rtol = 3e-7)))

  snapshotTableNode <- results[["results"]][["modelEquations"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "model-equations")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "summary")

})

