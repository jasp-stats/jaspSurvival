context("Other: coxph_full_output")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

test_that("SemiParametricSurvivalAnalysis (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "coxph_full_output.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("SemiParametricSurvivalAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["modelFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-model-fit")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-summary")

  plotName <- results[["results"]][["surivalPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_survival-plot")

})

test_that("SemiParametricSurvivalAnalysis (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "coxph_full_output.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("SemiParametricSurvivalAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-estimates")

  snapshotTableNode <- results[["results"]][["hazardRatioTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-hazard-ratio")

  snapshotTableNode <- results[["results"]][["modelFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-model-fit")

  plotName <- results[["results"]][["proportionalHazardsPlots"]][["collection"]][["proportionalHazardsPlots_plot1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_jaspcolumn1")

  snapshotTableNode <- results[["results"]][["proportionalHazardsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-proportional-hazards")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_residuals-histogram")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsPredicted"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-3_residuals-vs-predicted")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsPredictors1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-4_residuals-vs-jaspcolumn1")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsTime"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-5_residuals-vs-time")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-summary")

  plotName <- results[["results"]][["surivalPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-6_survival-plot")

  snapshotTableNode <- results[["results"]][["testsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-tests")

})

test_that("SemiParametricSurvivalAnalysis (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "coxph_full_output.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[3]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("SemiParametricSurvivalAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-estimates")

  snapshotTableNode <- results[["results"]][["hazardRatioTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-hazard-ratio")

  snapshotTableNode <- results[["results"]][["modelFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-model-fit")

  plotName <- results[["results"]][["proportionalHazardsPlots"]][["collection"]][["proportionalHazardsPlots_plot1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_jaspcolumn1")

  snapshotTableNode <- results[["results"]][["proportionalHazardsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-proportional-hazards")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-2_residuals-histogram")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsPredicted"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-3_residuals-vs-predicted")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsPredictors1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-4_residuals-vs-jaspcolumn1")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsTime"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-5_residuals-vs-time")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-summary")

  plotName <- results[["results"]][["surivalPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-6_survival-plot")

  snapshotTableNode <- results[["results"]][["testsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-tests")

})

test_that("SemiParametricSurvivalAnalysis (analysis 4) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("jaspfiles", "other", "coxph_full_output.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[4]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("SemiParametricSurvivalAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["estimatesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-estimates")

  snapshotTableNode <- results[["results"]][["frailtyTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-frailty")

  snapshotTableNode <- results[["results"]][["hazardRatioTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-hazard-ratio")

  snapshotTableNode <- results[["results"]][["modelFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-model-fit")

  plotName <- results[["results"]][["proportionalHazardsPlots"]][["collection"]][["proportionalHazardsPlots_plot1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-1_jaspcolumn1")

  snapshotTableNode <- results[["results"]][["proportionalHazardsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-proportional-hazards")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-2_residuals-histogram")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsPredicted"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-3_residuals-vs-predicted")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsPredictors1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-4_residuals-vs-jaspcolumn1")

  plotName <- results[["results"]][["residualsPlots"]][["collection"]][["residualsPlots_residualPlotResidualVsTime"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-5_residuals-vs-time")

  snapshotTableNode <- results[["results"]][["summaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-summary")

  plotName <- results[["results"]][["surivalPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-4_figure-6_survival-plot")

  snapshotTableNode <- results[["results"]][["testsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-4-tests")

})

