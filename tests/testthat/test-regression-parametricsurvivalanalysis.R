test_that("Custom-exponent labels distinguish transformations from statistical power", {
  withr::local_envvar(LANGUAGE = "en")
  for (expression in c("2", "-1", "1/2")) {
    specification <- list(transformation = "customExponent", powerExponentExpression = expression)
    expected <- paste0("Power transformation(dose, ", expression, ")")
    expect_identical(jaspSurvival:::.sapTransformationLabel("dose", specification), expected)
  }
})

test_that("Model-term axes show the transformation label and preserve their coordinates", {
  withr::local_envvar(LANGUAGE = "en")
  values <- c(1, 2, 4)
  for (exponent in c(2, -1, 0.5)) {
    expression <- if (exponent == 0.5) "1/2" else as.character(exponent)
    specification <- list(transformation = "customExponent", powerExponent = exponent,
                          powerExponentExpression = expression)
    axis <- jaspSurvival:::.sapPredictionTermScale(values, "dose", specification, weights = rep(1, 3))
    expect_identical(axis[["title"]], paste0("Power transformation(dose, ", expression, ")"))
    expect_equal(axis[["transform"]]$transform(values), values^exponent)
    expect_equal(axis[["transform"]]$inverse(values^exponent), values)
  }
})
