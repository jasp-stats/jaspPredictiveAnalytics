test_that("Forecast scores use the mean draws per observation and central interval coverage", {
  draws <- rbind(c(0, 2, 4), c(3, 5, 7))
  scores <- jaspPredictiveAnalytics:::.scorePred(
    predMatrix = draws, real = c(2, 8), metrics = c("mae", "rmse", "coverage")
  )

  # The point forecasts are 2 and 5, with absolute errors 0 and 3.
  expect_equal(scores[, "mae"], rep(1.5, 2))
  expect_equal(scores[, "rmse"], rep(sqrt(4.5), 2))
  expect_equal(scores[, "coverage"], c(1, 0))
})
