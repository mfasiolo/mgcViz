context("mqgamV")

test_that("mqgamV and getViz work when lsig is supplied", {
  set.seed(2)
  dat <- gamSim(2, n = 500, dist = "normal", scale = 0.25)$data

  expect_error(
    b <- mqgamV(
      y ~ s(x) + s(z) + I(x * z),
      data = dat,
      qu = c(0.25, 0.5, 0.75),
      aQgam = list(argGam = list(select = TRUE)),
      aViz = list(nsim = 0),
      lsig = 1
    ),
    NA
  )

  expect_s3_class(b, "mqgamViz")
  expect_s3_class(b, "mgamViz")
  expect_equal(names(b), c("0.25", "0.5", "0.75"))
  expect_null(b[[1]]$calibr)
  expect_error(p <- plot(b, allTerms = TRUE), NA)
  expect_s3_class(p, "plotGam")

  expect_error(
    b_vec <- mqgamV(
      y ~ s(x) + s(z),
      data = dat,
      qu = c(0.25, 0.75),
      aViz = list(nsim = 0),
      lsig = c(-1, 1)
    ),
    NA
  )
  expect_s3_class(b_vec, "mqgamViz")
  expect_equal(
    unname(vapply(b_vec, function(fit) fit$family$getTheta(), numeric(1))),
    c(-1, 1)
  )
})

test_that("mqgamV preserves per-quantile calibration when lsig is NULL", {
  set.seed(2)
  dat <- gamSim(2, n = 200, dist = "normal", scale = 0.25)$data

  b_auto <- mqgamV(
    y ~ s(x) + s(z),
    data = dat,
    qu = c(0.25, 0.75),
    aViz = list(nsim = 0)
  )

  expect_s3_class(b_auto, "mqgamViz")
  expect_s3_class(b_auto[[1]]$calibr, "learnFast")
  expect_s3_class(b_auto[[2]]$calibr, "learnFast")
})
