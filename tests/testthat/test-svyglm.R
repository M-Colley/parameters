skip_on_cran()

skip_if_not_installed("survey")

test_that("model_parameters,svyglm ignores bootstrap with message", {
  data(api, package = "survey")
  dstrat <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = apistrat,
    fpc = ~fpc
  )
  m <- survey::svyglm(api00 ~ ell + meals, design = dstrat)

  expect_message(
    out <- model_parameters(m, bootstrap = TRUE),
    regexp = "bootstrap"
  )
  expect_silent(out_wald <- model_parameters(m))
  expect_equal(as.data.frame(out), as.data.frame(out_wald), ignore_attr = TRUE)
  expect_identical(out$Parameter, c("(Intercept)", "ell", "meals"))
  expect_equal(out$Coefficient, unname(coef(m)), tolerance = 1e-6)
  expect_equal(out$SE, unname(sqrt(diag(vcov(m)))), tolerance = 1e-6)
})
