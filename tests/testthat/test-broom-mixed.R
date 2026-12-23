test_that("ordinary models do not require mixed-model tidiers", {
  loaded <- "broom.mixed" %in% loadedNamespaces()
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_true(inherits(plot_coefs(fit), "ggplot"))
  expect_identical("broom.mixed" %in% loadedNamespaces(), loaded)
})

test_that("mixed models register tidiers on demand, including named models", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  s <- summ(fit, pvals = FALSE)
  expect_s3_class(s, "summ.merMod")
  if (!nzchar(system.file(package = "broom.mixed"))) {
    expect_error(plot_coefs(Mixed = fit), "broom.mixed")
    expect_error(generics::tidy(s), "broom.mixed")
    expect_error(generics::glance(s), "broom.mixed")
  } else {
    p <- plot_coefs(Mixed = fit)
    expect_true("Days" %in% p$data$term)
    expect_true("Days" %in% generics::tidy(s)$term)
    expect_equal(generics::glance(s)$nobs, nobs(fit))
  }
})
