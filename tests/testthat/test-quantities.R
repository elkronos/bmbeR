# prior_sensitivity(quantities = ) (2.2.0)

corr_fit <- function() {
  cached_fit("corr", {
    d <- withr::with_seed(4, data.frame(x1 = rnorm(60), e = rnorm(60, 0, 0.1), u = rnorm(60)))
    d$x2 <- d$x1 + d$e
    d$y <- 0.3 * d$x1 + 0.3 * d$x2 + d$u
    rstanarm::stan_glm(y ~ x1 + x2, data = d, prior = rstanarm::normal(0, 1), chains = 4,
                       iter = 2000, refresh = 0, seed = 1)
  })
}

test_that("derived quantities agree with parameters and with refits", {
  skip_if_no_stan()
  fit <- corr_fit()
  # A quantity equal to a parameter has the same sensitivities.
  ps <- prior_sensitivity(fit, pars = "x1", quantities = function(d) data.frame(copy = d$x1))
  cols <- c("mean", "sd", "prior_mean_sens", "prior_sd_sens", "lik_mean_sens", "lik_sd_sens")
  expect_equal(unlist(ps$summary[1, cols]), unlist(ps$summary[2, cols]))
  expect_equal(ps$conflict_method, c(x1 = "direct", copy = "none"))
  expect_true(is.na(ps$summary$conflict_z[2]) && is.na(ps$summary$contraction[2]))

  # normal(0, 1)^alpha is normal(0, 1 / sqrt(alpha)), so a refit gives the truth.
  q <- function(d) data.frame(diff = d$x1 - d$x2)
  pert <- prior_sensitivity(fit, alpha = 0.8, scale_priors = c("x1", "x2"), quantities = q)$perturbation
  refit <- update(fit, prior = rstanarm::normal(0, 1 / sqrt(0.8)), data = fit$data, seed = 2)
  truth <- as.matrix(refit)[, "x1"] - as.matrix(refit)[, "x2"]
  row <- pert[pert$component == "prior", ]
  expect_equal(row$sd, sd(truth), tolerance = 0.06)
  expect_lt(abs(row$mean - mean(truth)), 0.1 * sd(truth))
})

test_that("a sum can be insensitive when its terms are not", {
  skip_if_no_stan()
  ps <- prior_sensitivity(corr_fit(), pars = c("x1", "x2"),
                          quantities = function(d) data.frame(total = d$x1 + d$x2))
  s <- abs(ps$summary$prior_sd_sens)
  expect_true(all(s[1:2] > 0.3))
  expect_lt(s[3], 0.05)
})

test_that("quantities see the ordinary intercept and match predictions", {
  skip_if_no_stan()
  fit <- corr_fit()
  new <- data.frame(x1 = 2, x2 = 3)
  by_hand <- prior_sensitivity(fit, quantities = function(d) {
    data.frame(`1` = d$`(Intercept)` + 2 * d$x1 + 3 * d$x2, check.names = FALSE)
  })
  epred <- prior_sensitivity(fit, quantities = function(d) rstanarm::posterior_epred(fit, newdata = new))
  expect_equal(by_hand$summary, epred$summary)
  expect_equal(epred$summary$variable, "1")
  expect_s3_class(plot(epred), "ggplot")
  expect_output(print(epred), "derived quantit")
  expect_s3_class(workflow_report(fit, sensitivity = epred), "bmb_report")
})

test_that("invalid quantities give clear errors", {
  skip_if_no_stan()
  fit <- corr_fit()
  ps <- function(q, ...) prior_sensitivity(fit, quantities = q, ...)
  expect_error(ps("x1"), "must be a function")
  expect_error(ps(function(d) d$x1), "data frame or a matrix")
  expect_error(ps(function(d) cbind(d$x1, d$x2)), "unique names")
  expect_error(ps(function(d) data.frame(m = mean(d$x1))), "one row per posterior draw")
  expect_error(ps(function(d) data.frame(l = 1 / (0 * d$x1))), "finite")
  expect_error(ps(function(d) data.frame(x1 = d$x1), pars = "x1"), "differ from the parameters")
  # Probabilities of events can be given as logical columns.
  expect_equal(ps(function(d) data.frame(pos = d$x1 > 0))$summary$mean,
               mean(as.matrix(fit)[, "x1"] > 0))
})
