# The generators and their registry are deprecated since 2.2.0 but must keep
# working until 3.0.0.
quiet <- function(expr) suppressWarnings(expr, classes = "deprecatedWarning")

test_that("every generator and registry function warns once and names a replacement", {
  for (nm in names(original_distributions)) {
    w <- capture_warnings(original_distributions[[nm]](3))
    expect_length(w, 1)
    expect_match(w, paste0("^", nm, "_prior\\(\\) is deprecated.*Use .* instead"))
  }
  expect_warning(normal_prior(3), "rnorm", class = "deprecatedWarning")
  expect_warning(add_distribution(list(), "a", rnorm), class = "deprecatedWarning")
  expect_warning(reset_distributions(), class = "deprecatedWarning")
  expect_length(capture_warnings(get_prior_distribution("normal", list(sample_size = 3))), 1)
})

test_that("student_t_prior is the location-scale t used by rstanarm", {
  set.seed(1)
  x <- quiet(student_t_prior(2e5, nu = 30, mu = 5, sigma = 2))
  expect_equal(mean(x), 5, tolerance = 0.02)
  expect_equal(sd(x), 2 * sqrt(30 / 28), tolerance = 0.02)
})

test_that("generators reject invalid parameters", {
  expect_error(quiet(normal_prior(10, sigma = -1)), "strictly positive")
  expect_error(quiet(lognormal_prior(10, sdlog = 0)), "strictly positive")
  expect_error(quiet(cauchy_prior(10, scale = -2)), "strictly positive")
  expect_error(quiet(student_t_prior(10, nu = 0)), "strictly positive")
  expect_error(quiet(normal_prior(NA_real_)), "positive integer")
  expect_error(quiet(normal_prior(2.5)), "positive integer")
  expect_error(quiet(normal_prior(10, mu = Inf)), "finite")
  expect_error(quiet(uniform_prior(10, min = 1, max = 1)), "less than")
  expect_error(quiet(binomial_prior(10, prob = 1.5)), "\\[0, 1\\]")
})

test_that("generators return the requested number of draws", {
  for (f in original_distributions) expect_length(quiet(f(7)), 7)
})

test_that("a custom distribution can be registered and used", {
  my <- quiet(add_distribution(original_distributions, "exponential",
                               function(sample_size, rate = 1) rexp(sample_size, rate)))
  set.seed(2)
  x <- quiet(get_prior_distribution("exponential", list(sample_size = 5, rate = 2),
                                    distributions = my))
  expect_length(x, 5)
  expect_error(quiet(get_prior_distribution("exponential", list(sample_size = 5))),
               "not in the registry")
  expect_error(quiet(add_distribution(my, "normal", rnorm)), "already exists")
  expect_error(quiet(add_distribution(my, "x", 1)), "must be a function")
  expect_identical(quiet(reset_distributions()), original_distributions)
  expect_identical(distributions, original_distributions)
})
