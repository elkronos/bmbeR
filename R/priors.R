# Prior specification: one validated representation of a prior that can be
# translated to rstanarm, evaluated as a density, and summarised.

prior_types <- c("normal", "student_t", "cauchy", "laplace", "exponential", "flat")
allowed_types <- list(
  intercept = c("normal", "student_t", "cauchy", "flat"),
  slope     = c("normal", "student_t", "cauchy", "laplace", "flat"),
  aux       = c("exponential", "normal", "student_t", "cauchy", "flat")
)

#' Specify a prior distribution
#'
#' Creates a validated prior specification that can be used for the
#' intercept, the regression coefficients ("slopes") or the auxiliary
#' parameter (e.g. the residual standard deviation) of a model fitted with
#' [fit_model_with_prior()]. Argument names follow rstanarm.
#'
#' @section Choosing a scale:
#' A prior scale is only meaningful relative to the units of the outcome and
#' the predictors. A fixed scale such as `normal(0, 2.5)` is weakly
#' informative when variables are standardised but can be overwhelmingly
#' informative when they are not (for example, an outcome measured in
#' dollars). Either standardise your variables, use `autoscale = TRUE`
#' (rstanarm then rescales by the standard deviations of the data), derive
#' scales from substantive knowledge, or use [empirical_bayes_priors()]. See
#' Gelman et al. (2008) and `vignette("bmbeR")`.
#'
#' @section One value per coefficient:
#' For slopes, name the values to say which coefficient each belongs to, e.g.
#' `scale = c(mom_hs = 10, mom_iq = 1)`. Names are matched to the model's
#' coefficients (the columns of the design matrix, so `groupb` rather than
#' `group` for a factor) when the model is fitted: the order does not matter,
#' and unknown or missing coefficients are an error. Values without names are
#' used in the order of the coefficients. Use `unname()` if a vector carries
#' names that are not coefficient names.
#'
#' @param type One of `"normal"`, `"student_t"`, `"cauchy"`, `"laplace"`
#'   (coefficients only), `"exponential"` (auxiliary parameter only) or
#'   `"flat"` (an improper uniform prior).
#' @param location Prior location. For slopes, either a single value or one
#'   value per coefficient, optionally named (see below). Ignored for `"exponential"` and `"flat"`.
#' @param scale Prior scale (positive). For slopes, a single value or one per
#'   coefficient.
#' @param df Degrees of freedom for `"student_t"`: a single value or, for
#'   slopes, one per coefficient.
#' @param rate Rate for `"exponential"`; the prior mean is `1 / rate`.
#' @param autoscale Logical. If `TRUE`, rstanarm rescales the prior using the
#'   standard deviations of the outcome and predictors.
#'
#' @return An object of class `bmb_prior`.
#' @references
#' Gelman, A., Jakulin, A., Pittau, M. G., & Su, Y.-S. (2008). A weakly
#' informative default prior distribution for logistic and other regression
#' models. *The Annals of Applied Statistics*, 2(4), 1360–1383.
#' \doi{10.1214/08-AOAS191}
#' @seealso [prior_config()] to combine priors for a model.
#' @examples
#' prior_spec("normal", location = 0, scale = 1)
#' prior_spec("student_t", df = 3, location = 0, scale = 2.5)
#' prior_spec("exponential", rate = 1)
#' @export
prior_spec <- function(type = c("normal", "student_t", "cauchy", "laplace",
                                "exponential", "flat"),
                       location = 0, scale = 2.5, df = 3, rate = 1,
                       autoscale = FALSE) {
  type <- match.arg(type)
  if (!is.logical(autoscale) || length(autoscale) != 1L || is.na(autoscale)) {
    stop("`autoscale` must be TRUE or FALSE.", call. = FALSE)
  }
  spec <- list(type = type, location = NULL, scale = NULL, df = NULL,
               rate = NULL, autoscale = autoscale)
  if (type %in% c("normal", "student_t", "cauchy", "laplace")) {
    validate_numeric(location, "location", allow_vector = TRUE)
    validate_numeric(scale, "scale", positive = TRUE, allow_vector = TRUE)
    if (length(location) > 1L && length(scale) > 1L &&
        length(location) != length(scale)) {
      stop("`location` and `scale` must have the same length (or length 1).",
           call. = FALSE)
    }
    check_value_names(location, "location")
    check_value_names(scale, "scale")
    spec$location <- location
    spec$scale <- scale
    if (type == "student_t") {
      validate_numeric(df, "df", positive = TRUE, allow_vector = TRUE)
      k <- max(length(location), length(scale))
      if (length(df) > 1L && k > 1L && length(df) != k) {
        stop("`df` must have length 1 or the same length as `location` and `scale`.",
             call. = FALSE)
      }
      check_value_names(df, "df")
      spec$df <- df
    }
  } else if (type == "exponential") {
    validate_numeric(rate, "rate", positive = TRUE)
    spec$rate <- rate
  }
  structure(spec, class = "bmb_prior")
}

# Names of prior values identify coefficients, so they must be complete and
# unique.
check_value_names <- function(x, arg) {
  nms <- names(x)
  if (is.null(nms)) return(invisible(TRUE))
  if (anyNA(nms) || any(!nzchar(nms))) {
    stop(sprintf("Name either all values of `%s` or none.", arg), call. = FALSE)
  }
  if (anyDuplicated(nms)) {
    stop(sprintf("`%s` has more than one value named '%s'.", arg, nms[anyDuplicated(nms)]),
         call. = FALSE)
  }
  invisible(TRUE)
}

# Puts named slope values in the order of the model's coefficients. The names
# are kept, so matching again changes nothing.
match_prior_names <- function(spec, coefs) {
  if (is.null(spec)) return(NULL)
  for (arg in c("location", "scale", "df")) {
    nms <- names(spec[[arg]])
    if (is.null(nms)) next
    unknown <- setdiff(nms, coefs)
    absent <- setdiff(coefs, nms)
    if (length(unknown) + length(absent) > 0L) {
      stop(sprintf("The names of the slope prior's `%s` do not match the model's coefficients.%s%s Coefficients: %s. Use unname() to give values in this order instead.",
                   arg,
                   if (length(unknown) > 0L) sprintf(" Unknown: %s.", paste(unknown, collapse = ", ")) else "",
                   if (length(absent) > 0L) sprintf(" No value for: %s.", paste(absent, collapse = ", ")) else "",
                   paste(coefs, collapse = ", ")), call. = FALSE)
    }
    spec[[arg]] <- spec[[arg]][coefs]
  }
  spec
}

#' @export
format.bmb_prior <- function(x, digits = 3, ...) {
  f <- function(v) {
    txt <- as.character(signif(v, digits))
    if (!is.null(names(v))) txt <- paste(names(v), "=", txt)
    if (length(v) > 4L) {
      paste0("[", paste(utils::head(txt, 3L), collapse = ", "), ", ...]")
    } else if (length(v) > 1L || !is.null(names(v))) {
      paste0("[", paste(txt, collapse = ", "), "]")
    } else {
      txt
    }
  }
  args <- switch(x$type,
    normal = , cauchy = , laplace = sprintf("location = %s, scale = %s", f(x$location), f(x$scale)),
    student_t = sprintf("df = %s, location = %s, scale = %s", f(x$df), f(x$location), f(x$scale)),
    exponential = sprintf("rate = %s", f(x$rate)),
    flat = ""
  )
  out <- sprintf("%s(%s)", x$type, args)
  if (isTRUE(x$autoscale)) out <- paste(out, "[autoscaled]")
  out
}

#' @export
print.bmb_prior <- function(x, ...) {
  cat("<bmb_prior>", format(x, ...), "\n")
  invisible(x)
}

#' Combine priors for a regression model
#'
#' Bundles the priors for the intercept, the regression coefficients and the
#' auxiliary parameter. Any component left as `NULL` uses rstanarm's default,
#' weakly informative, autoscaled prior (see
#' `vignette("priors", package = "rstanarm")`). To request an improper flat
#' prior explicitly, use `prior_spec("flat")`.
#'
#' The intercept prior applies to the intercept *after centring the
#' predictors* (i.e. the expected outcome, on the link scale, at the
#' predictor means). This is how rstanarm parameterises the model; you do not
#' need to centre the predictors yourself.
#'
#' Links that restrict the linear predictor are an exception: the inverse,
#' identity, `1/mu^2` and square-root links of the Gamma, inverse-Gaussian,
#' Poisson and negative binomial families, and the log link of the binomial
#' family. There rstanarm places the intercept prior, truncated to the allowed
#' range, on the smallest (binomial: largest) value of the linear predictor
#' over the observations. The log link avoids this for positive outcomes and
#' counts.
#'
#' A normal, Student-t or Cauchy prior on the auxiliary parameter is truncated
#' below at its location, so with a location above zero smaller values are
#' impossible. Use location 0 for the usual half-distributions.
#'
#' @param intercept,slope,aux Priors created with [prior_spec()]. Native
#'   rstanarm prior objects (e.g. `rstanarm::normal(0, 1)`) and the
#'   list format used by bmbeR 1.x (e.g.
#'   `list(type = "normal", mu = 0, sigma = 1)`) are also accepted.
#'
#' @return An object of class `bmb_prior_config`.
#' @examples
#' prior_config(
#'   intercept = prior_spec("normal", location = 80, scale = 20),
#'   slope     = prior_spec("normal", location = 0, scale = c(mom_iq = 1, mom_hs = 10))
#' )
#' @export
prior_config <- function(intercept = NULL, slope = NULL, aux = NULL) {
  out <- list(
    intercept = as_prior_spec(intercept, "intercept"),
    slope     = as_prior_spec(slope, "slope"),
    aux       = as_prior_spec(aux, "aux")
  )
  structure(out, class = "bmb_prior_config")
}

# Convert user input to a bmb_prior (or NULL = rstanarm default).
as_prior_spec <- function(x, role = c("intercept", "slope", "aux")) {
  role <- match.arg(role)
  if (is.null(x)) return(NULL)
  if (inherits(x, "bmb_prior")) {
    spec <- x
  } else if (is.list(x) && !is.null(x$dist)) {
    # Native rstanarm prior object, e.g. rstanarm::normal(0, 1).
    dist <- if (identical(x$dist, "t")) "student_t" else x$dist
    if (!dist %in% prior_types) {
      stop(sprintf("rstanarm prior '%s' is not supported by bmbeR for the %s. Supported: %s.",
                   x$dist, role, paste(allowed_types[[role]], collapse = ", ")),
           call. = FALSE)
    }
    # rstanarm leaves `scale` (and `location`, `df`) NULL when the user keeps
    # the function's defaults; these are the values rstanarm then uses.
    spec <- if (dist == "exponential") {
      prior_spec("exponential", rate = 1 / (x$scale %||% 1), autoscale = isTRUE(x$autoscale))
    } else {
      prior_spec(dist, location = x$location %||% 0,
                 scale = x$scale %||% (if (role == "aux") 1 else 2.5),
                 df = if (dist == "student_t") x$df %||% 1 else 3,
                 autoscale = isTRUE(x$autoscale))
    }
  } else if (is.list(x) && !is.null(x$type)) {
    # bmbeR 1.x format: list(type, mu/location, sigma/scale, nu/df).
    type <- x$type
    if (!type %in% prior_types) {
      stop(sprintf("Unsupported prior type '%s' for the %s. Supported: %s.",
                   type, role, paste(allowed_types[[role]], collapse = ", ")),
           call. = FALSE)
    }
    location <- x$location %||% x$mu %||% 0
    scale <- x$scale %||% x$sigma
    if (is.null(scale) && type %in% c("normal", "student_t", "cauchy", "laplace")) {
      stop(sprintf("The %s prior needs a scale (`scale` or `sigma`).", role), call. = FALSE)
    }
    rate <- x$rate %||% (if (type == "exponential" && !is.null(scale)) 1 / scale) %||% 1
    spec <- prior_spec(type, location = location, scale = scale %||% 1,
                       df = x$df %||% x$nu %||% 3, rate = rate,
                       autoscale = isTRUE(x$autoscale))
  } else {
    stop(sprintf("Could not interpret the %s prior. Use prior_spec().", role),
         call. = FALSE)
  }
  if (!spec$type %in% allowed_types[[role]]) {
    stop(sprintf("A '%s' prior cannot be used for the %s in rstanarm. Allowed: %s.",
                 spec$type, role, paste(allowed_types[[role]], collapse = ", ")),
         call. = FALSE)
  }
  if (role != "slope" && max(length(spec$location), length(spec$scale), length(spec$df)) > 1L) {
    stop(sprintf("The %s prior must have a single location and scale (and df).", role),
         call. = FALSE)
  }
  if (role != "slope") {
    # A single value; names such as those from quantile() mean nothing here.
    for (arg in c("location", "scale", "df")) spec[arg] <- list(unname(spec[[arg]]))
  }
  spec
}

# Convert user input to a bmb_prior_config.
as_prior_config <- function(x) {
  if (is.null(x)) return(prior_config())
  if (inherits(x, "bmb_prior_config")) {
    # Components may have been replaced since prior_config() validated them.
    for (nm in c("intercept", "slope", "aux")) {
      if (!is.null(x[[nm]])) x[[nm]] <- as_prior_spec(x[[nm]], nm)
    }
    return(x)
  }
  if (inherits(x, "bmb_prior")) {
    stop("`prior_config` must combine priors with prior_config(intercept = , slope = , aux = ), ",
         "not a single prior_spec().", call. = FALSE)
  }
  if (is.list(x)) {
    bad <- setdiff(names(x), c("intercept", "slope", "aux"))
    if (length(bad) > 0L || is.null(names(x))) {
      stop("`prior_config` must be created with prior_config() or be a list with ",
           "elements named 'intercept', 'slope' and/or 'aux'.", call. = FALSE)
    }
    return(prior_config(intercept = x$intercept, slope = x$slope, aux = x$aux))
  }
  stop("`prior_config` must be NULL, a prior_config() object, or a named list.",
       call. = FALSE)
}

# Translate a bmb_prior into the corresponding rstanarm prior object.
to_rstanarm_prior <- function(spec) {
  # rstanarm uses values by position; match_prior_names() has ordered them.
  for (arg in c("location", "scale", "df")) spec[arg] <- list(unname(spec[[arg]]))
  switch(spec$type,
    normal      = rstanarm::normal(spec$location, spec$scale, autoscale = spec$autoscale),
    student_t   = rstanarm::student_t(spec$df, spec$location, spec$scale, autoscale = spec$autoscale),
    cauchy      = rstanarm::cauchy(spec$location, spec$scale, autoscale = spec$autoscale),
    laplace     = rstanarm::laplace(spec$location, spec$scale, autoscale = spec$autoscale),
    exponential = rstanarm::exponential(spec$rate, autoscale = spec$autoscale),
    flat        = NULL
  )
}

#' Translate prior specifications into rstanarm prior arguments
#'
#' Converts bmbeR prior specifications into the `prior_intercept`, `prior`
#' and `prior_aux` arguments of [rstanarm::stan_glm()]. Components that are
#' `NULL` are omitted so that rstanarm's defaults apply; flat priors are
#' returned as explicit `NULL` entries, which is how rstanarm requests them.
#'
#' @param intercept_config,slope_config,aux_config Priors for the intercept,
#'   the coefficients and the auxiliary parameter, in any format accepted by
#'   [prior_config()]. Values named by coefficient are not accepted here,
#'   because they can only be matched when the model is known.
#'
#' @return A named list suitable for `do.call(rstanarm::stan_glm, ...)`.
#' @examples
#' str(build_stanarm_priors(prior_spec("normal", 0, 10), prior_spec("normal", 0, 1)))
#' @export
build_stanarm_priors <- function(intercept_config = NULL, slope_config = NULL,
                                 aux_config = NULL) {
  cfg <- prior_config(intercept = intercept_config, slope = slope_config,
                      aux = aux_config)
  if (!is.null(unlist(lapply(cfg$slope[c("location", "scale", "df")], names)))) {
    stop("build_stanarm_priors() does not know the model, so it cannot match named values to ",
         "coefficients. Give the values in the order of the coefficients, without names.",
         call. = FALSE)
  }
  prior_args_from_config(cfg)
}

prior_args_from_config <- function(cfg) {
  out <- list()
  map <- c(intercept = "prior_intercept", slope = "prior", aux = "prior_aux")
  for (nm in names(map)) {
    if (!is.null(cfg[[nm]])) out[map[[nm]]] <- list(to_rstanarm_prior(cfg[[nm]]))
  }
  out
}

# =============================================================================
# Priors as used by a fitted model (after rstanarm's autoscaling)
# =============================================================================

# Returns a data frame with one row per parameter carrying the prior that
# rstanarm used. The intercept row refers to the intercept at the
# predictor means, or for restricted links to the extreme linear predictor
# (the parameter the prior is placed on; see intercept_bound()). `lower` and
# `upper` are the bounds at which the prior is truncated.
resolve_priors <- function(fit) {
  check_stanreg(fit, glm_only = TRUE)
  ps <- rstanarm::prior_summary(fit)
  if (isTRUE(attr(ps, "QR"))) {
    stop("Models fitted with QR = TRUE place priors on transformed coefficients; ",
         "prior diagnostics are not available for them.", call. = FALSE)
  }
  if (isTRUE(attr(ps, "sparse"))) {
    stop("Models fitted with sparse = TRUE are not supported.", call. = FALSE)
  }
  coef_names <- setdiff(colnames(rstanarm::get_x(fit)), fit$dropped_cols)
  has_intercept <- "(Intercept)" %in% coef_names
  slopes <- setdiff(coef_names, "(Intercept)")
  rows <- list()
  norm_dist <- function(d) if (is.null(d) || is.na(d)) "flat" else if (d == "t") "student_t" else d
  if (has_intercept && !is.null(ps$prior_intercept)) {
    p <- ps$prior_intercept
    bound <- intercept_bound(stats::family(fit))
    rows[[length(rows) + 1L]] <- data.frame(
      variable = "(Intercept)", role = "intercept", dist = norm_dist(p$dist),
      location = as.numeric(p$location %||% 0)[1L],
      scale = as.numeric(p$adjusted_scale %||% p$scale %||% NA)[1L],
      df = as.numeric(p$df %||% NA)[1L],
      lower = if (bound == "min") 0 else -Inf, upper = if (bound == "max") 0 else Inf,
      stringsAsFactors = FALSE)
  }
  if (length(slopes) > 0L) {
    p <- ps$prior
    k <- length(slopes)
    if (is.null(p)) {
      p <- list(dist = NA)
    }
    rec <- function(v) if (is.null(v)) rep(NA_real_, k) else rep_len(as.numeric(v), k)
    rows[[length(rows) + 1L]] <- data.frame(
      variable = slopes, role = "slope", dist = norm_dist(p$dist),
      location = rec(p$location %||% 0), scale = rec(p$adjusted_scale %||% p$scale),
      df = rec(p$df), lower = -Inf, upper = Inf, stringsAsFactors = FALSE)
  }
  if (!is.null(ps$prior_aux)) {
    p <- ps$prior_aux
    dist <- norm_dist(p$dist)
    if (dist == "exponential") {
      scale <- p$adjusted_scale %||% (1 / p$rate)
      loc <- NA_real_
    } else {
      scale <- p$adjusted_scale %||% p$scale %||% NA_real_
      # rstanarm adds the location to a half-distribution, so the prior is
      # truncated at its location.
      loc <- as.numeric(p$location %||% 0)[1L]
    }
    rows[[length(rows) + 1L]] <- data.frame(
      variable = p$aux_name, role = "aux", dist = dist, location = loc,
      scale = as.numeric(scale)[1L], df = as.numeric(p$df %||% NA)[1L],
      lower = if (is.na(loc)) 0 else loc, upper = Inf,
      stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, rows)
  supported <- c("normal", "student_t", "cauchy", "laplace", "exponential", "flat")
  bad <- setdiff(unique(out$dist), supported)
  if (length(bad) > 0L) {
    stop(sprintf("Prior diagnostics are not implemented for rstanarm prior(s): %s.",
                 paste(bad, collapse = ", ")), call. = FALSE)
  }
  rownames(out) <- NULL
  out
}

#' Priors used by a fitted model
#'
#' Returns the prior that rstanarm placed on each parameter of a
#' [rstanarm::stan_glm()] fit, after autoscaling. For
#' [rstanarm::stan_glmer()] fits, the population-level parameters are
#' returned; the group-level covariance prior is described by
#' `rstanarm::prior_summary(fit)$prior_covariance`. rstanarm's
#' [rstanarm::prior_summary()] prints the same information; this function
#' returns it as a data frame.
#'
#' The intercept row describes the prior on the intercept at the predictor
#' means, which is the parameter rstanarm places its prior on (for links that
#' restrict the linear predictor, the extreme linear predictor; see
#' [prior_config()]). Auxiliary parameters (e.g. `sigma`) have distributions
#' truncated below at their location, except for the exponential.
#'
#' @param fit A `stanreg` object from [rstanarm::stan_glm()],
#'   [rstanarm::stan_glm.nb()], [rstanarm::stan_glmer()] or
#'   [fit_model_with_prior()], fitted without `QR = TRUE`.
#' @return A data frame with one row per parameter and columns `variable`,
#'   `role` (`"intercept"`, `"slope"` or `"aux"`), `dist`, `location`,
#'   `scale`, `df`, `lower` and `upper` (the bounds of the prior), `prior_sd`
#'   (the prior standard deviation, `Inf` when it does not exist and `NA` for
#'   a truncated intercept prior) and `prior` (a readable description).
#' @examples
#' \donttest{
#' data(kidiq, package = "rstanarm")
#' fit <- rstanarm::stan_glm(kid_score ~ mom_iq, data = kidiq,
#'                           chains = 2, iter = 1000, refresh = 0)
#' prior_table(fit)
#' }
#' @export
prior_table <- function(fit) {
  priors <- resolve_priors(fit)
  priors$prior_sd <- prior_sd(priors)
  priors$prior <- describe_prior_rows(priors)
  priors
}

# Draws of the parameters on which the priors are placed: identical to
# as.matrix(fit) except the intercept is evaluated at the predictor means or,
# for links that restrict the linear predictor, is the extreme linear predictor.
prior_scale_draws <- function(fit, priors = resolve_priors(fit),
                              draws = as.matrix(fit), keep_all = FALSE) {
  X <- rstanarm::get_x(fit)
  X <- X[, setdiff(colnames(X), fit$dropped_cols), drop = FALSE]
  bound <- intercept_bound(stats::family(fit))
  if ("(Intercept)" %in% colnames(X) && bound != "none") {
    check_has_posterior(fit)
    eta <- rstanarm::posterior_linpred(fit)
    draws[, "(Intercept)"] <- if (bound == "min") apply(eta, 1L, min) else apply(eta, 1L, max)
  } else if ("(Intercept)" %in% colnames(X) && ncol(X) > 1L) {
    slopes <- setdiff(colnames(X), "(Intercept)")
    xbar <- colMeans(X[, slopes, drop = FALSE])
    draws[, "(Intercept)"] <- draws[, "(Intercept)"] +
      drop(draws[, slopes, drop = FALSE] %*% xbar)
  }
  if (keep_all) draws else draws[, priors$variable, drop = FALSE]
}

# Log density of each prior evaluated at each draw (draws x parameters).
# Constants are included so values are proper log densities, also for
# truncated priors.
prior_log_density <- function(draws, priors) {
  out <- matrix(0, nrow(draws), nrow(priors), dimnames = list(NULL, priors$variable))
  for (i in seq_len(nrow(priors))) {
    x <- draws[, priors$variable[i]]
    pr <- priors[i, ]
    half <- pr$role == "aux" && pr$dist != "exponential"
    ld <- switch(pr$dist,
      normal = dnorm(x, pr$location, pr$scale, log = TRUE),
      student_t = dt((x - pr$location) / pr$scale, pr$df, log = TRUE) - log(pr$scale),
      cauchy = dcauchy(x, pr$location, pr$scale, log = TRUE),
      laplace = -log(2 * pr$scale) - abs(x - pr$location) / pr$scale,
      exponential = dexp(x, 1 / pr$scale, log = TRUE),
      flat = rep(0, length(x))
    )
    ld <- ld - if (half) log(0.5) else log(prior_mass(pr))
    out[, i] <- ld
  }
  out
}

# Probability that an untruncated intercept prior gives to its allowed range.
prior_mass <- function(pr) {
  lower <- pr$lower %||% -Inf
  upper <- pr$upper %||% Inf
  if (pr$role != "intercept" || pr$dist == "flat" || (lower == -Inf && upper == Inf)) return(1)
  cdf <- function(q) {
    z <- (q - pr$location) / pr$scale
    switch(pr$dist, normal = stats::pnorm(z), student_t = stats::pt(z, pr$df),
           cauchy = stats::pcauchy(z))
  }
  cdf(upper) - cdf(lower)
}

# Prior standard deviation of each parameter (Inf when it does not exist, NA
# for truncated intercept priors).
prior_sd <- function(priors) {
  vapply(seq_len(nrow(priors)), function(i) {
    pr <- priors[i, ]
    half <- pr$role == "aux" && pr$dist != "exponential"
    s <- pr$scale
    if (prior_mass(pr) < 1) return(NA_real_)
    switch(pr$dist,
      normal = if (half) s * sqrt(1 - 2 / pi) else s,
      student_t = {
        if (pr$df <= 2) Inf else {
          v <- s^2 * pr$df / (pr$df - 2)
          if (half) {
            m <- s * 2 * sqrt(pr$df) * exp(lgamma((pr$df + 1) / 2) - lgamma(pr$df / 2)) /
              (sqrt(pi) * (pr$df - 1))
            sqrt(v - m^2)
          } else sqrt(v)
        }
      },
      cauchy = Inf,
      laplace = sqrt(2) * s,
      exponential = s,
      flat = Inf
    )
  }, numeric(1))
}

# Evaluate a prior's density on a grid (for plotting).
prior_density_grid <- function(pr, x) {
  half <- pr$role == "aux" && pr$dist != "exponential"
  d <- switch(pr$dist,
    normal = dnorm(x, pr$location, pr$scale),
    student_t = dt((x - pr$location) / pr$scale, pr$df) / pr$scale,
    cauchy = dcauchy(x, pr$location, pr$scale),
    laplace = exp(-abs(x - pr$location) / pr$scale) / (2 * pr$scale),
    exponential = dexp(x, 1 / pr$scale),
    flat = rep(NA_real_, length(x))
  )
  if (half) return(ifelse(x < pr$location, 0, 2 * d))
  if (pr$role == "intercept") {
    d <- ifelse(x < (pr$lower %||% -Inf) | x > (pr$upper %||% Inf), 0, d / prior_mass(pr))
  }
  d
}
