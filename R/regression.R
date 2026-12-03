# =============================================================================
# regression.R
# Count regression on the 1 km grid: number of attractions per cell (Y)
# explained by public-transport supply and distance to the centre (X).
#
# Models: Poisson GLM and Negative Binomial GLM (MASS::glm.nb). Results
# describe ASSOCIATION, not causation, and use no visitor numbers.
# =============================================================================

# Candidate response and explanatory variables (column names in the grid).
REG_Y <- c("n_att", "n_att_hist", "n_att_rec")
REG_X <- c("n_bus", "n_rail", "n_boat", "n_stops", "n_routes", "dist_center_km")
REG_X_DEFAULT <- c("n_bus", "n_rail", "n_boat", "n_routes", "dist_center_km")

#' Fit Poisson and Negative Binomial models for `y ~ xs` on grid data.
#' Each model is NULL with an "error" attribute if it fails to converge.
fit_count_models <- function(df, y, xs) {
  f <- stats::reformulate(xs, response = y)
  pois <- tryCatch(stats::glm(f, family = stats::poisson, data = df), error = function(e) e)
  nb   <- tryCatch(suppressWarnings(MASS::glm.nb(f, data = df)), error = function(e) e)
  pois0 <- tryCatch(stats::glm(stats::reformulate("1", y), family = stats::poisson, data = df), error = function(e) NULL)
  nb0   <- tryCatch(suppressWarnings(MASS::glm.nb(stats::reformulate("1", y), data = df)), error = function(e) NULL)
  list(formula = f, y = y, xs = xs,
       pois = if (inherits(pois, "error")) NULL else pois,
       nb   = if (inherits(nb, "error")) NULL else nb,
       pois0 = pois0, nb0 = nb0,
       error = c(if (inherits(pois, "error")) conditionMessage(pois),
                 if (inherits(nb, "error")) conditionMessage(nb)))
}

#' Coefficient table with Wald 95% CI and incidence rate ratios (IRR).
coef_table <- function(model) {
  if (is.null(model)) return(NULL)
  s <- summary(model)$coefficients
  est <- s[, 1]; se <- s[, 2]
  data.frame(term = rownames(s), estimate = est, se = se, z = s[, 3], p = s[, 4],
             irr = exp(est), irr_lo = exp(est - 1.96 * se), irr_hi = exp(est + 1.96 * se),
             row.names = NULL, stringsAsFactors = FALSE)
}

#' McFadden pseudo-R2: 1 - logLik(model) / logLik(intercept-only model).
mcfadden_r2 <- function(model, null_model) {
  if (is.null(model) || is.null(null_model)) return(NA_real_)
  1 - as.numeric(stats::logLik(model)) / as.numeric(stats::logLik(null_model))
}

#' Goodness-of-fit summary for both models plus overdispersion checks.
fit_stats <- function(fits) {
  one <- function(m, m0) {
    if (is.null(m)) return(rep(NA_real_, 6))
    c(n = stats::nobs(m), loglik = as.numeric(stats::logLik(m)), aic = stats::AIC(m), bic = stats::BIC(m),
      pseudo_r2 = mcfadden_r2(m, m0), deviance = stats::deviance(m))
  }
  tab <- rbind(poisson = one(fits$pois, fits$pois0), negbin = one(fits$nb, fits$nb0))
  colnames(tab) <- c("n", "loglik", "aic", "bic", "pseudo_r2", "deviance")

  # Overdispersion: Pearson chi2 / residual df of the Poisson model (~1 if
  # Poisson is adequate), and the likelihood-ratio test NB vs Poisson
  # (theta on the boundary, so the p-value is halved).
  disp <- if (!is.null(fits$pois)) sum(stats::residuals(fits$pois, "pearson")^2) / stats::df.residual(fits$pois) else NA
  lr <- if (!is.null(fits$pois) && !is.null(fits$nb))
    max(0, 2 * (as.numeric(stats::logLik(fits$nb)) - as.numeric(stats::logLik(fits$pois)))) else NA
  list(table = tab, dispersion = disp, lr = lr,
       lr_p = if (is.na(lr)) NA else 0.5 * stats::pchisq(lr, 1, lower.tail = FALSE),
       theta = if (!is.null(fits$nb)) fits$nb$theta else NA,
       theta_se = if (!is.null(fits$nb)) fits$nb$SE.theta else NA)
}

#' Variance inflation factors: 1 / (1 - R2) of each X regressed on the others.
vif_table <- function(df, xs) {
  if (length(xs) < 2) return(data.frame(term = xs, vif = rep(1, length(xs))))
  data.frame(term = xs, vif = vapply(xs, function(v) {
    r2 <- summary(stats::lm(stats::reformulate(setdiff(xs, v), v), data = df))$r.squared
    if (r2 >= 1) Inf else 1 / (1 - r2)
  }, 0), row.names = NULL)
}

#' Randomized quantile residuals (Dunn & Smyth 1996). For a correct count
#' model they are ~ standard normal, so a Q-Q plot against N(0,1) is valid
#' (ordinary deviance residuals of count data are not). Fixed seed so the
#' plot is reproducible.
rq_residuals <- function(model, family = c("poisson", "negbin"), seed = 2026) {
  if (is.null(model)) return(NULL)
  family <- match.arg(family)
  y <- model$y; mu <- stats::fitted(model)
  if (family == "poisson") {
    a <- stats::ppois(y - 1, mu); b <- stats::ppois(y, mu)
  } else {
    a <- stats::pnbinom(y - 1, size = model$theta, mu = mu); b <- stats::pnbinom(y, size = model$theta, mu = mu)
  }
  set.seed(seed)
  u <- stats::runif(length(y), a, b)
  stats::qnorm(pmin(pmax(u, 1e-10), 1 - 1e-10))
}
