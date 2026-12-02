#' Extract coefficients and fit statistics from a model
#'
#' Pulls the numbers a regression table needs out of a fitted model. The
#' default method works for any model whose `summary()` has a coefficient
#' matrix (estimate, standard error, ...), which covers `lm()`, `glm()` and
#' many others. Models from the fixest package (`feols()`, `feglm()`,
#' `fepois()`, ...) and `survival::coxph()` have their own methods. Other
#' models are read through the broom package if it is installed.
#'
#' To support a new kind of model, write a method called
#' `extract_model.<class>()` that returns the same list structure.
#'
#' @param model A fitted model, such as from `lm()` or `glm()`.
#' @param level Confidence level for the confidence intervals.
#' @param ... Not used; here so methods can add their own arguments.
#'
#' @return A list with:
#'   * `coefs`: a data frame with columns `term`, `estimate`, `std.error`,
#'     `statistic`, `p.value`, `conf.low` and `conf.high`.
#'   * `gof`: a named numeric vector of fit statistics (`N`, `R2`,
#'     `Adj. R2`, `Within R2`, `Pseudo R2`, `AIC`, `BIC`, `Log Lik.`, `F`,
#'     `Sigma`, `RMSE`, `Deviance`, plus `df.resid` and `F.df1` for degrees
#'     of freedom), `NA` where not available.
#'   * `dv`: the name of the dependent variable.
#'   * `fe`: names of fixed effects (empty if none).
#'   * `se_type`: the kind of standard errors, e.g. `"Clustered"` (empty if
#'     classical).
#'   * `df`: degrees of freedom used for t tests (`Inf` for z tests).
#' @export
#' @examples
#' m <- lm(mpg ~ wt + hp, data = mtcars)
#' extract_model(m)
extract_model <- function(model, level = 0.95, ...) {
  UseMethod("extract_model")
}

.gof_names <- c("N", "R2", "Adj. R2", "Within R2", "Pseudo R2", "AIC", "BIC",
                "Log Lik.", "F", "Sigma", "RMSE", "Deviance", "df.resid",
                "F.df1")

new_gof <- function() {
  g <- rep(NA_real_, length(.gof_names))
  names(g) <- .gof_names
  g
}

#' @export
extract_model.default <- function(model, level = 0.95, ...) {
  s <- tryCatch(summary(model), error = function(e) NULL)
  ct <- if (!is.null(s)) tryCatch(stats::coef(s), error = function(e) NULL)

  if (is.null(ct) || !is.matrix(ct) || ncol(ct) < 2) {
    out <- extract_via_broom(model, level)
    if (!is.null(out)) return(out)
    stop(
      "regstyle doesn't know how to read a model of class '", class(model)[1],
      "'. Installing the broom package may help, or you can add support by ",
      "writing an extract_model.", class(model)[1], "() method.",
      call. = FALSE
    )
  }

  df <- tryCatch(stats::df.residual(model), error = function(e) NULL)
  co <- coefs_from_table(ct, level, df)

  gof <- new_gof()
  gof[["N"]] <- safe_num(stats::nobs(model))
  gof[["R2"]] <- safe_num(s$r.squared)
  gof[["Adj. R2"]] <- safe_num(s$adj.r.squared)
  gof[["AIC"]] <- safe_num(stats::AIC(model))
  gof[["BIC"]] <- safe_num(stats::BIC(model))
  gof[["Log Lik."]] <- safe_num(stats::logLik(model))
  gof[["F"]] <- safe_num(s$fstatistic[1])
  gof[["F.df1"]] <- safe_num(s$fstatistic[2])
  gof[["Sigma"]] <- safe_num(s$sigma)
  gof[["RMSE"]] <- safe_num(sqrt(mean(stats::residuals(model)^2)))
  gof[["Deviance"]] <- safe_num(stats::deviance(model))
  gof[["df.resid"]] <- safe_num(stats::df.residual(model))
  if (inherits(model, "glm")) {
    gof[["Pseudo R2"]] <- safe_num(1 - model$deviance / model$null.deviance)
  }

  list(coefs = co$coefs, gof = gof, dv = get_dv(model), fe = character(0),
       se_type = "", df = co$df)
}

#' @export
extract_model.fixest <- function(model, level = 0.95, ...) {
  # Works for feols(), feglm(), fepois() and other fixest models. The
  # standard errors are whatever the model was estimated with (e.g.
  # feols(..., cluster = ~id), or summary(m, vcov = "hetero")).
  ct <- fixest::coeftable(model)
  df <- tryCatch(fixest::degrees_freedom(model, "t"), error = function(e) NULL)
  co <- coefs_from_table(ct, level, df)

  r2 <- function(type) safe_num(fixest::r2(model, type))
  is_ols <- identical(model$method, "feols")

  gof <- new_gof()
  gof[["N"]] <- safe_num(stats::nobs(model))
  gof[["R2"]] <- if (is_ols) r2("r2") else NA_real_
  gof[["Adj. R2"]] <- if (is_ols) r2("ar2") else NA_real_
  gof[["Within R2"]] <- r2("wr2")
  gof[["Pseudo R2"]] <- if (is_ols) NA_real_ else r2("pr2")
  gof[["AIC"]] <- safe_num(stats::AIC(model))
  gof[["BIC"]] <- safe_num(stats::BIC(model))
  gof[["Log Lik."]] <- safe_num(stats::logLik(model))
  gof[["Sigma"]] <- safe_num(sqrt(model$sigma2))
  gof[["RMSE"]] <- safe_num(sqrt(mean(stats::residuals(model)^2)))
  gof[["Deviance"]] <- safe_num(stats::deviance(model))
  gof[["df.resid"]] <- safe_num(fixest::degrees_freedom(model, "resid"))

  # The overall F test; left as NA if this fixest version can't give it
  ft <- tryCatch(fixest::fitstat(model, "f", simplify = TRUE),
                 error = function(e) NULL)
  gof[["F"]] <- safe_num(ft$stat)
  gof[["F.df1"]] <- safe_num(ft$df1)

  se_type <- tryCatch({
    type <- attr(ct, "type")
    if (is.null(type)) type <- attr(model$cov.scaled, "type")
    if (is.null(type)) "" else as.character(type)[1]
  }, error = function(e) "")

  fe <- if (is.null(model$fixef_vars)) character(0) else as.character(model$fixef_vars)

  list(coefs = co$coefs, gof = gof, dv = get_dv(model, model$fml), fe = fe,
       se_type = se_type, df = co$df)
}

#' @export
extract_model.coxph <- function(model, level = 0.95, ...) {
  s <- summary(model)
  ct <- s$coefficients
  se <- if ("robust se" %in% colnames(ct)) ct[, "robust se"] else ct[, "se(coef)"]
  m <- cbind(
    Estimate = unname(ct[, "coef"]),
    `Std. Error` = unname(se),
    `z value` = unname(ct[, "z"]),
    `Pr(>|z|)` = unname(ct[, ncol(ct)])
  )
  rownames(m) <- rownames(ct)
  co <- coefs_from_table(m, level, Inf)

  gof <- new_gof()
  gof[["N"]] <- safe_num(stats::nobs(model))
  gof[["AIC"]] <- safe_num(stats::AIC(model))
  gof[["BIC"]] <- safe_num(stats::BIC(model))
  gof[["Log Lik."]] <- safe_num(stats::logLik(model))

  list(coefs = co$coefs, gof = gof, dv = get_dv(model), fe = character(0),
       se_type = if ("robust se" %in% colnames(ct)) "Robust" else "",
       df = Inf)
}

# Fallback for model classes without a usable summary(): ask broom
extract_via_broom <- function(model, level) {
  if (!requireNamespace("broom", quietly = TRUE)) return(NULL)
  td <- tryCatch(broom::tidy(model, conf.int = TRUE, conf.level = level),
                 error = function(e) NULL)
  if (is.null(td) || !all(c("term", "estimate", "std.error") %in% names(td))) {
    return(NULL)
  }
  td <- as.data.frame(td)
  est <- td$estimate
  se <- td$std.error
  stat <- if ("statistic" %in% names(td)) td$statistic else est / se
  p <- if ("p.value" %in% names(td)) td$p.value else 2 * stats::pnorm(-abs(stat))
  crit <- stats::qnorm(1 - (1 - level) / 2)
  lo <- if ("conf.low" %in% names(td)) td$conf.low else est - crit * se
  hi <- if ("conf.high" %in% names(td)) td$conf.high else est + crit * se
  coefs <- data.frame(term = as.character(td$term), estimate = est,
                      std.error = se, statistic = stat, p.value = p,
                      conf.low = lo, conf.high = hi,
                      stringsAsFactors = FALSE, row.names = NULL)

  gof <- new_gof()
  gof[["N"]] <- safe_num(stats::nobs(model))
  gl <- tryCatch(as.data.frame(broom::glance(model)), error = function(e) NULL)
  if (!is.null(gl)) {
    pick <- function(col) if (col %in% names(gl)) safe_num(gl[[col]][1]) else NA_real_
    gof[["R2"]] <- pick("r.squared")
    gof[["Adj. R2"]] <- pick("adj.r.squared")
    gof[["AIC"]] <- pick("AIC")
    gof[["BIC"]] <- pick("BIC")
    gof[["Log Lik."]] <- pick("logLik")
    gof[["Sigma"]] <- pick("sigma")
    gof[["Deviance"]] <- pick("deviance")
  }
  list(coefs = coefs, gof = gof, dv = get_dv(model), fe = character(0),
       se_type = "", df = Inf)
}

# Build the coefficient data frame from a coefficient matrix with columns
# estimate, std. error, statistic, p-value (the usual summary() layout).
# Returns the data frame and the degrees of freedom that were used
# (Inf for z tests).
coefs_from_table <- function(ct, level, df) {
  stat <- if (ncol(ct) >= 3) unname(ct[, 3]) else NULL
  p <- if (ncol(ct) >= 4) unname(ct[, 4]) else NULL

  # Use the t distribution for t statistics, the normal for z statistics
  stat_name <- if (ncol(ct) >= 3 && !is.null(colnames(ct))) colnames(ct)[3] else "z value"
  use_t <- startsWith(stat_name, "t") && is.numeric(df) && length(df) == 1 &&
    is.finite(df) && df > 0
  df_eff <- if (use_t) df else Inf

  list(
    coefs = make_coefs(rownames(ct), unname(ct[, 1]), unname(ct[, 2]),
                       stat, p, df_eff, level),
    df = df_eff
  )
}

# One coefficient data frame. Fills in the statistic, p-value and confidence
# interval from the estimate and standard error where they are not given.
make_coefs <- function(term, est, se, stat = NULL, p = NULL, df = Inf,
                       level = 0.95) {
  finite_df <- is.numeric(df) && length(df) == 1 && is.finite(df) && df > 0
  if (is.null(stat)) stat <- est / se
  if (is.null(p)) {
    p <- if (finite_df) 2 * stats::pt(-abs(stat), df) else 2 * stats::pnorm(-abs(stat))
  }
  alpha <- (1 - level) / 2
  crit <- if (finite_df) stats::qt(1 - alpha, df) else stats::qnorm(1 - alpha)
  data.frame(
    term = term,
    estimate = est,
    std.error = se,
    statistic = stat,
    p.value = p,
    conf.low = est - crit * se,
    conf.high = est + crit * se,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

get_dv <- function(model, fml = NULL) {
  tryCatch({
    if (is.null(fml)) fml <- stats::formula(model)
    deparse1(fml[[2]])
  }, error = function(e) "")
}

# Evaluate an expression, returning NA instead of an error or a non-number
safe_num <- function(expr) {
  out <- tryCatch(expr, error = function(e) NULL, warning = function(w) NULL)
  if (is.null(out) || length(out) != 1) return(NA_real_)
  as.numeric(out)
}
