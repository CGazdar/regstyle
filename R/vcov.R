# Replace a model's standard errors with robust, clustered or custom ones.
# Used by regtable(vcov = , cluster = ).

# Fix up one model: extract it, with different standard errors if asked
extract_one <- function(model, level, vcov, cluster, exponentiate) {
  if (is.null(vcov) && is.null(cluster)) {
    ex <- extract_model(model, level = level)
  } else if (inherits(model, "fixest")) {
    ex <- extract_model(refit_fixest_vcov(model, vcov, cluster), level = level)
  } else {
    ex <- apply_vcov(model, extract_model(model, level = level),
                     vcov, cluster, level)
  }
  if (isTRUE(exponentiate)) ex <- exponentiate_ex(ex)
  ex
}

apply_vcov <- function(model, ex, v, cluster, level) {
  res <- resolve_vcov(model, v, cluster)
  V <- res$V
  nm <- colnames(V)
  if (is.null(nm)) {
    stop("A custom `vcov` matrix needs row and column names that match the ",
         "coefficient names.", call. = FALSE)
  }
  idx <- match(ex$coefs$term, nm)
  if (anyNA(idx)) {
    stop("`vcov` doesn't cover these coefficients: ",
         paste(ex$coefs$term[is.na(idx)], collapse = ", "), call. = FALSE)
  }
  se <- sqrt(diag(V))[idx]
  ex$coefs <- make_coefs(ex$coefs$term, ex$coefs$estimate, unname(se),
                         df = ex$df, level = level)
  ex$se_type <- res$label
  ex
}

# Turn the `vcov` setting into a covariance matrix plus a label for the table
resolve_vcov <- function(model, v, cluster) {
  if (is.null(v)) v <- "cluster"
  if (is.matrix(v)) return(list(V = v, label = "Custom"))
  if (is.function(v)) return(list(V = as.matrix(v(model)), label = "Custom"))
  if (!is.character(v) || length(v) != 1) {
    stop("`vcov` must be a string like \"HC1\" or \"cluster\", a covariance ",
         "matrix, or a function that takes the model.", call. = FALSE)
  }

  key <- tolower(v)
  if (key %in% c("classical", "iid", "ols", "default", "standard")) {
    return(list(V = stats::vcov(model), label = "IID"))
  }
  if (key == "cluster") {
    if (is.null(cluster)) {
      stop("vcov = \"cluster\" needs the `cluster` argument.", call. = FALSE)
    }
    need_sandwich("clustered standard errors")
    return(list(V = sandwich::vcovCL(model, cluster = cluster),
                label = "Clustered"))
  }

  type <- if (key %in% c("robust", "hetero", "white", "stata")) "HC1" else toupper(v)
  if (!type %in% paste0("HC", 0:5)) {
    stop("Unknown `vcov` \"", v, "\". Use \"classical\", \"robust\", ",
         "\"HC0\" to \"HC5\", or \"cluster\".", call. = FALSE)
  }
  label <- paste0("Robust (", type, ")")
  if (requireNamespace("sandwich", quietly = TRUE)) {
    return(list(V = sandwich::vcovHC(model, type = type), label = label))
  }
  if (inherits(model, "lm") && !inherits(model, "glm") &&
      type %in% paste0("HC", 0:3)) {
    return(list(V = hc_lm(model, type), label = label))
  }
  need_sandwich(paste0(type, " standard errors for this kind of model"))
}

need_sandwich <- function(what) {
  if (!requireNamespace("sandwich", quietly = TRUE)) {
    stop("The sandwich package is needed for ", what,
         ". Install it with install.packages(\"sandwich\").", call. = FALSE)
  }
  invisible(TRUE)
}

# Heteroskedasticity-robust covariance for lm(), in base R, so that robust
# standard errors work without any extra package
hc_lm <- function(model, type) {
  X <- stats::model.matrix(model)
  X <- X[, !is.na(stats::coef(model)), drop = FALSE]
  e <- stats::residuals(model)
  if (!is.null(model$weights)) {
    sw <- sqrt(model$weights)
    X <- X * sw
    e <- e * sw
  }
  n <- nrow(X)
  k <- ncol(X)
  bread <- solve(crossprod(X))
  h <- rowSums((X %*% bread) * X)
  omega <- switch(type,
    HC0 = e^2,
    HC1 = e^2 * n / (n - k),
    HC2 = e^2 / (1 - h),
    HC3 = e^2 / (1 - h)^2
  )
  V <- bread %*% crossprod(X * sqrt(omega)) %*% bread
  dimnames(V) <- list(colnames(X), colnames(X))
  V
}

# fixest computes its own standard errors; ask it to redo the summary
refit_fixest_vcov <- function(model, v, cluster) {
  args <- list(model)
  if (!is.null(v)) {
    if (is.character(v)) {
      key <- tolower(v)
      v <- if (key %in% c("robust", "hetero", "white", "stata", "hc0", "hc1",
                          "hc2", "hc3")) {
        "hetero"
      } else if (key %in% c("classical", "default", "ols", "standard")) {
        "iid"
      } else {
        v
      }
      if (!identical(tolower(v), "cluster")) args$vcov <- v
    } else {
      args$vcov <- v
    }
  }
  if (!is.null(cluster)) args$cluster <- cluster
  do.call(base::summary, args)
}

# Show exponentiated coefficients (odds ratios, rate ratios, hazard ratios).
# Standard errors use the delta method; confidence limits are exponentiated.
exponentiate_ex <- function(ex) {
  cf <- ex$coefs
  e <- exp(cf$estimate)
  cf$std.error <- e * cf$std.error
  cf$estimate <- e
  cf$conf.low <- exp(cf$conf.low)
  cf$conf.high <- exp(cf$conf.high)
  ex$coefs <- cf
  ex$exponentiated <- TRUE
  ex
}
