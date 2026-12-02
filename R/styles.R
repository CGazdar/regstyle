# Every setting a style can have, with its default value
.style_defaults <- list(
  name = "default",

  # Numbers and stars
  digits = 3,                  # decimal places
  stars = TRUE,                # add significance stars?
  star_levels = c("***" = 0.001, "**" = 0.01, "*" = 0.05),
  star_sep = "",               # text between estimate and stars, e.g. " "

  # What goes next to each estimate, and where
  uncertainty = "se",          # "se", "ci", "t", "p" or "none"
  uncertainty_position = "below", # "below" the estimate, or "beside" it
  beside_columns = NULL,       # for "beside": columns per model, any of
                               # "estimate", "se", "t", "p", "ci", "stars"
  column_labels = character(0), # rename those columns, e.g. c(estimate = "B")
  brackets = "auto",           # "auto", or two characters like c("(", ")")
  ci_sep = ", ",               # text between the two ends of a CI
  level = 0.95,                # confidence level for "ci"
  p_digits = NULL,             # decimals for p-values (NULL = digits)
  p_min = NULL,                # show p-values below this as e.g. "<0.001"
  p_format = "fixed",          # "fixed" (0.012) or "sci" (1.2e-05, like summary())

  # Rows and headers
  show_intercept = TRUE,
  intercept_label = "(Intercept)",
  intercept_last = FALSE,      # move the intercept to the bottom?
  model_names = "Model %d",    # pattern for column names, or "dv" to use
                               # each model's dependent variable
  show_dv = FALSE,             # show the dependent variable above columns?
  dv_label = "",               # text above it, e.g. "Dependent variable:"
  term_header = "",            # header above the coefficient names
  blank_between = FALSE,       # blank line between coefficients?

  # Fixed effects and standard errors (fixest models, or vcov = )
  show_fe = TRUE,              # a "Yes"/"No" row per fixed effect
  fe_label = "%s fixed effects", # label pattern for those rows
  show_se_type = TRUE,         # a row saying e.g. "Clustered (id)"
  se_type_label = "Std. errors",

  # Fit statistics: any of "N", "R2", "Adj. R2", "Within R2", "Pseudo R2",
  # "AIC", "BIC", "Log Lik.", "F", "Sigma" (residual standard error), "RMSE",
  # "Deviance". Within and pseudo R2 are added automatically when available.
  gof = c("N", "R2", "Adj. R2", "AIC"),
  gof_labels = character(0),   # rename them, e.g. c(N = "n")
  gof_labels_latex = character(0), # LaTeX-only labels (not escaped)
  gof_digits = NULL,           # decimals (NULL = 1 for AIC/BIC, else digits)
  gof_df = FALSE,              # add (df = ..) to residual SE and F, like stargazer
  r2_leading_zero = TRUE,      # FALSE prints .45 instead of 0.45 for R2

  # Notes under the table
  notes = TRUE,                # FALSE turns off all automatic notes
  unc_note = TRUE,             # "Standard errors in parentheses."
  star_note = "auto",          # "auto", "compact" (*p<0.1), "base" (Signif.
                               # codes), or your own text
  extra_note = character(0),   # any other fixed note
  note_prefix = "Note:",

  # Drawing
  text_frame = "rules",        # text: "rules" (lines) or "markdown" (pipes)
  rule_top = "=",              # text: character for outer lines ("" = none)
  rule_mid = "-",              # text: character for inner lines ("" = none)
  booktabs = TRUE,             # LaTeX: booktabs rules instead of \hline?
  latex_align = "c"            # LaTeX: alignment of number columns ("c", "r", "l")
)

# Box-drawing line used by the huxtable and jtools styles
.hline <- "─"

# The preset styles; each only lists what differs from the defaults.
# The package-named presets imitate those packages' default output.
.style_presets <- list(
  default = list(),

  apa = list(
    name = "apa",
    digits = 2,
    uncertainty_position = "beside",
    column_labels = c(estimate = "B", se = "SE"),
    gof = c("N", "R2", "Adj. R2"),
    gof_labels = c(N = "N"),
    r2_leading_zero = FALSE
  ),

  econ = list(
    name = "econ",
    star_levels = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
    intercept_label = "Constant",
    intercept_last = TRUE,
    model_names = "(%d)",
    show_dv = TRUE,
    gof = c("N", "R2", "Adj. R2"),
    booktabs = FALSE
  ),

  minimal = list(
    name = "minimal",
    digits = 2,
    stars = FALSE,
    uncertainty = "ci",
    gof = "N",
    rule_top = "-"
  ),

  stargazer = list(
    name = "stargazer",
    star_levels = c("***" = 0.01, "**" = 0.05, "*" = 0.1),
    intercept_label = "Constant",
    intercept_last = TRUE,
    model_names = "(%d)",
    show_dv = TRUE,
    dv_label = "Dependent variable:",
    blank_between = TRUE,
    gof = c("N", "R2", "Adj. R2", "Sigma", "F"),
    gof_labels = c(`Adj. R2` = "Adjusted R2", Sigma = "Residual Std. Error",
                   F = "F Statistic"),
    gof_labels_latex = c(R2 = "R$^{2}$", `Adj. R2` = "Adjusted R$^{2}$",
                         Sigma = "Residual Std. Error", F = "F Statistic"),
    gof_df = TRUE,
    unc_note = FALSE,
    star_note = "compact",
    booktabs = FALSE
  ),

  modelsummary = list(
    name = "modelsummary",
    stars = FALSE,
    model_names = "(%d)",
    gof = c("N", "R2", "Adj. R2", "AIC", "BIC", "Log Lik.", "F", "RMSE"),
    gof_labels = c(N = "Num.Obs.", `Adj. R2` = "R2 Adj.", `Log Lik.` = "Log.Lik."),
    gof_labels_latex = c(N = "Num.Obs.", `Adj. R2` = "R2 Adj.", `Log Lik.` = "Log.Lik."),
    notes = FALSE,
    text_frame = "markdown"
  ),

  texreg = list(
    name = "texreg",
    digits = 2,
    star_sep = " ",
    gof = c("R2", "Adj. R2", "N"),
    gof_labels = c(R2 = "R^2", `Adj. R2` = "Adj. R^2", N = "Num. obs."),
    gof_labels_latex = c(R2 = "R$^2$", `Adj. R2` = "Adj. R$^2$", N = "Num. obs."),
    unc_note = FALSE,
    note_prefix = "",
    booktabs = FALSE
  ),

  huxtable = list(
    name = "huxtable",
    model_names = "(%d)",
    star_sep = " ",
    gof = c("N", "R2", "Log Lik.", "AIC"),
    gof_labels = c(N = "N", `Log Lik.` = "logLik"),
    gof_labels_latex = c(N = "N", R2 = "R2", `Log Lik.` = "logLik"),
    gof_digits = 3,
    unc_note = FALSE,
    note_prefix = "",
    rule_top = .hline,
    rule_mid = .hline
  ),

  jtools = list(
    name = "jtools",
    digits = 2,
    star_sep = " ",
    gof = c("N", "R2"),
    gof_labels = c(N = "N"),
    gof_labels_latex = c(N = "N", R2 = "R2"),
    unc_note = FALSE,
    note_prefix = "",
    rule_top = .hline,
    rule_mid = .hline
  ),

  sjplot = list(
    name = "sjplot",
    digits = 2,
    stars = FALSE,
    uncertainty = "ci",
    uncertainty_position = "beside",
    beside_columns = c("estimate", "ci", "p"),
    column_labels = c(estimate = "Estimates", ci = "CI", p = "p"),
    ci_sep = " – ",
    p_digits = 3,
    p_min = 0.001,
    model_names = "dv",
    term_header = "Predictors",
    gof = c("N", "R2", "Adj. R2"),
    gof_labels = c(N = "Observations", R2 = "R2", `Adj. R2` = "R2 adjusted"),
    gof_digits = 3,
    notes = FALSE
  ),

  gtsummary = list(
    name = "gtsummary",
    digits = 2,
    stars = FALSE,
    uncertainty = "ci",
    uncertainty_position = "beside",
    beside_columns = c("estimate", "ci", "p"),
    column_labels = c(estimate = "Beta", ci = "95% CI", p = "p-value"),
    p_digits = 3,
    p_min = 0.001,
    show_intercept = FALSE,
    term_header = "Characteristic",
    gof = character(0),
    unc_note = FALSE,
    extra_note = "CI = Confidence Interval",
    note_prefix = ""
  ),

  base = list(
    name = "base",
    digits = 4,
    star_levels = c("***" = 0.001, "**" = 0.01, "*" = 0.05, "." = 0.1),
    uncertainty_position = "beside",
    beside_columns = c("estimate", "se", "t", "p", "stars"),
    column_labels = c(se = "Std. Error", t = "t value", p = "Pr(>|t|)"),
    p_format = "sci",
    gof = c("Sigma", "R2", "Adj. R2", "F"),
    gof_labels = c(Sigma = "Residual standard error", R2 = "Multiple R-squared",
                   `Adj. R2` = "Adjusted R-squared", F = "F-statistic"),
    gof_digits = 4,
    unc_note = FALSE,
    star_note = "base",
    note_prefix = "",
    rule_top = "",
    rule_mid = ""
  )
)

#' Create or customise a table style
#'
#' A style is a list of settings that control how [regstyle()] tables look.
#' Start from one of the presets and change any setting you like.
#'
#' Presets of this package:
#' * `"default"`: 3 decimals, standard errors in parentheses below, stars at
#'   .05/.01/.001.
#' * `"apa"`: 2 decimals, B and SE side by side, no leading zero on R2.
#' * `"econ"`: economics-journal look, columns (1), (2), "Constant" last.
#' * `"minimal"`: no stars, 95% confidence intervals, only N.
#'
#' Presets that imitate the default output of other packages:
#' * `"stargazer"`: stargazer.
#' * `"modelsummary"`: modelsummary (no stars, many fit statistics).
#' * `"texreg"`: texreg's `screenreg()` / `texreg()`.
#' * `"huxtable"`: huxtable's `huxreg()`.
#' * `"jtools"`: jtools' `export_summs()`.
#' * `"sjplot"`: sjPlot's `tab_model()` (estimates, CI and p side by side).
#' * `"gtsummary"`: gtsummary's `tbl_regression()` (Beta, 95% CI, p-value).
#' * `"base"`: the coefficient table from base R's `summary()`.
#'
#' These are close imitations of each package's look, not exact copies.
#'
#' @param name Name of the preset to start from (see [list_styles()]), or an
#'   existing style made with `reg_style()` to build on.
#' @param ... Settings to change. See the comments in the "Settings" section
#'   below, or print a style to see all its current values.
#'
#' @section Settings:
#' `digits`, `stars`, `star_levels`, `star_sep`, `uncertainty` (`"se"`,
#' `"ci"`, `"t"`, `"p"`, `"none"`), `uncertainty_position` (`"below"`,
#' `"beside"`), `beside_columns`, `column_labels`, `brackets`, `ci_sep`,
#' `level`, `p_digits`, `p_min`, `p_format`, `show_intercept`,
#' `intercept_label`, `intercept_last`, `model_names`, `show_dv`,
#' `dv_label`, `term_header`, `blank_between`, `show_fe`, `fe_label`,
#' `show_se_type`, `se_type_label`, `gof`, `gof_labels`,
#' `gof_labels_latex`, `gof_digits`, `gof_df`, `r2_leading_zero`, `notes`,
#' `unc_note`, `star_note`, `extra_note`, `note_prefix`, `text_frame`,
#' `rule_top`, `rule_mid`, `booktabs`, `latex_align`.
#'
#' @return A `reg_style` object to pass to `regstyle(style = )`.
#' @export
#' @examples
#' reg_style("apa", digits = 3)
#' reg_style("default", uncertainty = "ci", stars = FALSE)
#' reg_style("stargazer", star_levels = c("**" = 0.01, "*" = 0.05))
reg_style <- function(name = "default", ...) {
  if (inherits(name, "reg_style")) {
    base <- unclass(name)
  } else {
    if (!is.character(name) || length(name) != 1 || !name %in% names(.style_presets)) {
      stop(
        "Unknown style '", paste(name, collapse = ", "), "'. Choose one of: ",
        paste(names(.style_presets), collapse = ", "), ".",
        call. = FALSE
      )
    }
    base <- utils::modifyList(.style_defaults, .style_presets[[name]])
  }

  overrides <- list(...)
  if (length(overrides) > 0 && (is.null(names(overrides)) || any(names(overrides) == ""))) {
    stop("All style settings must be named, e.g. reg_style(\"apa\", digits = 3).", call. = FALSE)
  }
  unknown <- setdiff(names(overrides), names(.style_defaults))
  if (length(unknown) > 0) {
    stop(
      "Unknown style setting(s): ", paste(unknown, collapse = ", "),
      ". See ?reg_style for the list.",
      call. = FALSE
    )
  }

  st <- utils::modifyList(base, overrides)

  st$uncertainty <- match.arg(st$uncertainty, c("se", "ci", "t", "p", "none"))
  st$uncertainty_position <- match.arg(st$uncertainty_position, c("below", "beside"))
  st$p_format <- match.arg(st$p_format, c("fixed", "sci"))
  st$text_frame <- match.arg(st$text_frame, c("rules", "markdown"))

  ok_cols <- c("estimate", "se", "t", "p", "ci", "stars")
  if (!is.null(st$beside_columns) && !all(st$beside_columns %in% ok_cols)) {
    stop("`beside_columns` can only contain: ", paste(ok_cols, collapse = ", "), ".",
         call. = FALSE)
  }
  if (!identical(st$brackets, "auto") && (!is.character(st$brackets) || length(st$brackets) != 2)) {
    stop("`brackets` must be \"auto\" or two characters, like c(\"[\", \"]\").", call. = FALSE)
  }
  if (isTRUE(st$stars) && (is.null(names(st$star_levels)) || any(names(st$star_levels) == ""))) {
    stop("`star_levels` must be named, like c(\"**\" = 0.01, \"*\" = 0.05).", call. = FALSE)
  }

  structure(st, class = "reg_style")
}

#' List the available preset styles
#'
#' @return A character vector of style names.
#' @export
#' @examples
#' list_styles()
list_styles <- function() {
  names(.style_presets)
}

#' Print the same models in every preset style
#'
#' Handy for picking a style: shows each preset one after another.
#'
#' @param ... Models to show. If none are given, two example models fitted
#'   on `mtcars` are used.
#' @param type `"text"` or `"latex"`.
#'
#' @return The style names, invisibly.
#' @export
#' @examples
#' style_gallery()
style_gallery <- function(..., type = "text") {
  models <- list(...)
  if (length(models) == 0) {
    models <- list(
      stats::lm(mpg ~ wt, data = datasets::mtcars),
      stats::lm(mpg ~ wt + hp, data = datasets::mtcars)
    )
  }
  for (s in list_styles()) {
    cat("\n### style = \"", s, "\"\n\n", sep = "")
    regstyle(data = models, style = s, type = type)
  }
  invisible(list_styles())
}

#' @export
print.reg_style <- function(x, ...) {
  cat("<reg_style: ", x$name, ">\n", sep = "")
  utils::str(unclass(x)[setdiff(names(x), "name")], no.list = TRUE, give.attr = FALSE)
  invisible(x)
}
