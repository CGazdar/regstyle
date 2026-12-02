#' Make a styled regression table in one command
#'
#' The main function of the package, in the spirit of `stargazer()`: give it
#' your models, pick a style and an output type, and it prints the table. Give
#' it a data frame instead of models and it makes a summary-statistics table.
#'
#' @param ... One or more fitted models, e.g. `regstyle(m1, m2)`. Naming them
#'   (`regstyle(Base = m1, Full = m2)`) sets the column names. Models from
#'   `lm()`, `glm()` and fixest (`feols()` etc.) work; so do `coxph()` and,
#'   with the broom package installed, many other model types.
#' @param data Another way to give the models: a single model or a list of
#'   models, e.g. `regstyle(data = list(m1, m2))`. This is the fitted model,
#'   not the data frame it was fitted on. A data frame here (or in `...`) gives
#'   a summary-statistics table instead.
#' @param style A preset style name (see [list_styles()]) or your own style
#'   made with [reg_style()].
#' @param type Output type: `"text"` to read the table in the console,
#'   `"latex"` for LaTeX code, `"html"`, or `"markdown"`.
#' @param out Optional file path to save the output to, e.g. `"table1.tex"`.
#' @param style_args A list of style settings to change for this table only,
#'   e.g. `list(digits = 2, stars = FALSE)`. You can also give any style
#'   setting directly, e.g. `regstyle(m1, style = "apa", stars = FALSE)`.
#' @param model_names Column names for the models.
#' @param coef_labels A named character vector to rename coefficients, e.g.
#'   `c(wt = "Weight", hp = "Horsepower")`. Coefficients named here are
#'   listed first, in this order. For summary tables it renames variables.
#' @param dv_labels Names for the dependent variables: one per model, or a
#'   named vector like `c(mpg = "Miles per gallon")`.
#' @param keep,omit Regular expressions choosing which coefficients to show
#'   or hide, e.g. `omit = "year"`.
#' @param add_rows Extra rows above the fit statistics, e.g.
#'   `list(Controls = c("No", "Yes"))` or a data frame (label column, then
#'   one column per model).
#' @param groups Headers spanning groups of models, e.g.
#'   `list(OLS = 1:2, IV = 3:4)` or `c(OLS = 2, IV = 2)`.
#' @param vcov Replacement standard errors: `"robust"`, `"HC0"` to `"HC5"`,
#'   `"cluster"`, `"classical"`, a covariance matrix, or a function. A list
#'   gives one per model. See [regtable()].
#' @param cluster Cluster identifiers for clustered standard errors.
#' @param exponentiate Show odds / rate / hazard ratios instead of
#'   coefficients. One value, or one per model.
#' @param stats,vars For data frames: which statistics (`"N"`, `"Mean"`,
#'   `"SD"`, `"Min"`, `"P25"`, `"Median"`, `"P75"`, `"Max"`, `"NMiss"`) and
#'   which columns to summarise. See [summary_table()].
#' @param title Optional title (the caption in LaTeX).
#' @param notes Optional extra notes printed under the table.
#' @param label Optional LaTeX label for cross-references, e.g. `"tab:main"`.
#' @param size Optional LaTeX font size command, e.g. `"small"`.
#' @param float For LaTeX: wrap the table in a `table` float?
#'
#' @return The table's lines, invisibly. The table is printed as a side
#'   effect.
#' @export
#' @examples
#' m1 <- lm(mpg ~ wt, data = mtcars)
#' m2 <- lm(mpg ~ wt + hp, data = mtcars)
#'
#' regstyle(m1, m2)
#' regstyle(m1, m2, style = "econ", type = "latex")
#' regstyle(data = list(Base = m1, Full = m2), style = "apa",
#'          coef_labels = c(wt = "Weight", hp = "Horsepower"))
#'
#' # robust standard errors, an extra row, and a header over the columns
#' regstyle(m1, m2, vcov = "HC1", add_rows = list(Controls = c("No", "Yes")),
#'          groups = c(OLS = 2))
#'
#' # odds ratios from a logit
#' logit <- glm(am ~ wt, data = mtcars, family = binomial)
#' regstyle(logit, exponentiate = TRUE)
#'
#' # summary statistics of a data frame
#' regstyle(mtcars, vars = c("mpg", "wt", "hp"))
regstyle <- function(..., data = NULL, style = "default", type = "text",
                     out = NULL, style_args = NULL, model_names = NULL,
                     coef_labels = NULL, dv_labels = NULL, keep = NULL,
                     omit = NULL, add_rows = NULL, groups = NULL, vcov = NULL,
                     cluster = NULL, exponentiate = FALSE, stats = NULL,
                     vars = NULL, title = NULL, notes = NULL, label = NULL,
                     size = NULL, float = TRUE) {
  type <- tolower(type[1])
  type <- switch(type, tex = "latex", md = "markdown", type)
  type <- match.arg(type, c("text", "latex", "html", "markdown"))

  split <- split_style_settings(list(...))
  models <- split$models
  if (length(split$settings) > 0) {
    style_args <- utils::modifyList(as.list(style_args), split$settings)
  }
  if (!is.null(data)) {
    data_models <- if (identical(class(data), "list")) data else list(data)
    models <- c(data_models, models)
  }
  if (length(models) == 1 && identical(class(models[[1]]), "list")) {
    models <- models[[1]]
  }
  if (length(models) == 0) {
    stop("Please give at least one model, e.g. regstyle(m1, m2).", call. = FALSE)
  }

  check_models(models, "regstyle")

  is_df <- vapply(models, is.data.frame, logical(1))
  if (length(models) == 1 && is_df[1]) {
    tab <- summary_table(models[[1]], stats = stats, vars = vars,
                         labels = coef_labels, style = style,
                         style_args = style_args, title = title, notes = notes)
  } else if (any(is_df)) {
    stop(
      "regstyle() needs fitted models, not a data frame. Fit a model first, ",
      "e.g. m <- lm(y ~ x, data = mydata), then run regstyle(m). To summarise ",
      "a data frame, give regstyle() only that data frame.",
      call. = FALSE
    )
  } else {
    tab <- regtable(models, style = style, style_args = style_args,
                    model_names = model_names, coef_labels = coef_labels,
                    dv_labels = dv_labels, keep = keep, omit = omit,
                    add_rows = add_rows, groups = groups, vcov = vcov,
                    cluster = cluster, exponentiate = exponentiate,
                    title = title, notes = notes)
  }

  lines <- switch(type,
    text = to_text(tab),
    latex = to_latex(tab, label = label, size = size, float = float),
    html = to_html(tab),
    markdown = to_markdown(tab)
  )
  lines <- unclass(lines)

  cat(lines, sep = "\n")
  if (!is.null(out)) {
    writeLines(lines, out)
    message("Table saved to ", out)
  }
  invisible(lines)
}
