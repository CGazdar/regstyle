#' Make a regression table object
#'
#' Combines one or more fitted models into a single table. Most people will
#' call [regstyle()], which does this and prints the result. Printing a
#' `regtable` shows it in the console; use [to_latex()], [to_html()],
#' [to_markdown()] and [to_text()] to get the code.
#'
#' @param ... One or more fitted models (e.g. from `lm()`, `glm()` or
#'   `fixest::feols()`), or a single list of models. Naming them
#'   (`regtable(Base = m1, Full = m2)`) sets the column names.
#' @param style A preset name (see [list_styles()]) or a style made with
#'   [reg_style()].
#' @param style_args A list of style settings to change for this table only,
#'   e.g. `list(digits = 2, stars = FALSE)`.
#' @param model_names Column names for the models. Overrides names given in
#'   `...`.
#' @param coef_labels A named character vector to rename coefficients, e.g.
#'   `c(wt = "Weight", hp = "Horsepower")`. Coefficients named here are
#'   listed first, in this order.
#' @param dv_labels Names for the dependent variables, shown when the style
#'   shows them. Either one label per model, or a named vector that maps
#'   variable names to labels, e.g. `c(mpg = "Miles per gallon")`.
#' @param keep,omit Regular expressions (one or several) that choose which
#'   coefficients to show or hide, matched against the original coefficient
#'   names. `omit = "year"` hides every coefficient with "year" in its name.
#' @param add_rows Extra rows to put above the fit statistics, such as
#'   "Controls: Yes". Either a named list, `list(Controls = c("Yes", "Yes"))`
#'   with one value per model, or a data frame whose first column is the
#'   row label and whose other columns are the models.
#' @param groups Headers that span groups of models. Either a named list of
#'   model numbers, `list(OLS = 1:2, IV = 3:4)`, or a named vector of how
#'   many models each group covers, `c(OLS = 2, IV = 2)`.
#' @param vcov How to compute standard errors, in place of the usual ones:
#'   `"robust"` (same as `"HC1"`, like Stata), `"HC0"` to `"HC5"`,
#'   `"cluster"` (needs `cluster`), `"classical"`, a covariance matrix with
#'   named rows and columns, or a function that takes the model and returns
#'   one. Give a list to use a different one for each model. For `lm()`,
#'   `"HC0"` to `"HC3"` work without extra packages; the rest need the
#'   sandwich package. For fixest models it is passed to `summary()`.
#' @param cluster Cluster identifiers for `vcov = "cluster"`: a vector with
#'   one value per observation used in the model (for fixest models, a
#'   formula such as `~id`). A list gives one for each model. Giving
#'   `cluster` alone implies `vcov = "cluster"`.
#' @param exponentiate Show exponentiated coefficients (odds ratios, rate
#'   ratios, hazard ratios) with delta-method standard errors. One value, or
#'   one per model.
#' @param title Optional title (used as the caption in LaTeX).
#' @param notes Optional extra notes printed under the table.
#'
#' @return A `regtable` object.
#' @export
#' @examples
#' m1 <- lm(mpg ~ wt, data = mtcars)
#' m2 <- lm(mpg ~ wt + hp, data = mtcars)
#'
#' regtable(m1, m2)
#' regtable(m1, m2, style = "econ")
#' regtable(Base = m1, Full = m2, style = "apa",
#'          coef_labels = c(wt = "Weight", hp = "Horsepower"))
#' regtable(m1, m2, vcov = "HC1", add_rows = list(Controls = c("No", "Yes")))
regtable <- function(..., style = "default", style_args = NULL,
                     model_names = NULL, coef_labels = NULL, dv_labels = NULL,
                     keep = NULL, omit = NULL, add_rows = NULL, groups = NULL,
                     vcov = NULL, cluster = NULL, exponentiate = FALSE,
                     title = NULL, notes = NULL) {
  split <- split_style_settings(list(...))
  models <- split$models
  if (length(split$settings) > 0) {
    style_args <- utils::modifyList(as.list(style_args), split$settings)
  }
  if (length(models) == 1 && identical(class(models[[1]]), "list")) {
    models <- models[[1]]
  }
  if (length(models) == 0) {
    stop("Please supply at least one model.", call. = FALSE)
  }
  check_models(models, "regtable")
  models <- expand_multi(models)
  k <- length(models)

  if (!inherits(style, "reg_style")) style <- reg_style(style)
  if (length(style_args) > 0) {
    style <- do.call(reg_style, c(list(style), style_args))
  }

  if (!is.null(coef_labels) && (!is.character(coef_labels) || is.null(names(coef_labels)))) {
    stop("`coef_labels` must be a named character vector, like c(wt = \"Weight\").",
         call. = FALSE)
  }
  if (!is.null(keep) && !is.character(keep)) {
    stop("`keep` must be a character vector of patterns.", call. = FALSE)
  }
  if (!is.null(omit) && !is.character(omit)) {
    stop("`omit` must be a character vector of patterns.", call. = FALSE)
  }
  if (!length(exponentiate) %in% c(1, k)) {
    stop("`exponentiate` must be one value or one per model (", k, ").",
         call. = FALSE)
  }

  vcovs <- recycle_arg(vcov, k, "vcov")
  clusters <- recycle_arg(cluster, k, "cluster")
  expo <- rep_len(as.logical(exponentiate), k)

  extracted <- lapply(seq_len(k), function(i) {
    extract_one(models[[i]], style$level, vcovs[[i]], clusters[[i]], expo[i])
  })

  if (!is.null(dv_labels)) {
    if (!is.null(names(dv_labels))) {
      for (i in seq_len(k)) {
        if (extracted[[i]]$dv %in% names(dv_labels)) {
          extracted[[i]]$dv <- unname(dv_labels[[extracted[[i]]$dv]])
        }
      }
    } else {
      if (length(dv_labels) != k) {
        stop("`dv_labels` must have one label per model (", k, ") or be named.",
             call. = FALSE)
      }
      for (i in seq_len(k)) extracted[[i]]$dv <- as.character(dv_labels[i])
    }
  }

  if (is.null(model_names)) {
    model_names <- names(models)
    if (is.null(model_names)) model_names <- rep("", k)
    blank <- is.na(model_names) | model_names == ""
    defaults <- if (identical(style$model_names, "dv")) {
      vapply(extracted, function(e) e$dv, character(1))
    } else {
      sprintf(style$model_names, seq_len(k))
    }
    model_names[blank] <- defaults[blank]
  }
  if (length(model_names) != k) {
    stop("`model_names` must have one name per model (", k, ").", call. = FALSE)
  }

  structure(
    list(
      models = extracted,
      model_names = as.character(model_names),
      coef_labels = coef_labels,
      keep = keep,
      omit = omit,
      add_rows = normalize_add_rows(add_rows, k),
      groups = normalize_groups(groups, k),
      title = title,
      notes = notes,
      style = style
    ),
    class = "regtable"
  )
}

#' @export
print.regtable <- function(x, ...) {
  cat(format_text(x), sep = "\n")
  invisible(x)
}

# fixest can return several estimations in one object, e.g.
# feols(c(y1, y2) ~ x, ...); split those into separate models
expand_multi <- function(models) {
  pieces <- lapply(models, function(m) {
    if (inherits(m, "fixest_multi")) as.list(m) else list(m)
  })
  unlist(pieces, recursive = FALSE)
}

# One value per model: NULL stays NULL, a plain list is taken as one per
# model, anything else (a string, matrix, function, vector) applies to all
recycle_arg <- function(arg, k, what) {
  if (is.null(arg)) return(vector("list", k))
  if (is.list(arg) && !is.data.frame(arg)) {
    if (length(arg) == 1) arg <- rep(arg, k)
    if (length(arg) != k) {
      stop("`", what, "` as a list must have one element per model (", k, ").",
           call. = FALSE)
    }
    return(arg)
  }
  rep(list(arg), k)
}

# add_rows in any accepted shape -> list of list(label, values)
normalize_add_rows <- function(add_rows, k) {
  if (is.null(add_rows)) return(NULL)
  rows <- list()
  if (is.data.frame(add_rows)) {
    if (ncol(add_rows) != k + 1) {
      stop("`add_rows` as a data frame needs a label column plus one column ",
           "per model (", k + 1, " columns).", call. = FALSE)
    }
    for (i in seq_len(nrow(add_rows))) {
      rows[[i]] <- list(
        label = as.character(add_rows[[1]][i]),
        values = vapply(seq_len(k), function(j) as.character(add_rows[[j + 1]][i]),
                        character(1))
      )
    }
  } else if (is.list(add_rows)) {
    nms <- names(add_rows)
    for (i in seq_along(add_rows)) {
      el <- as.character(add_rows[[i]])
      nm <- if (is.null(nms)) "" else nms[i]
      rows[[i]] <- if (nzchar(nm)) list(label = nm, values = el)
                   else list(label = el[1], values = el[-1])
    }
  } else {
    stop("`add_rows` must be a named list or a data frame.", call. = FALSE)
  }
  for (r in rows) {
    if (length(r$values) != k) {
      stop("Each added row needs one value per model (", k, "); \"", r$label,
           "\" has ", length(r$values), ".", call. = FALSE)
    }
  }
  rows
}

# groups in any accepted shape -> list(label, from, to) in model numbers
normalize_groups <- function(groups, k) {
  if (is.null(groups)) return(NULL)
  if (is.null(names(groups)) || any(names(groups) == "")) {
    stop("`groups` must be named, e.g. list(OLS = 1:2, IV = 3:4).", call. = FALSE)
  }
  if (is.list(groups)) {
    from <- vapply(groups, function(g) min(g), numeric(1))
    to <- vapply(groups, function(g) max(g), numeric(1))
    contiguous <- vapply(groups, function(g) all(diff(sort(g)) == 1), logical(1))
    if (!all(contiguous)) {
      stop("Each group in `groups` must be a run of neighbouring models.",
           call. = FALSE)
    }
  } else {
    to <- cumsum(groups)
    from <- to - groups + 1
  }
  from <- unname(from)
  to <- unname(to)
  ord <- order(from)
  if (any(from < 1) || any(to > k) || any(from[ord][-1] <= to[ord][-length(to)])) {
    stop("`groups` must not overlap and must refer to models 1 to ", k, ".",
         call. = FALSE)
  }
  list(label = names(groups), from = from, to = to)
}

# Style settings given directly in the call, e.g. regstyle(m1, stars = FALSE),
# arrive in `...` together with the models. Split them off.
split_style_settings <- function(items) {
  nms <- names(items)
  if (is.null(nms)) return(list(models = items, settings = list()))
  hit <- nms %in% setdiff(names(.style_defaults), "name")
  list(models = items[!hit], settings = items[hit])
}

# Stop with a helpful message if something that is not a model (a stray word,
# TRUE/FALSE or number, usually a misspelt option) was given among the models
check_models <- function(models, fn) {
  bad <- vapply(models, function(m) is.atomic(m), logical(1))
  if (!any(bad)) return(invisible(TRUE))
  nms <- names(models)
  if (is.null(nms)) nms <- rep("", length(models))
  vals <- vapply(models[bad], function(v) paste(format(v), collapse = ", "),
                 character(1))
  labs <- ifelse(nzchar(nms[bad]), paste0(nms[bad], " = ", vals), vals)
  stop(
    fn, "() got ", paste(labs, collapse = "; "), " where it expected a model. ",
    "Options after the models must be named and spelled exactly (style ",
    "settings such as stars = FALSE or digits = 2 are allowed; see ?reg_style). ",
    if (fn == "regtable") {
      "regtable() has no `type` option: use regstyle(m1, type = \"latex\") for one-step output."
    } else {
      "For example: regstyle(m1, m2, style = \"econ\", type = \"latex\")."
    },
    " Options must be named, not given by position.",
    call. = FALSE
  )
}
