# Turn a regtable into the cells of a table. The text, LaTeX, HTML and
# Markdown output are all drawn from this, so the content is always the same;
# only the drawing differs.
#
# Returns a list with:
#   headers  list of header rows. Each has a `label` (first column) and
#            vectors `text`, `from`, `to`: each text spans columns from..to,
#            and the spans tile columns 2..ncol. `rule = TRUE` draws a line
#            under the spans.
#   body     matrix of coefficient rows; first column holds the labels
#   gof      matrix of extra rows (fixed effects, added rows, fit
#            statistics), or NULL
#   notes    character vector of notes
#   ncol     number of columns;  k  number of models;  m  columns per model
build_table <- function(x, format = c("text", "latex", "html", "markdown"),
                        escape = TRUE) {
  format <- match.arg(format)
  if (inherits(x, "regsummary")) return(build_summary(x, format, escape))

  st <- x$style
  esc <- esc_fun(format, escape)
  num <- num_fun(format)

  k <- length(x$models)
  terms <- order_terms(x)
  if (length(terms) == 0) {
    stop("No coefficients left to show. Check `keep`, `omit` and the style's ",
         "`show_intercept`.", call. = FALSE)
  }
  labels <- esc(term_labels(terms, x))
  n <- length(terms)
  br <- get_brackets(st)

  layout <- st$uncertainty_position
  cols <- if (layout == "beside") beside_columns(st) else "estimate"
  m <- length(cols)
  nc <- 1 + k * m
  blk_from <- 1 + (seq_len(k) - 1) * m + 1   # first column of each model
  blk_to <- 1 + seq_len(k) * m               # last column of each model

  attach_stars <- isTRUE(st$stars) && !("stars" %in% cols)
  cells <- lapply(x$models, function(mod) {
    lapply(model_cells(mod$coefs, terms, st, format, attach_stars), num)
  })
  get_mat <- function(what) {
    matrix(unlist(lapply(cells, function(cc) cc[[what]])), nrow = n, ncol = k)
  }

  # Body
  if (layout == "below") {
    has_unc <- st$uncertainty != "none"
    per_term <- 1 + has_unc + isTRUE(st$blank_between)
    body <- matrix("", nrow = n * per_term, ncol = nc)
    first <- (seq_len(n) - 1) * per_term + 1
    body[first, 1] <- labels
    body[first, -1] <- get_mat("estimate")
    if (has_unc) {
      unc <- get_mat(st$uncertainty)
      unc[] <- wrap(unc, br)
      body[first + 1, -1] <- unc
    }
  } else {
    body <- matrix("", nrow = n, ncol = nc)
    body[, 1] <- labels
    for (j in seq_len(k)) {
      for (i in seq_len(m)) {
        body[, blk_from[j] + i - 1] <- cells[[j]][[cols[i]]]
      }
    }
  }

  # Headers
  headers <- list()
  add_header <- function(label, text, from, to, rule = FALSE) {
    headers[[length(headers) + 1]] <<- list(label = label, text = text,
                                            from = from, to = to, rule = rule)
  }
  if (!is.null(x$groups)) {
    g <- group_spans(x$groups, k, blk_from, blk_to, esc)
    add_header("", g$text, g$from, g$to, rule = TRUE)
  }
  dvs <- vapply(x$models, function(mod) mod$dv, character(1))
  if (isTRUE(st$show_dv)) {
    if (nzchar(st$dv_label)) add_header("", esc(st$dv_label), 2, nc, rule = TRUE)
    if (length(unique(dvs)) == 1) {
      add_header("", esc(dvs[1]), 2, nc)
    } else {
      add_header("", esc(dvs), blk_from, blk_to)
    }
  }
  if (m > 1) {
    add_header("", esc(x$model_names), blk_from, blk_to, rule = TRUE)
    add_header(esc(st$term_header), rep(esc(col_labels(st, cols)), k), 2:nc, 2:nc)
  } else {
    add_header(esc(st$term_header), esc(x$model_names), blk_from, blk_to)
  }

  # Extra rows: fixed effects, standard-error type, rows added by the user,
  # then fit statistics. Each shows its value in the first column of a model.
  rows <- list()
  add_row <- function(label, values) {
    row <- rep("", nc)
    row[1] <- label
    row[blk_from] <- values
    rows[[length(rows) + 1]] <<- row
  }

  if (isTRUE(st$show_fe)) {
    fes <- unique(unlist(lapply(x$models, function(mod) mod$fe)))
    for (f in fes) {
      add_row(esc(sprintf(st$fe_label, f)),
              vapply(x$models, function(mod) {
                if (f %in% mod$fe) "Yes" else "No"
              }, character(1)))
    }
  }
  if (isTRUE(st$show_se_type)) {
    types <- vapply(x$models, function(mod) {
      if (is.null(mod$se_type)) "" else mod$se_type
    }, character(1))
    if (any(nzchar(types))) {
      types[!nzchar(types)] <- "IID"
      add_row(esc(st$se_type_label), esc(types))
    }
  }
  for (r in x$add_rows) {
    add_row(esc(r$label), esc(r$values))
  }

  for (key in gof_keys(x)) {
    v <- vapply(x$models, function(mod) gofv(mod, key), numeric(1))
    if (all(is.na(v))) next
    cell <- fmt_gof(v, key, st)
    if (isTRUE(st$gof_df) && key %in% c("Sigma", "F")) {
      cell <- gof_df_suffix(cell, key, x$models)
    }
    add_row(gof_label(key, format, st, esc), num(cell))
  }
  gof <- if (length(rows)) do.call(rbind, rows) else NULL

  # Notes
  notes <- character(0)
  if (isTRUE(st$notes)) {
    if (isTRUE(st$unc_note) && layout == "below" && st$uncertainty != "none") {
      notes <- c(notes, esc(unc_note(st, br)))
    }
    if (isTRUE(st$stars)) notes <- c(notes, star_note(st, format, esc))
    notes <- c(notes, esc(st$extra_note))
    if (any(vapply(x$models, function(mod) isTRUE(mod$exponentiated), logical(1)))) {
      notes <- c(notes, "Coefficients are exponentiated (odds, rate or hazard ratios).")
    }
  }
  if (!is.null(x$notes)) notes <- c(notes, esc(x$notes))

  list(headers = headers, body = body, gof = gof, notes = notes,
       ncol = nc, k = k, m = m)
}

esc_fun <- function(format, escape = TRUE) {
  if (!escape) return(identity)
  switch(format, latex = latex_escape, html = html_escape,
         markdown = md_escape, identity)
}

num_fun <- function(format) {
  if (format == "latex") latex_num else identity
}

# Spans for the group header row. The spans must cover every model column, so
# models outside any group get an empty span.
group_spans <- function(groups, k, blk_from, blk_to, esc) {
  text <- character(0)
  from <- integer(0)
  to <- integer(0)
  fill <- function(models) {
    for (j in models) {
      text <<- c(text, "")
      from <<- c(from, blk_from[j])
      to <<- c(to, blk_to[j])
    }
  }
  nxt <- 1
  for (i in order(groups$from)) {
    if (groups$from[i] > nxt) fill(nxt:(groups$from[i] - 1))
    text <- c(text, esc(groups$label[i]))
    from <- c(from, blk_from[groups$from[i]])
    to <- c(to, blk_to[groups$to[i]])
    nxt <- groups$to[i] + 1
  }
  if (nxt <= k) fill(nxt:k)
  list(text = text, from = from, to = to)
}

# A fit statistic from a model, NA if it has none
gofv <- function(mod, key) {
  if (key %in% names(mod$gof)) mod$gof[[key]] else NA_real_
}

# Add degrees of freedom to the residual standard error and F statistic, the
# way stargazer does: "2.593 (df = 29)" and "91.4 (df = 2; 29)"
gof_df_suffix <- function(cell, key, models) {
  for (j in seq_along(models)) {
    if (!nzchar(cell[j])) next
    d2 <- gofv(models[[j]], "df.resid")
    if (key == "Sigma") {
      if (!is.na(d2)) {
        cell[j] <- paste0(cell[j], " (df = ", formatC(d2, format = "d"), ")")
      }
    } else {
      d1 <- gofv(models[[j]], "F.df1")
      if (!is.na(d1) && !is.na(d2)) {
        cell[j] <- paste0(cell[j], " (df = ", formatC(d1, format = "d"), "; ",
                          formatC(d2, format = "d"), ")")
      }
    }
  }
  cell
}

# Which fit statistics to show: the style's list, plus within R2 and pseudo
# R2 when a model reports them (fixest fixed-effects and GLM models)
gof_keys <- function(x) {
  keys <- x$style$gof
  if (length(keys) == 0) return(keys)
  for (extra in c("Within R2", "Pseudo R2")) {
    if (extra %in% keys) next
    has <- any(vapply(x$models, function(mod) !is.na(gofv(mod, extra)), logical(1)))
    if (!has) next
    after <- max(c(0, match(c("R2", "Adj. R2", "Within R2"), keys)), na.rm = TRUE)
    keys <- append(keys, extra, after = if (after == 0) length(keys) else after)
  }
  keys
}

# Formatted cells for one model, one element per term
model_cells <- function(cf, terms, st, format, attach_stars) {
  r <- cf[match(terms, cf$term), , drop = FALSE]  # missing terms become NA rows
  d <- st$digits
  lt <- if (format == "html") "&lt;" else "<"

  stars <- if (isTRUE(st$stars)) get_stars(r$p.value, st$star_levels) else rep("", length(terms))
  stars_fmt <- fmt_stars(stars, format)

  est <- fmt_num(r$estimate, d)
  if (attach_stars) {
    est <- ifelse(stars == "", est, paste0(est, st$star_sep, stars_fmt))
  }

  ci <- ifelse(is.na(r$conf.low), "",
               paste0(fmt_num(r$conf.low, d), st$ci_sep, fmt_num(r$conf.high, d)))

  list(
    estimate = est,
    stars = stars_fmt,
    se = fmt_num(r$std.error, d),
    t = fmt_num(r$statistic, d),
    p = fmt_p(r$p.value, st, lt),
    ci = ci
  )
}

beside_columns <- function(st) {
  if (!is.null(st$beside_columns)) return(st$beside_columns)
  if (st$uncertainty == "none") "estimate" else c("estimate", st$uncertainty)
}

col_labels <- function(st, cols) {
  defaults <- c(estimate = "Estimate", stars = "", se = "SE", t = "t", p = "p",
                ci = paste0(st$level * 100, "% CI"))
  labs <- defaults[cols]
  hit <- cols %in% names(st$column_labels)
  labs[hit] <- st$column_labels[cols[hit]]
  unname(labs)
}

# Order coefficients: keep/omit filters, labelled ones first, then in order of
# appearance
order_terms <- function(x) {
  terms <- unique(unlist(lapply(x$models, function(m) m$coefs$term)))
  if (!isTRUE(x$style$show_intercept)) terms <- setdiff(terms, "(Intercept)")
  if (length(x$keep)) terms <- terms[grepl(paste(x$keep, collapse = "|"), terms)]
  if (length(x$omit)) terms <- terms[!grepl(paste(x$omit, collapse = "|"), terms)]
  if (!is.null(x$coef_labels)) {
    first <- intersect(names(x$coef_labels), terms)
    terms <- c(first, setdiff(terms, first))
  }
  if (isTRUE(x$style$intercept_last) && "(Intercept)" %in% terms) {
    terms <- c(setdiff(terms, "(Intercept)"), "(Intercept)")
  }
  terms
}

term_labels <- function(terms, x) {
  labs <- terms
  labs[labs == "(Intercept)"] <- x$style$intercept_label
  if (!is.null(x$coef_labels)) {
    hit <- terms %in% names(x$coef_labels)
    labs[hit] <- x$coef_labels[terms[hit]]
  }
  unname(labs)
}

get_brackets <- function(st) {
  if (identical(st$brackets, "auto")) {
    if (st$uncertainty == "ci") c("[", "]") else c("(", ")")
  } else {
    st$brackets
  }
}

wrap <- function(s, br) {
  ifelse(s == "", "", paste0(br[1], s, br[2]))
}

get_stars <- function(p, levels) {
  levels <- sort(levels)
  vapply(p, function(pi) {
    if (is.na(pi)) return("")
    hit <- names(levels)[pi < levels]
    if (length(hit)) hit[1] else ""
  }, character(1), USE.NAMES = FALSE)
}

fmt_stars <- function(s, format) {
  switch(format,
    latex = ifelse(s == "", "", paste0("$^{", s, "}$")),
    html = ifelse(s == "", "", paste0("<sup>", s, "</sup>")),
    markdown = gsub("*", "\\*", s, fixed = TRUE),
    s
  )
}

fmt_num <- function(x, digits, leading_zero = TRUE) {
  out <- formatC(x, format = "f", digits = digits)
  out[is.na(x)] <- ""
  if (!leading_zero) out <- sub("^(-?)0\\.", "\\1.", out)
  out
}

fmt_p <- function(p, st, lt = "<") {
  d <- if (is.null(st$p_digits)) st$digits else st$p_digits
  if (identical(st$p_format, "sci")) {
    out <- trimws(format.pval(p, digits = max(1, d - 1), eps = 2e-16))
    out <- sub("^<", lt, out)
  } else {
    out <- fmt_num(p, d)
    if (!is.null(st$p_min)) {
      small <- !is.na(p) & p < st$p_min
      out[small] <- paste0(lt, formatC(st$p_min, format = "f", digits = d))
    }
  }
  out[is.na(p)] <- ""
  out
}

fmt_gof <- function(v, key, st) {
  if (key == "N") {
    out <- formatC(v, format = "d", big.mark = ",")
    out[is.na(v)] <- ""
    return(out)
  }
  d <- if (!is.null(st$gof_digits)) {
    st$gof_digits
  } else if (key %in% c("AIC", "BIC")) {
    1
  } else {
    st$digits
  }
  lz <- if (key %in% c("R2", "Adj. R2", "Within R2", "Pseudo R2")) {
    isTRUE(st$r2_leading_zero)
  } else {
    TRUE
  }
  fmt_num(v, d, leading_zero = lz)
}

gof_label <- function(key, format, st, esc) {
  if (format == "latex" && key %in% names(st$gof_labels_latex)) {
    return(st$gof_labels_latex[[key]])
  }
  if (key %in% names(st$gof_labels)) return(esc(st$gof_labels[[key]]))
  text <- c(N = "Observations", R2 = "R2", `Adj. R2` = "Adj. R2",
            `Within R2` = "Within R2", `Pseudo R2` = "Pseudo R2",
            Sigma = "Residual SE")
  latex <- c(N = "Observations", R2 = "$R^2$", `Adj. R2` = "Adjusted $R^2$",
             `Within R2` = "Within $R^2$", `Pseudo R2` = "Pseudo $R^2$",
             Sigma = "Residual SE")
  lookup <- if (format == "latex") latex else text
  if (key %in% names(lookup)) lookup[[key]] else esc(key)
}

unc_note <- function(st, br) {
  what <- switch(st$uncertainty,
    se = "Standard errors",
    t = "t statistics",
    p = "p-values",
    ci = paste0(st$level * 100, "% confidence intervals")
  )
  where <- if (br[1] == "(") "parentheses" else "brackets"
  paste0(what, " in ", where, ".")
}

star_note <- function(st, format, esc) {
  lv <- sort(st$star_levels)        # most stars first
  vals <- vapply(lv, function(v) format(v, scientific = FALSE), character(1))
  s <- names(lv)
  sym <- switch(format,
    latex = paste0("$^{", s, "}$"),
    html = paste0("<sup>", s, "</sup>"),
    markdown = gsub("*", "\\*", s, fixed = TRUE),
    s
  )
  lt <- switch(format, latex = "$<$", html = "&lt;", "<")
  if (identical(st$star_note, "auto")) {
    paste0(sym, " p ", lt, " ", vals, collapse = "; ")
  } else if (identical(st$star_note, "compact")) {
    paste0(rev(sym), "p", lt, rev(vals), collapse = "; ")
  } else if (identical(st$star_note, "base")) {
    esc(paste0("Signif. codes: 0 ", paste0("'", s, "' ", vals, collapse = " "), " ' ' 1"))
  } else {
    esc(st$star_note)
  }
}
