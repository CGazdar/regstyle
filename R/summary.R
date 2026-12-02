#' Summary statistics table for a data frame
#'
#' Like stargazer's summary-statistics table: one row per numeric variable
#' with columns such as the mean and standard deviation. The result prints
#' in the console and works with [to_latex()], [to_html()] and so on.
#' `regstyle(mydata)` does the same thing in one step.
#'
#' @param data A data frame.
#' @param stats Which statistics to show, any of `"N"`, `"Mean"`, `"SD"`,
#'   `"Min"`, `"P25"`, `"Median"`, `"P75"`, `"Max"`, `"NMiss"` (number
#'   missing). Defaults to N, Mean, SD, Min, Max.
#' @param vars Optional character vector of columns to include. By default
#'   all numeric (and logical) columns.
#' @param labels Optional named character vector to rename variables.
#' @param style A preset name or a style from [reg_style()].
#' @param style_args A list of style settings to change for this table only.
#' @param title Optional title.
#' @param notes Optional note printed under the table.
#'
#' @return A table object, like [regtable()] makes.
#' @export
#' @examples
#' summary_table(mtcars, vars = c("mpg", "wt", "hp"))
#' summary_table(mtcars, stats = c("N", "Mean", "Median"), style = "stargazer")
summary_table <- function(data, stats = NULL, vars = NULL, labels = NULL,
                          style = "default", style_args = NULL,
                          title = NULL, notes = NULL) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  all_stats <- c("N", "Mean", "SD", "Min", "P25", "Median", "P75", "Max", "NMiss")
  if (is.null(stats)) stats <- c("N", "Mean", "SD", "Min", "Max")
  bad <- setdiff(stats, all_stats)
  if (length(bad) > 0) {
    stop("Unknown statistic(s): ", paste(bad, collapse = ", "),
         ". Choose from: ", paste(all_stats, collapse = ", "), ".", call. = FALSE)
  }

  if (!inherits(style, "reg_style")) style <- reg_style(style)
  if (length(style_args) > 0) {
    style <- do.call(reg_style, c(list(style), style_args))
  }

  cols <- if (is.null(vars)) names(data) else vars
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols) > 0) {
    stop("Not in the data: ", paste(missing_cols, collapse = ", "), ".", call. = FALSE)
  }
  numeric_col <- vapply(cols, function(nm) {
    is.numeric(data[[nm]]) || is.logical(data[[nm]])
  }, logical(1))
  if (is.null(vars) && any(!numeric_col)) {
    message("Skipping non-numeric columns: ",
            paste(cols[!numeric_col], collapse = ", "))
  }
  cols <- cols[numeric_col]
  if (length(cols) == 0) stop("No numeric columns to summarise.", call. = FALSE)

  mat <- matrix(NA_real_, nrow = length(cols), ncol = length(stats),
                dimnames = list(cols, stats))
  for (i in seq_along(cols)) {
    v <- as.numeric(data[[cols[i]]])
    for (j in seq_along(stats)) mat[i, j] <- compute_stat(v, stats[j])
  }

  lab <- cols
  if (!is.null(labels)) {
    hit <- cols %in% names(labels)
    lab[hit] <- labels[cols[hit]]
  }

  structure(
    list(stats = mat, labels = unname(lab), style = style, title = title,
         notes = notes),
    class = c("regsummary", "regtable")
  )
}

compute_stat <- function(v, s) {
  if (s == "NMiss") return(sum(is.na(v)))
  x <- v[!is.na(v)]
  if (s == "N") return(length(x))
  if (length(x) == 0) return(NA_real_)
  switch(s,
    Mean = mean(x),
    SD = stats::sd(x),
    Min = min(x),
    P25 = stats::quantile(x, 0.25, names = FALSE),
    Median = stats::median(x),
    P75 = stats::quantile(x, 0.75, names = FALSE),
    Max = max(x)
  )
}

# The cells of a summary-statistics table, in the same shape build_table()
# returns for regressions
build_summary <- function(x, format, escape = TRUE) {
  st <- x$style
  esc <- esc_fun(format, escape)
  num <- num_fun(format)
  mat <- x$stats
  stats <- colnames(mat)

  cells <- matrix("", nrow = nrow(mat), ncol = ncol(mat))
  for (j in seq_along(stats)) {
    if (stats[j] %in% c("N", "NMiss")) {
      out <- formatC(mat[, j], format = "d", big.mark = ",")
      out[is.na(mat[, j])] <- ""
      cells[, j] <- out
    } else {
      cells[, j] <- fmt_num(mat[, j], st$digits)
    }
  }
  cells[] <- num(cells)

  nice <- c(N = "N", Mean = "Mean", SD = "St. Dev.", Min = "Min",
            P25 = "Pctl(25)", Median = "Median", P75 = "Pctl(75)", Max = "Max",
            NMiss = "Missing")
  nc <- 1 + length(stats)
  body <- cbind(esc(x$labels), cells)
  dimnames(body) <- NULL

  headers <- list(list(label = esc(st$term_header), text = esc(unname(nice[stats])),
                       from = 2:nc, to = 2:nc, rule = FALSE))
  list(headers = headers, body = body, gof = NULL, notes = esc(x$notes),
       ncol = nc, k = length(stats), m = 1)
}
