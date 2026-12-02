#' Get LaTeX code for a regression table
#'
#' Produces a `tabular` (wrapped in a `table` float by default) that you can
#' paste into a LaTeX document. Styles with `booktabs = TRUE` need
#' `\usepackage{booktabs}` in your preamble.
#'
#' @param x A table made with [regtable()].
#' @param file Optional path to write the code to, e.g. `"table1.tex"`. You
#'   can then use `\input{table1.tex}` in your document.
#' @param caption Table caption. Defaults to the table's `title`.
#' @param label Optional LaTeX label for cross-references, e.g. `"tab:main"`.
#' @param float If `TRUE`, wrap the tabular in a `table` environment.
#' @param size Optional font size command, e.g. `"small"` or `"footnotesize"`.
#' @param escape If `TRUE`, special characters in labels (like `_` or `%`)
#'   are escaped. Set to `FALSE` if your labels contain LaTeX math, like
#'   `"$\\beta_1$"`.
#'
#' @return A character vector of LaTeX lines; it prints as code (invisibly if
#'   `file` is given).
#' @export
#' @examples
#' m1 <- lm(mpg ~ wt, data = mtcars)
#' m2 <- lm(mpg ~ wt + hp, data = mtcars)
#' to_latex(regtable(m1, m2, style = "econ"), label = "tab:mpg")
to_latex <- function(x, file = NULL, caption = x$title, label = NULL,
                     float = TRUE, size = NULL, escape = TRUE) {
  check_regtable(x)
  tb <- build_table(x, "latex", escape = escape)
  st <- x$style
  nc <- tb$ncol
  bt <- isTRUE(st$booktabs)

  top <- if (bt) "\\toprule" else "\\hline\\hline"
  mid <- if (bt) "\\midrule" else "\\hline"
  bot <- if (bt) "\\bottomrule" else "\\hline\\hline"
  row <- function(r) paste0(paste(r, collapse = " & "), " \\\\")

  lines <- character(0)
  if (bt) lines <- c(lines, "% Requires \\usepackage{booktabs} in your preamble")
  if (float) lines <- c(lines, "\\begin{table}[htbp]", "\\centering")
  if (!is.null(size)) lines <- c(lines, paste0("\\", size))
  if (float && !is.null(caption)) {
    cap <- if (escape) latex_escape(caption) else caption
    lines <- c(lines, paste0("\\caption{", cap, "}"))
  }
  if (float && !is.null(label)) lines <- c(lines, paste0("\\label{", label, "}"))

  lines <- c(lines,
             paste0("\\begin{tabular}{l", strrep(st$latex_align, nc - 1), "}"),
             top)

  for (h in tb$headers) {
    spans <- ifelse(h$from == h$to, h$text,
                    sprintf("\\multicolumn{%d}{c}{%s}", h$to - h$from + 1, h$text))
    lines <- c(lines, row(c(h$label, spans)))
    if (isTRUE(h$rule)) {
      shown <- nzchar(h$text)
      pattern <- if (bt) "\\cmidrule(lr){%d-%d}" else "\\cline{%d-%d}"
      lines <- c(lines, paste0(sprintf(pattern, h$from[shown], h$to[shown]),
                               collapse = ""))
    }
  }

  lines <- c(lines, mid, apply(tb$body, 1, row))
  if (!is.null(tb$gof)) lines <- c(lines, mid, apply(tb$gof, 1, row))
  lines <- c(lines, bot)
  if (length(tb$notes)) {
    notes <- tb$notes
    if (nzchar(st$note_prefix)) {
      notes[1] <- paste0("\\textit{", latex_escape(st$note_prefix), "} ", notes[1])
    }
    lines <- c(lines, paste0("\\multicolumn{", nc, "}{l}{\\footnotesize ",
                             notes, "} \\\\"))
  }
  lines <- c(lines, "\\end{tabular}")
  if (float) lines <- c(lines, "\\end{table}")

  lines <- structure(lines, class = "regtable_code")
  if (!is.null(file)) {
    writeLines(lines, file)
    message("LaTeX code written to ", file)
    return(invisible(lines))
  }
  lines
}

# Escape characters that have a special meaning in LaTeX
latex_escape <- function(x) {
  x <- gsub("\\", "\001", x, fixed = TRUE)
  x <- gsub("([&%$#_{}])", "\\\\\\1", x)
  x <- gsub("~", "\\textasciitilde{}", x, fixed = TRUE)
  x <- gsub("^", "\\textasciicircum{}", x, fixed = TRUE)
  x <- gsub("|", "\\textbar{}", x, fixed = TRUE)
  x <- gsub("<", "\\textless{}", x, fixed = TRUE)
  x <- gsub(">", "\\textgreater{}", x, fixed = TRUE)
  gsub("\001", "\\textbackslash{}", x, fixed = TRUE)
}

# Typeset minus signs, "<" and en dashes properly in number cells
latex_num <- function(x) {
  x <- gsub("-", "$-$", x, fixed = TRUE)
  x <- gsub("<", "$<$", x, fixed = TRUE)
  gsub("–", "--", x, fixed = TRUE)
}
