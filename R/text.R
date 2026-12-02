#' Get a regression table as plain text
#'
#' Printing a table already shows this; `to_text()` is for when you want the
#' lines themselves, for example to save them to a file.
#'
#' @param x A table made with [regtable()].
#' @param file Optional path to write the text to.
#'
#' @return A character vector, one element per line (invisibly if `file` is
#'   given).
#' @export
#' @examples
#' tab <- regtable(lm(mpg ~ wt, data = mtcars))
#' to_text(tab)
to_text <- function(x, file = NULL) {
  check_regtable(x)
  lines <- structure(format_text(x), class = "regtable_code")
  if (!is.null(file)) {
    writeLines(lines, file)
    message("Table written to ", file)
    return(invisible(lines))
  }
  lines
}

format_text <- function(x) {
  tb <- build_table(x, "text")
  st <- x$style
  if (identical(st$text_frame, "markdown")) {
    lines <- format_markdown(tb, x)
  } else {
    lines <- format_rules(tb, x)
  }
  sub("\\s+$", "", lines)
}

# Table drawn with horizontal lines (stargazer, texreg, ...)
format_rules <- function(tb, x) {
  st <- x$style
  nc <- tb$ncol
  gap <- "   "
  g <- nchar(gap)
  width <- function(s) nchar(s, type = "width")

  # Column widths: wide enough for every cell...
  cells <- rbind(tb$body, tb$gof)
  w <- apply(cells, 2, function(col) max(width(col), 0))
  span_w <- function(from, to) sum(w[from:to]) + g * (to - from)

  # ...and for every header, widening spanned columns if needed
  for (h in tb$headers) {
    w[1] <- max(w[1], width(h$label))
    for (s in seq_along(h$text)) {
      cols <- h$from[s]:h$to[s]
      need <- width(h$text[s]) - span_w(h$from[s], h$to[s])
      if (need > 0) {
        L <- length(cols)
        add <- rep(need %/% L, L)
        add[L] <- add[L] + need %% L
        w[cols] <- w[cols] + add
      }
    }
  }
  total <- sum(w) + g * (nc - 1)

  render_row <- function(row) {
    out <- c(pad_right(row[1], w[1]),
             vapply(2:nc, function(j) pad_center(row[j], w[j]), character(1)))
    paste(out, collapse = gap)
  }
  render_header <- function(h) {
    spans <- vapply(seq_along(h$text), function(s) {
      pad_center(h$text[s], span_w(h$from[s], h$to[s]))
    }, character(1))
    paste(c(pad_right(h$label, w[1]), spans), collapse = gap)
  }
  underline <- function(h) {
    spans <- vapply(seq_along(h$text), function(s) {
      strrep(if (nzchar(h$text[s])) st$rule_mid else " ", span_w(h$from[s], h$to[s]))
    }, character(1))
    paste(c(strrep(" ", w[1]), spans), collapse = gap)
  }
  rule <- function(ch) if (nzchar(ch)) strrep(ch, total) else character(0)

  lines <- character(0)
  if (!is.null(x$title)) lines <- c(lines, pad_center(x$title, max(total, width(x$title))))
  lines <- c(lines, rule(st$rule_top))
  for (h in tb$headers) {
    lines <- c(lines, render_header(h))
    if (isTRUE(h$rule) && nzchar(st$rule_mid)) lines <- c(lines, underline(h))
  }
  lines <- c(lines, rule(st$rule_mid), apply(tb$body, 1, render_row))
  if (!is.null(tb$gof)) {
    lines <- c(lines, rule(st$rule_mid), apply(tb$gof, 1, render_row))
  }
  lines <- c(lines, rule(st$rule_top))
  c(lines, format_notes(tb$notes, st))
}

# Table drawn as markdown with pipes (modelsummary)
format_markdown <- function(tb, x) {
  nc <- tb$ncol
  head_rows <- lapply(tb$headers, function(h) {
    r <- rep("", nc)
    r[1] <- h$label
    r[h$from] <- h$text
    r
  })
  nh <- length(head_rows)
  all_rows <- rbind(do.call(rbind, head_rows), tb$body, tb$gof)
  w <- pmax(apply(all_rows, 2, function(col) max(nchar(col, type = "width"))), 3)

  fmt_row <- function(r) {
    padded <- vapply(seq_len(nc), function(j) pad_right(r[j], w[j]), character(1))
    paste0("| ", paste(padded, collapse = " | "), " |")
  }
  sep <- paste0("|", paste(strrep("-", w + 2), collapse = "|"), "|")

  lines <- character(0)
  if (!is.null(x$title)) lines <- c(lines, x$title, "")
  lines <- c(lines,
             apply(all_rows[seq_len(nh), , drop = FALSE], 1, fmt_row),
             sep,
             apply(all_rows[-seq_len(nh), , drop = FALSE], 1, fmt_row))
  c(lines, format_notes(tb$notes, x$style))
}

format_notes <- function(notes, st) {
  if (length(notes) == 0) return(character(0))
  prefix <- st$note_prefix
  if (!nzchar(prefix)) return(notes)
  indent <- strrep(" ", nchar(prefix) + 1)
  c(paste(prefix, notes[1]), paste0(indent, notes[-1]))
}

pad_right <- function(s, w) {
  paste0(s, strrep(" ", max(w - nchar(s, type = "width"), 0)))
}

pad_center <- function(s, w) {
  extra <- max(w - nchar(s, type = "width"), 0)
  left <- extra %/% 2
  paste0(strrep(" ", left), s, strrep(" ", extra - left))
}

check_regtable <- function(x) {
  if (!inherits(x, "regtable")) {
    stop("`x` must be a table made with regtable(), e.g. to_latex(regtable(m1, m2)).",
         call. = FALSE)
  }
}

#' @export
print.regtable_code <- function(x, ...) {
  cat(x, sep = "\n")
  invisible(x)
}
