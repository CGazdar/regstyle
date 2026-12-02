#' Get HTML code for a regression table
#'
#' Produces an HTML `table` with its formatting built in, so you can paste it
#' into a web page, an R Markdown or Quarto document (use the chunk option
#' `results = "asis"`), or save it and open it in Word.
#'
#' @param x A table made with [regtable()].
#' @param file Optional path to write the HTML to, e.g. `"table1.html"`.
#' @param caption Table caption. Defaults to the table's `title`.
#' @param class CSS class given to the table, in case you want to style it.
#'
#' @return A character vector of HTML lines (invisibly if `file` is given).
#' @export
#' @examples
#' m1 <- lm(mpg ~ wt, data = mtcars)
#' to_html(regtable(m1, style = "stargazer"))
to_html <- function(x, file = NULL, caption = x$title, class = "regstyle") {
  check_regtable(x)
  tb <- build_table(x, "html")
  st <- x$style
  nc <- tb$ncol
  line <- "1px solid #000"

  cell <- function(tag, text, align = "center", style = "", span = 1) {
    paste0("<", tag, if (span > 1) paste0(" colspan=\"", span, "\"") else "",
           " style=\"text-align:", align, ";padding:2px 8px;", style, "\">",
           text, "</", tag, ">")
  }
  row_html <- function(r, tag, style = "") {
    cells <- cell(tag, r[1], "left", style)
    for (j in 2:length(r)) cells <- paste0(cells, cell(tag, r[j], "center", style))
    paste0("<tr>", cells, "</tr>")
  }

  lines <- paste0("<table class=\"", class, "\" style=\"border-collapse:collapse;",
                  "border-top:2px solid #000;border-bottom:2px solid #000;\">")
  if (!is.null(caption)) {
    lines <- c(lines, paste0("<caption>", html_escape(caption), "</caption>"))
  }

  lines <- c(lines, "<thead>")
  nh <- length(tb$headers)
  for (i in seq_len(nh)) {
    h <- tb$headers[[i]]
    last <- i == nh
    cells <- cell("th", h$label, "left", if (last) paste0("border-bottom:", line, ";") else "")
    for (s in seq_along(h$text)) {
      under <- (last || (isTRUE(h$rule) && nzchar(h$text[s])))
      cells <- paste0(cells, cell("th", h$text[s], "center",
                                  if (under) paste0("border-bottom:", line, ";") else "",
                                  span = h$to[s] - h$from[s] + 1))
    }
    lines <- c(lines, paste0("<tr>", cells, "</tr>"))
  }
  lines <- c(lines, "</thead>", "<tbody>")
  lines <- c(lines, apply(tb$body, 1, row_html, tag = "td"))
  if (!is.null(tb$gof)) {
    first <- row_html(tb$gof[1, ], "td", paste0("border-top:", line, ";"))
    rest <- if (nrow(tb$gof) > 1) apply(tb$gof[-1, , drop = FALSE], 1, row_html, tag = "td")
    lines <- c(lines, first, rest)
  }
  lines <- c(lines, "</tbody>")

  if (length(tb$notes)) {
    notes <- format_notes(tb$notes, st)
    note_html <- paste(trimws(notes), collapse = "<br>")
    lines <- c(lines, "<tfoot>",
               paste0("<tr>", cell("td", note_html, "left",
                                   paste0("font-size:smaller;border-top:", line, ";"),
                                   span = nc), "</tr>"),
               "</tfoot>")
  }
  lines <- c(lines, "</table>")

  lines <- structure(lines, class = "regtable_code")
  if (!is.null(file)) {
    writeLines(lines, file)
    message("HTML written to ", file)
    return(invisible(lines))
  }
  lines
}

#' Get a regression table as a Markdown table
#'
#' Produces a pipe table that works in Markdown, R Markdown and Quarto
#' documents. Stars are escaped so they are not read as emphasis.
#'
#' @param x A table made with [regtable()].
#' @param file Optional path to write the Markdown to.
#'
#' @return A character vector of lines (invisibly if `file` is given).
#' @export
#' @examples
#' m1 <- lm(mpg ~ wt, data = mtcars)
#' to_markdown(regtable(m1))
to_markdown <- function(x, file = NULL) {
  check_regtable(x)
  lines <- structure(format_markdown(build_table(x, "markdown"), x),
                     class = "regtable_code")
  if (!is.null(file)) {
    writeLines(lines, file)
    message("Markdown written to ", file)
    return(invisible(lines))
  }
  lines
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

md_escape <- function(x) {
  gsub("([*_|])", "\\\\\\1", x)
}
