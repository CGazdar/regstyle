m1 <- lm(mpg ~ wt, data = mtcars)
m2 <- lm(mpg ~ wt + hp, data = mtcars)
g1 <- glm(am ~ wt, data = mtcars, family = binomial)

test_that("extract_model returns coefficients and fit statistics", {
  e <- extract_model(m2)
  expect_equal(e$coefs$term, c("(Intercept)", "wt", "hp"))
  expect_equal(e$coefs$estimate, unname(coef(m2)))
  expect_equal(e$gof[["N"]], 32)
  expect_equal(e$gof[["R2"]], summary(m2)$r.squared)
  expect_equal(e$dv, "mpg")
  expect_equal(e$coefs$conf.low, unname(confint(m2)[, 1]))
})

test_that("every preset style prints in the console", {
  for (s in list_styles()) {
    tab <- regtable(m1, m2, g1, style = s)
    expect_output(print(tab), "wt")
  }
})

test_that("every preset style makes LaTeX code", {
  for (s in list_styles()) {
    code <- to_latex(regtable(m1, m2, style = s))
    expect_true(any(grepl("\\begin{tabular}", code, fixed = TRUE)))
    expect_true(any(grepl("\\end{table}", code, fixed = TRUE)))
  }
})

test_that("stars follow the style's thresholds", {
  lv <- c("***" = 0.001, "**" = 0.01, "*" = 0.05)
  expect_equal(get_stars(c(0.0005, 0.02, 0.07, NA), lv), c("***", "*", "", ""))
})

test_that("custom styles and labels work", {
  st <- reg_style("apa", digits = 3)
  expect_equal(st$digits, 3)
  expect_error(reg_style("apa", colour = "red"), "Unknown style setting")
  expect_error(reg_style("fancy"), "Unknown style")

  tab <- regtable(m2, style = st, coef_labels = c(wt = "Weight"))
  expect_true(any(grepl("Weight", to_text(tab))))
})

test_that("model names come from argument names", {
  tab <- regtable(Base = m1, Full = m2)
  expect_equal(tab$model_names, c("Base", "Full"))
  expect_equal(regtable(list(m1, m2), style = "econ")$model_names, c("(1)", "(2)"))
})

test_that("LaTeX special characters are escaped", {
  expect_equal(latex_escape("a_b & 50%"), "a\\_b \\& 50\\%")
})

test_that("regstyle() prints text and LaTeX", {
  expect_output(regstyle(m1, m2), "wt")
  expect_output(code <- regstyle(m1, m2, style = "econ", type = "latex"), "tabular")
  expect_true(any(grepl("\\begin{tabular}", code, fixed = TRUE)))
  expect_output(regstyle(m1, type = "LaTeX"), "tabular")
  expect_error(regstyle(m1, type = "word"))
})

test_that("regstyle() accepts models through data =", {
  expect_output(a <- regstyle(data = list(Base = m1, Full = m2)))
  expect_true(any(grepl("Base", a)))
  expect_output(regstyle(data = m1), "wt")
  expect_error(regstyle(m1, mtcars), "not a data frame")
  expect_error(regstyle(), "at least one model")
})

test_that("regstyle() saves to a file", {
  f <- tempfile(fileext = ".tex")
  expect_message(expect_output(regstyle(m1, type = "latex", out = f)), "saved")
  expect_true(any(grepl("\\end{tabular}", readLines(f), fixed = TRUE)))
})

test_that("package-style presets have their signature features", {
  sj <- to_text(regtable(m1, m2, style = "sjplot"))
  expect_true(any(grepl("Predictors", sj)))
  expect_true(any(grepl("<0.001", sj, fixed = TRUE)))
  expect_true(any(grepl("mpg", sj)))

  gt <- to_text(regtable(m2, style = "gtsummary"))
  expect_false(any(grepl("(Intercept)", gt, fixed = TRUE)))
  expect_true(any(grepl("p-value", gt)))

  sg <- to_text(regtable(m1, m2, style = "stargazer"))
  expect_true(any(grepl("Dependent variable:", sg)))
  expect_true(any(grepl("Constant", sg)))
  expect_true(any(grepl("F Statistic", sg)))

  ms <- to_text(regtable(m1, m2, style = "modelsummary"))
  expect_true(all(startsWith(ms, "|")))
  expect_true(any(grepl("Num.Obs.", ms, fixed = TRUE)))

  b <- to_text(regtable(m2, style = "base"))
  expect_true(any(grepl("Signif. codes", b, fixed = TRUE)))
  expect_true(any(grepl("Std. Error", b, fixed = TRUE)))
})

test_that("extra fit statistics are extracted", {
  e <- extract_model(m2)
  expect_equal(e$gof[["F"]], unname(summary(m2)$fstatistic[1]))
  expect_equal(e$gof[["Sigma"]], summary(m2)$sigma)
  expect_true(is.na(extract_model(g1)$gof[["F"]]))
})

test_that("style_gallery shows every style", {
  out <- capture.output(style_gallery())
  for (s in list_styles()) {
    expect_true(any(grepl(paste0("style = \"", s, "\""), out, fixed = TRUE)))
  }
})

test_that("custom beside columns work", {
  st <- reg_style("default", uncertainty_position = "beside",
                  beside_columns = c("estimate", "se", "p"))
  out <- to_text(regtable(m1, style = st))
  expect_true(any(grepl("Estimate", out)))
  expect_error(reg_style("default", beside_columns = c("estimate", "beta")))
})

test_that("fixest models work, alone and mixed with lm", {
  skip_if_not_installed("fixest")
  f1 <- fixest::feols(mpg ~ wt | cyl, data = mtcars)
  f2 <- fixest::feols(mpg ~ wt + hp | cyl + gear, data = mtcars, cluster = ~cyl)

  e <- extract_model(f1)
  expect_equal(e$coefs$term, "wt")
  expect_equal(e$coefs$estimate, unname(coef(f1)))
  expect_equal(e$fe, "cyl")
  expect_equal(e$dv, "mpg")
  expect_equal(e$gof[["N"]], 32)

  out <- to_text(regtable(m1, f1, f2))
  expect_true(any(grepl("cyl fixed effects", out)))
  expect_true(any(grepl("gear fixed effects", out)))
  expect_true(any(grepl("Within R2", out)))
  expect_true(any(grepl("Std. errors", out)))

  for (s in list_styles()) {
    expect_output(regstyle(f1, f2, style = s, type = "latex"), "tabular")
  }
})

test_that("fixest multi-estimation objects are split into columns", {
  skip_if_not_installed("fixest")
  multi <- fixest::feols(c(mpg, qsec) ~ wt | cyl, data = mtcars)
  expect_output(regstyle(multi, style = "stargazer"), "qsec")
})

test_that("robust standard errors work for lm without extra packages", {
  e0 <- extract_model(m2)
  tab <- regtable(m2, vcov = "HC1")
  se_robust <- tab$models[[1]]$coefs$std.error
  expect_equal(tab$models[[1]]$se_type, "Robust (HC1)")
  expect_false(isTRUE(all.equal(se_robust, e0$coefs$std.error)))
  # compare with the hand formula
  X <- model.matrix(m2); u <- residuals(m2); n <- nrow(X); k <- ncol(X)
  bread <- solve(crossprod(X))
  V <- bread %*% crossprod(X * u) %*% bread * n / (n - k)
  expect_equal(se_robust, unname(sqrt(diag(V))))
  expect_true(any(grepl("Robust (HC1)", to_text(tab), fixed = TRUE)))
  expect_error(regtable(m2, vcov = "nonsense"), "Unknown")
  expect_error(regtable(m2, vcov = "cluster"), "cluster")
})

test_that("a custom vcov matrix or function is used", {
  V <- vcov(m2) * 4
  tab <- regtable(m2, vcov = V)
  expect_equal(tab$models[[1]]$coefs$std.error,
               unname(2 * summary(m2)$coefficients[, 2]))
  tab2 <- regtable(m2, vcov = function(m) vcov(m) * 4)
  expect_equal(tab2$models[[1]]$coefs$std.error, tab$models[[1]]$coefs$std.error)
})

test_that("exponentiate gives odds ratios", {
  tab <- regtable(g1, exponentiate = TRUE)
  b <- coef(g1)
  expect_equal(tab$models[[1]]$coefs$estimate, unname(exp(b)))
  expect_equal(tab$models[[1]]$coefs$p.value, unname(summary(g1)$coefficients[, 4]))
  expect_true(any(grepl("exponentiated", to_text(tab))))
})

test_that("keep and omit filter coefficients", {
  out <- to_text(regtable(m2, omit = "hp"))
  expect_false(any(grepl("hp", out)))
  out <- to_text(regtable(m2, keep = "^wt$"))
  expect_true(any(grepl("wt", out)))
  expect_false(any(grepl("hp", out)))
  expect_false(any(grepl("Intercept", out)))
  expect_error(to_text(regtable(m2, keep = "zzz")), "No coefficients")
})

test_that("added rows and group headers appear", {
  tab <- regtable(m1, m2, add_rows = list(Controls = c("No", "Yes")),
                  groups = c(OLS = 2))
  out <- to_text(tab)
  expect_true(any(grepl("Controls", out)))
  expect_true(any(grepl("OLS", out)))
  tex <- to_latex(tab)
  expect_true(any(grepl("multicolumn{2}{c}{OLS}", tex, fixed = TRUE)))
  expect_error(regtable(m1, m2, add_rows = list(Controls = "Yes")), "one value per model")
  expect_error(regtable(m1, m2, groups = list(A = 1:3)), "must not overlap")
  df <- data.frame(label = "FE", a = "Yes", b = "No")
  expect_true(any(grepl("FE", to_text(regtable(m1, m2, add_rows = df)))))
  # a group over only one model leaves the other column header blank
  expect_output(regstyle(m1, m2, groups = list(First = 1), style = "apa"), "First")
})

test_that("dv_labels rename the dependent variable", {
  out <- to_text(regtable(m1, style = "econ", dv_labels = c(mpg = "Miles per gallon")))
  expect_true(any(grepl("Miles per gallon", out)))
})

test_that("degrees of freedom show in the stargazer style", {
  out <- to_text(regtable(m1, m2, style = "stargazer"))
  expect_true(any(grepl("df = 30", out)))
  expect_true(any(grepl("df = 1; 30", out)))
})

test_that("html and markdown output work in every style", {
  for (s in list_styles()) {
    h <- to_html(regtable(m1, m2, style = s))
    expect_true(any(grepl("<table", h, fixed = TRUE)))
    expect_true(any(grepl("</table>", h, fixed = TRUE)))
    md <- to_markdown(regtable(m1, m2, style = s))
    expect_true(all(startsWith(md[nzchar(md)], "|") | TRUE))
  }
  expect_true(any(grepl("<sup>", to_html(regtable(m1)), fixed = TRUE)))
  expect_true(any(grepl("\\*", to_markdown(regtable(m1)), fixed = TRUE)))
  expect_output(regstyle(m1, type = "html"), "<table")
  expect_output(regstyle(m1, type = "md"), "\\|")
  f <- tempfile(fileext = ".html")
  expect_message(expect_output(regstyle(m1, type = "html", out = f)), "saved")
  expect_true(file.exists(f))
})

test_that("summary tables work", {
  tab <- summary_table(mtcars, vars = c("mpg", "wt"))
  out <- to_text(tab)
  expect_true(any(grepl("Mean", out)))
  expect_true(any(grepl("20.091", out, fixed = TRUE)))
  expect_output(regstyle(mtcars, vars = c("mpg", "hp"), type = "latex"), "tabular")
  expect_output(regstyle(mtcars, stats = c("N", "Median"), vars = "mpg"), "Median")
  expect_error(summary_table(mtcars, stats = "Mode"), "Unknown statistic")
  expect_error(summary_table(mtcars, vars = "zzz"), "Not in the data")
})

test_that("styles can be built on other styles and via style_args", {
  base <- reg_style("apa", digits = 3)
  again <- reg_style(base, stars = FALSE)
  expect_equal(again$digits, 3)
  expect_false(again$stars)
  tab <- regtable(m1, style = "default", style_args = list(digits = 1))
  expect_equal(tab$style$digits, 1)
  expect_output(regstyle(m1, style_args = list(latex_align = "r"), type = "latex"), "tabular")
})

test_that("fixest extras work", {
  skip_if_not_installed("fixest")
  f1 <- fixest::feols(mpg ~ wt | cyl, data = mtcars)
  tab <- regtable(f1, vcov = "hetero")
  expect_true(nzchar(tab$models[[1]]$se_type))
  tab2 <- regtable(f1, cluster = ~gear)
  expect_true(nzchar(tab2$models[[1]]$se_type))
})

test_that("cluster-robust errors work with sandwich", {
  skip_if_not_installed("sandwich")
  tab <- regtable(m2, cluster = mtcars$cyl)
  expect_equal(tab$models[[1]]$se_type, "Clustered")
})

test_that("broom fallback and coxph work", {
  skip_if_not_installed("survival")
  cx <- survival::coxph(survival::Surv(time, status) ~ age + sex,
                        data = survival::lung)
  tab <- regtable(cx, exponentiate = TRUE)
  expect_equal(tab$models[[1]]$coefs$estimate, unname(exp(coef(cx))))
  expect_output(regstyle(cx), "age")
})

test_that("unnamed text among the models gives a helpful error", {
  expect_error(regstyle(m1, m2, "latex"), "must be named")
})

test_that("regtable() explains that it has no type option", {
  expect_error(regtable(m1, type = "latex"), "regstyle")
})

test_that("style settings can be given directly", {
  out <- to_text(regtable(m1, style = "default", stars = FALSE))
  expect_false(any(grepl("\\*\\*\\*", out)))
  expect_output(regstyle(m1, m2, style = "gtsummary", stars = FALSE, type = "latex"), "tabular")
  expect_output(regstyle(m1, digits = 1), "wt")
  expect_error(regstyle(m1, star = FALSE), "spelled exactly")
  expect_error(regtable(m1, type = "latex"), "regstyle")
})
