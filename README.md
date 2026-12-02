# regstyle

Styled regression tables you can read in the R console and paste into LaTeX.

## Install (from this folder)

```r
install.packages(c("devtools", "testthat"))
devtools::document()   # builds the help pages from the #' comments
devtools::test()       # runs the tests
devtools::install()    # installs it so library(regstyle) works anywhere
```

## Use

One command, like stargazer:

```r
library(regstyle)

m1 <- lm(mpg ~ wt, data = mtcars)
m2 <- lm(mpg ~ wt + hp, data = mtcars)

regstyle(m1, m2)                                  # text table in the console
regstyle(m1, m2, style = "econ", type = "latex")  # LaTeX code
regstyle(data = list(m1, m2), style = "apa")      # models given through data =
regstyle(m1, m2, type = "latex", out = "table1.tex")  # also save to a file

# Rename things
regstyle(Base = m1, Full = m2, style = "apa",
         coef_labels = c(wt = "Weight", hp = "Horsepower"),
         title = "Fuel efficiency")
```

Types: `"text"`, `"latex"`.

## More things you can do

```r
# Robust / clustered standard errors (any model; lm works with no extra packages for HC0-HC3)
regstyle(m1, m2, vcov = "robust")              # same as "HC1", like Stata
regstyle(m1, m2, vcov = "cluster", cluster = mtcars$cyl)   # needs the sandwich package
regstyle(m1, m2, vcov = list("HC1", "classical"))          # different per model

# Odds ratios / rate ratios / hazard ratios
logit <- glm(am ~ wt, data = mtcars, family = binomial)
regstyle(logit, exponentiate = TRUE)

# Choose coefficients (regular expressions)
regstyle(m1, m2, omit = "Intercept")
regstyle(m1, m2, keep = c("^wt$", "^hp$"))

# Extra rows and headers over groups of models
regstyle(m1, m2,
         add_rows = list("Controls" = c("No", "Yes"), "Mean of DV" = c("20.1", "20.1")),
         groups = list("OLS" = 1:2))

# Rename the dependent variable
regstyle(m1, style = "econ", dv_labels = c(mpg = "Miles per gallon"))

# Change a style for one table only
regstyle(m1, m2, style = "apa", style_args = list(digits = 3))

# Other output types: text, latex, html, markdown
regstyle(m1, m2, type = "html", out = "table1.html")   # open in a browser or Word
regstyle(m1, m2, type = "markdown")                    # R Markdown / Quarto (chunk option results = "asis")

# Summary statistics of a data frame (like stargazer's)
regstyle(mtcars, vars = c("mpg", "wt", "hp"))
regstyle(mtcars, stats = c("N", "Mean", "Median", "SD"), style = "stargazer", type = "latex")
```

Model types: `lm()`, `glm()` (incl. `MASS::glm.nb`), fixest models, `coxph()`,
and anything else whose `summary()` has an estimate / std. error / statistic /
p-value matrix. For other model classes install **broom** and regstyle falls
back to `broom::tidy()` and `glance()`.

## fixest models (feols, feglm, fepois)

```r
library(fixest)
f1 <- feols(mpg ~ wt | cyl, data = mtcars)
f2 <- feols(mpg ~ wt + hp | cyl + gear, data = mtcars, cluster = ~cyl)

regstyle(f1, f2, style = "stargazer", type = "latex")
regstyle(m1, f1, f2)    # mix lm() and feols() models in one table
regstyle(feols(c(mpg, qsec) ~ wt | cyl, data = mtcars))  # multiple outcomes
```

The table gets a Yes/No row for each fixed effect, a row with the type of
standard errors (e.g. "Clustered (cyl)"), and within R2. The standard errors
are the ones the model was estimated with; to change them, use e.g.
`summary(f1, vcov = "hetero")` as the model. Turn the extra rows off with
`reg_style(..., show_fe = FALSE, show_se_type = FALSE)`.

## Styles

| `style =` | Looks like |
|-----------|------------|
| `"default"` | SEs in parentheses below estimates, stars at .05/.01/.001 |
| `"apa"` | APA: B and SE side by side, 2 decimals |
| `"econ"` | Economics journals: (1), (2), "Constant" last |
| `"minimal"` | No stars, 95% CIs, only N |
| `"stargazer"` | stargazer |
| `"modelsummary"` | modelsummary (markdown table in the console, no stars) |
| `"texreg"` | texreg's `screenreg()` / `texreg()` |
| `"huxtable"` | huxtable's `huxreg()` |
| `"jtools"` | jtools' `export_summs()` |
| `"sjplot"` | sjPlot's `tab_model()`: Estimates, CI, p side by side |
| `"gtsummary"` | gtsummary's `tbl_regression()`: Beta, 95% CI, p-value |
| `"base"` | the coefficient table from base R's `summary()` |

The package-named styles imitate each package's default look; they are close,
not pixel-perfect copies. To see them all at once:

```r
style_gallery()                  # example models
style_gallery(m1, m2)            # your models
style_gallery(type = "latex")    # LaTeX for every style
```

### Building blocks

`regstyle()` is built on smaller functions you can also use directly:

```r
# Prints a text table in the console
regtable(m1, m2)

# Pick a style: "default", "apa", "econ", "minimal"
regtable(m1, m2, style = "econ")
list_styles()

# Name the columns and relabel coefficients
tab <- regtable(Base = m1, Full = m2, style = "apa",
                coef_labels = c(wt = "Weight", hp = "Horsepower"),
                title = "Fuel efficiency")

# LaTeX code: print it, or write it to a file and \input{} it
to_latex(tab)
to_latex(tab, file = "table1.tex", label = "tab:mpg")

# Plain text version as lines (e.g. to save)
to_text(tab, file = "table1.txt")
```

## Make your own style

Start from a preset and change any setting:

```r
my_style <- reg_style("default",
  digits = 2,
  uncertainty = "ci",          # "se", "ci", "t", "p" or "none"
  star_levels = c("**" = 0.01, "*" = 0.05),
  intercept_label = "Constant",
  gof = c("N", "R2")
)
regtable(m1, m2, style = my_style)
```

Or put several statistics side by side, like sjPlot does:

```r
side <- reg_style("default",
  uncertainty_position = "beside",
  beside_columns = c("estimate", "se", "p"),
  column_labels = c(estimate = "b", p = "p-value")
)
regstyle(m1, m2, style = side)
```

See `?reg_style` for every setting, or print a style (`reg_style("sjplot")`)
to see all its values.

## Where things live

| File | What it does |
|------|--------------|
| `R/extract.R` | Pulls coefficients and fit statistics out of a model |
| `R/styles.R` | The presets and `reg_style()` |
| `R/regstyle.R` | `regstyle()`, the one-command interface |
| `R/regtable.R` | `regtable()`, which builds the table object |
| `R/build.R` | Turns a table into formatted cells (shared by text and LaTeX) |
| `R/text.R` | Console output and `to_text()` |
| `R/latex.R` | `to_latex()` |

To add a new preset, add an entry to `.style_presets` in `R/styles.R`.
To support a new kind of model, write an `extract_model.<class>()` method.
