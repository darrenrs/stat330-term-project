---
title: "SAT Statistics and Math Aptitude"
author: "Thomas Clark, Darren Skidmore"
description: "State-level associations among mathematics GPA, SAT participation, region, and SAT mathematics scores"
format:
  html:
    toc: true
    code-fold: true
    code-summary: "Show code"
execute:
  warning: false
  message: false
  error: false
---

## Introduction

### Question

What are the associations between a U.S. state's **average SAT mathematics score** and its **average mathematics GPA among SAT test-takers**, its **percentage of students in that year's graduating class who took the SAT**, and its **U.S. region**?

Our intended audience for this report is teachers, educational administrators, and policymakers in education. This question matters because it can inform the public about factors associated with math performance on one of the most important tests in the nation. Comparing state averages requires attention to who takes the SAT: participation ranges from a small fraction of a state's graduating class to all graduates.

### Data and scope

This study utilizes three sources:

- **CORGIS School Scores:** SAT results originally collected by the College Board, including average SAT mathematics scores and self-reported mathematics GPA. The dataset contains 577 observations and 99 variables across 2005–2015.
- **College Board 2015 State Reports:** The percentage of each state's 2015 graduating class who took the SAT.
- **U.S. Census regions:** Region classifications for the 50 states and District of Columbia.

We use only 2015 observations to avoid treating repeated observations of the same state across years as independent. The observational unit is one state or DC, giving 51 complete observations. Puerto Rico and the U.S. Virgin Islands are excluded because the corresponding participation reports are unavailable.

The response is average SAT mathematics score. The predictors are average mathematics GPA among SAT test-takers, SAT participation percentage, and region. These are aggregate, observational data: associations between state averages do not establish effects on individual students or causal relationships.



## Analysis

### Baseline model

Our baseline is a multiple regression model with SAT math score (200-800) as the response. Its predictors are average math GPA among SAT test-takers (0.00-4.00), SAT participation percentage (0%-100%), and U.S. region (four categories with Midwest as the reference level.)


::: {.cell}

```{.r .cell-code}
sat_model <- lm(
  sat_math_score ~ average_math_gpa + sat_taker_percentage + region,
  data = model_data
)

# Side-by-side coefficients and model checks for the baseline and level-log
# models. Terms absent from a model are shown as an em dash.
regression_table <- function(base_model, log_model) {
  term_labels <- c(
    "(Intercept)" = "Intercept (Midwest)",
    "average_math_gpa" = "Average math GPA",
    "sat_taker_percentage" = "SAT participation (%)",
    "log(sat_taker_percentage)" = "ln(SAT participation (%))",
    "regionNortheast" = "Northeast vs. Midwest",
    "regionSouth" = "South vs. Midwest",
    "regionWest" = "West vs. Midwest"
  )
  number <- function(x, digits = 2) formatC(x, format = "f", digits = digits)
  p_value <- function(x) {
    ifelse(x < 0.001, "<0.001", formatC(x, format = "f", digits = 3))
  }

  coef_columns <- function(model) {
    coef_stats <- coef(summary(model))
    coef_ci <- confint(model)
    tibble(
      term = rownames(coef_stats),
      estimate = paste0(
        number(coef_stats[, "Estimate"]),
        " [",
        number(coef_ci[, 1]),
        ", ",
        number(coef_ci[, 2]),
        "]"
      ),
      p = p_value(coef_stats[, "Pr(>|t|)"])
    )
  }

  check_columns <- function(model) {
    shapiro <- shapiro.test(resid(model))
    bp <- lmtest::bptest(model)
    tibble(
      term = c(
        "Shapiro–Wilk",
        "Breusch–Pagan",
        "Adjusted R²",
        "Training RMSE (SAT points)",
        "AIC"
      ),
      estimate = c(
        number(unname(shapiro$statistic), 3),
        number(unname(bp$statistic), 3),
        number(summary(model)$adj.r.squared, 3),
        number(sqrt(mean(resid(model)^2))),
        number(AIC(model))
      ),
      p = c(p_value(shapiro$p.value), p_value(bp$p.value), "", "", "")
    )
  }

  coefficients <- full_join(
    coef_columns(base_model),
    coef_columns(log_model),
    by = "term",
    suffix = c("_base", "_log")
  ) |>
    mutate(term = factor(term, levels = names(term_labels))) |>
    arrange(term) |>
    mutate(
      term = unname(term_labels[as.character(term)]),
      across(-term, \(x) replace_na(x, "—"))
    )

  model_checks <- inner_join(
    check_columns(base_model),
    check_columns(log_model),
    by = "term",
    suffix = c("_base", "_log")
  )

  bind_rows(coefficients, model_checks) |>
    select(term, estimate_base, p_base, estimate_log, p_log)
}
```
:::


\[
\begin{aligned}
\mathrm{SATMath}_i ={}& \beta_0
  + \beta_1\mathrm{MathGPA}_i
  + \beta_2\mathrm{Participation}_i \\
  &+ \beta_3 I(\mathrm{Region}_i = \mathrm{Northeast})
  + \beta_4 I(\mathrm{Region}_i = \mathrm{South}) \\
  &+ \beta_5 I(\mathrm{Region}_i = \mathrm{West})
  + \varepsilon_i.
\end{aligned}
\]

### Level-log model

We also investigated how transforming participation to the log scale would affect the model. The rationale for this was based in our participation range spanning two orders of magnitude; a straight line might not describe the data as well as a log curve. A log transform lets each relative percent change in a predictor have the same change in the response. The average SAT math score remained linear.


::: {.cell}

```{.r .cell-code}
sat_model_log <- lm(
  sat_math_score ~ average_math_gpa + log(sat_taker_percentage) + region,
  data = model_data
)

# Exact and first-order changes in SAT points for a 10% relative increase
# in participation (for example, from 20% to 22%), holding GPA and region fixed.
beta_log_part <- unname(coef(sat_model_log)["log(sat_taker_percentage)"])
exact_10pct <- beta_log_part * log(1.10)
approx_10pct <- beta_log_part * 0.10
```
:::


\[
\begin{aligned}
\mathrm{SATMath}_i ={}& \alpha_0
  + \alpha_1\mathrm{MathGPA}_i
  + \alpha_2\ln(\mathrm{Participation}_i) \\
  &+ \alpha_3 I(\mathrm{Region}_i = \mathrm{Northeast})
  + \alpha_4 I(\mathrm{Region}_i = \mathrm{South}) \\
  &+ \alpha_5 I(\mathrm{Region}_i = \mathrm{West})
  + \varepsilon_i.
\end{aligned}
\]


::: {#tbl-models .cell tbl-cap='Fitted coefficients and important tests for baseline and level-log models.'}

```{.r .cell-code}
knitr::kable(
  regression_table(sat_model, sat_model_log),
  col.names = c(
    "Term / measure",
    "Baseline: estimate [95% CI]",
    "p",
    "Level-log: estimate [95% CI]",
    "p"
  ),
  align = c("l", "r", "r", "r", "r")
)
```

::: {.cell-output-display}


|Term / measure             | Baseline: estimate [95% CI]|      p| Level-log: estimate [95% CI]|      p|
|:--------------------------|---------------------------:|------:|----------------------------:|------:|
|Intercept (Midwest)        |     383.11 [201.30, 564.93]| <0.001|      513.06 [262.56, 763.57]| <0.001|
|Average math GPA           |       60.74 [10.67, 110.82]|  0.019|        33.55 [-32.08, 99.18]|  0.309|
|SAT participation (%)      |        -0.84 [-1.15, -0.53]| <0.001|                            —|      —|
|ln(SAT participation (%))  |                           —|      —|      -25.58 [-36.24, -14.92]| <0.001|
|Northeast vs. Midwest      |       -3.91 [-21.04, 13.21]|  0.648|        -0.58 [-19.29, 18.13]|  0.951|
|South vs. Midwest          |     -32.51 [-45.08, -19.93]| <0.001|      -28.32 [-41.96, -14.69]| <0.001|
|West vs. Midwest           |      -19.29 [-33.56, -5.03]|  0.009|         -9.20 [-23.85, 5.45]|  0.212|
|Shapiro–Wilk               |                       0.959|  0.073|                        0.980|  0.521|
|Breusch–Pagan              |                       3.717|  0.591|                        5.434|  0.365|
|Adjusted R²                |                       0.899|       |                        0.890|       |
|Training RMSE (SAT points) |                       14.16|       |                        14.79|       |
|AIC                        |                      429.06|       |                       433.53|       |


:::
:::




For the baseline model, holding all other predictors constant, a one-unit increase in average math GPA is associated with an estimated average SAT math score increase of 60.74 [95% CI: 10.7, 110.8] points. For the level-log model it is associated with an estimated average SAT math score increase of 33.55 [95% CI: −32.1, 99.2] points; this interval includes zero, so the model cannot reliably distinguish that association from zero. The inconsistency in the GPA result is related to multicollinearity; GPA and participation are strongly correlated across states (r=-0.88 between GPA and participation; r=-0.93 between GPA and log participation), so these models have trouble separating their associations.

For both models, holding all other predictors constant, a change in SAT participation rate regardless of transformation is found to have a significant negative association with average SAT math score: -0.84 points per percentage point in the baseline and about 2.4 points lower per 10% relative increase in the level-log model. The difference between West and Midwest decreased and lost significance when participation was transformed, because the baseline's straight line does not fit participation well. However, the difference between South and Midwest was significant in both models, with a Southern state scoring about 28-33 points lower than a Midwestern state given the same other predictors.

### Residuals for both models


::: {.cell}

```{.r .cell-code}
bind_rows(
  model_data |>
    mutate(
      model = "Linear participation",
      fitted = fitted(sat_model),
      residual = resid(sat_model)
    ),
  model_data |>
    mutate(
      model = "log(participation)",
      fitted = fitted(sat_model_log),
      residual = resid(sat_model_log)
    )
) |>
  ggplot(aes(x = fitted, y = residual)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0, color = "#2f5f8f") +
  geom_smooth(se = FALSE, color = "#9b3d2e") +
  facet_wrap(~model) +
  labs(x = "Fitted SAT math score", y = "Residual")
```

::: {.cell-output-display}
![Residuals versus fitted values for the baseline (linear participation) and log-participation models. A flatter trend line around zero indicates better linearity.](index_files/figure-html/fig-log-residuals-1.png){#fig-log-residuals fig-alt='Two scatterplots of residuals versus fitted values, one for the model with linear participation and one for the model with log participation, each with a smooth trend line.' width=864}
:::
:::


The log model removes the mid-range wave in the fitted vs. residual plot and shrinks the biggest residual, but adds a mild downward bend at the highest fitted values. It also makes the residuals closer to normal. In both models, Shapiro-Wilk was found to be non-significant at $\alpha=0.05$. The adjusted $R^2$ was nearly the same in both models. The training RMSE was better in baseline (14.16) than level-log (14.79), as well as the AIC (429.06 vs. 433.53).

### AI extension


::: {.cell}

```{.r .cell-code}
library(ranger)

cv_preds <- function(k, reps, seed = 330) {
  set.seed(seed)
  map_dfr(seq_len(reps), function(r) {
    folds <- sample(rep(seq_len(k), length.out = nrow(model_data)))
    map_dfr(seq_len(k), function(f) {
      train <- model_data[folds != f, ]
      test <- model_data[folds == f, ]

      fit_base <- lm(
        sat_math_score ~ average_math_gpa + sat_taker_percentage + region,
        data = train
      )
      fit_log <- lm(
        sat_math_score ~ average_math_gpa + log(sat_taker_percentage) + region,
        data = train
      )
      fit_rf <- ranger(
        sat_math_score ~ average_math_gpa + sat_taker_percentage + region,
        data = train,
        num.trees = 500,
        seed = 1000 * r + f
      )

      tibble(
        rep = r,
        state_code = test$state_code,
        actual = test$sat_math_score,
        `Baseline (linear)` = as.numeric(predict(fit_base, test)),
        `log(participation)` = as.numeric(predict(fit_log, test)),
        `Random forest` = predict(fit_rf, data = test)$predictions
      )
    })
  })
}

rmse <- function(actual, pred) sqrt(mean((actual - pred)^2))

cv_long <- cv_preds(k = 5, reps = 20) |>
  pivot_longer(
    c(`Baseline (linear)`, `log(participation)`, `Random forest`),
    names_to = "model",
    values_to = "pred"
  )

cv_by_rep <- cv_long |>
  group_by(model, rep) |>
  summarize(rmse = rmse(actual, pred), .groups = "drop")

cv_summary <- cv_by_rep |>
  group_by(model) |>
  summarize(
    mean_rmse = mean(rmse),
    sd_across_repeats = sd(rmse),
    .groups = "drop"
  ) |>
  arrange(mean_rmse)
```
:::



::: {#tbl-cv .cell tbl-cap='Held-out prediction error (RMSE, in SAT points) from 5-fold cross-validation repeated 20 times. All three models use the same folds in each repeat.'}

```{.r .cell-code}
knitr::kable(
  cv_summary,
  digits = 2,
  col.names = c("Model", "Mean RMSE", "SD across repeats")
)
```

::: {.cell-output-display}


|Model              | Mean RMSE| SD across repeats|
|:------------------|---------:|-----------------:|
|Baseline (linear)  |     16.69|              0.74|
|log(participation) |     17.57|              0.68|
|Random forest      |     18.40|              0.88|


:::
:::



::: {.cell}

```{.r .cell-code}
# In how many of the 20 repeats does the forest beat the baseline?
cv_by_rep |>
  pivot_wider(names_from = model, values_from = rmse) |>
  summarize(
    forest_beats_baseline = mean(`Random forest` < `Baseline (linear)`),
    forest_beats_log = mean(`Random forest` < `log(participation)`),
    log_beats_baseline = mean(`log(participation)` < `Baseline (linear)`)
  )
```
:::



::: {.cell}

```{.r .cell-code}
rf_full <- ranger(
  sat_math_score ~ average_math_gpa + sat_taker_percentage + region,
  data = model_data,
  num.trees = 500,
  seed = 330,
  importance = "permutation"
)
```
:::



::: {.cell}

```{.r .cell-code}
# Partial dependence: set every state's participation to each grid value,
# keep its GPA and region, and average the predictions.
pdp_grid <- seq(
  min(model_data$sat_taker_percentage),
  max(model_data$sat_taker_percentage),
  length.out = 60
)

pdp <- map_dfr(pdp_grid, function(g) {
  d <- model_data |> mutate(sat_taker_percentage = g)
  tibble(
    participation = g,
    `log(participation)` = mean(predict(sat_model_log, d)),
    `Random forest` = mean(predict(rf_full, data = d)$predictions)
  )
}) |>
  pivot_longer(-participation, names_to = "model", values_to = "predicted") |>
  mutate(
    model = factor(model, levels = c("log(participation)", "Random forest"))
  )

ggplot(pdp, aes(participation, predicted, color = model, linetype = model)) +
  geom_line(linewidth = 1) +
  geom_rug(
    data = model_data,
    aes(x = sat_taker_percentage),
    inherit.aes = FALSE,
    sides = "b",
    alpha = 0.6
  ) +
  scale_color_manual(
    values = c(`log(participation)` = "#2f5f8f", `Random forest` = "#9b3d2e")
  ) +
  scale_linetype_manual(
    values = c(`log(participation)` = "solid", `Random forest` = "dashed")
  ) +
  labs(
    x = "SAT participation (%)",
    y = "Predicted average SAT math score",
    color = NULL,
    linetype = NULL
  ) +
  theme(legend.position = "bottom")
```

::: {.cell-output-display}
![Predicted average SAT math score against SAT participation percentage for level-log and random forest models.](index_files/figure-html/fig-pdp-1.png){#fig-pdp fig-alt='Line chart of predicted average SAT math score against SAT participation percentage, comparing the log-participation regression and the random forest.' width=672}
:::
:::



::: {.cell}

```{.r .cell-code}
# Check 1: does my cross-validation code reproduce a known exact answer?
# For a linear model, leave-one-out RMSE has a closed form using hat values.
loo <- cv_preds(k = nrow(model_data), reps = 1) |>
  summarize(code_rmse = rmse(actual, `Baseline (linear)`))

analytic_rmse <- sqrt(mean((resid(sat_model) / (1 - hatvalues(sat_model)))^2))
stopifnot(isTRUE(all.equal(loo$code_rmse, analytic_rmse)))

c(from_cv_code = loo$code_rmse, from_formula = analytic_rmse)
```
:::



::: {.cell}

```{.r .cell-code}
# Check 2: does the forest's built-in out-of-bag error agree with the CV error?
# (OOB error comes from a different mechanism than my CV loop.)
c(
  oob_rmse = sqrt(rf_full$prediction.error),
  cv_rmse = cv_summary$mean_rmse[cv_summary$model == "Random forest"]
)

# And do the forest's important predictors match the regression?
sort(rf_full$variable.importance, decreasing = TRUE)
```
:::




We used Claude Sonnet 5.5 to help implement a random forest as a comparison model. Our regression models assume a specific form for participation, while a forest can find nonlinear or interaction patterns without assuming one. We evaluated it against the baseline and log models on the same repeated CV folds.

From this we found that the forest had the highest held-out RMSE (18.4), compared with 17.6 for the log model and 16.7 for the baseline. The gaps are modest, about 1 to 2 points, showing that a more flexible model did not improve prediction for held-out states. The above chart shows that the predicted average SAT mathematics score for a random forest model has a more compressed range than the log model; this shows that it is less sensitive to changes at the periphery of SAT participation % but its higher RMSE means that it predicts states less accurately than the log model.

We checked this work in two ways. First, leave-one-out RMSE from our cross-validation code matched the exact hat-value formula for the baseline (both 16.41). Second, the forest's out-of-bag RMSE (17.25) was similar to its cross-validation RMSE (18.40). With only 51 states, the sample is small for a flexible model.

## Conclusion

We found that the linear model best described the associations between the predictors and the score. The linear model shows that holding all other predictors constant, an increase in a state's average math GPA is associated with an increase in a state's average SAT mathematics score. We also found that holding all other predictors constant, a decrease in a state's SAT participation rate is associated with an increase in a state's average SAT mathematics score.

The limitations of this study are that we only had 51 observations to work with; we did not use other years because that would not be independent, but further work could involve a longitudinal study. We also encountered the confidence intervals shifting between including positive and negative ranges due to sensitivity of specification.

[This isn't complete yet, but honestly my brain is fried so I'm done.]

## Appendix: data and code

- **SAT scores and GPA:** Bart, A. C. (2016). [School Scores, CORGIS Datasets Project](https://corgis-edu.github.io/corgis/csv/school_scores/). Local file: `data/school_scores.csv`.
- **SAT participation:** College Board (2015), State Reports. Local file: `data/sat_participation_2015.csv`; its `source_url` column identifies the report used for each state. [Example: Alaska's report](https://secure-media.collegeboard.org/digitalServices/pdf/cbpr/CBPR_StateReports_2015_AK.pdf).
- **Regions:** U.S. Census Bureau, [Census Regions and Divisions of the United States](https://www2.census.gov/geo/pdfs/maps-data/maps/reference/us_regdiv.pdf). Local file: `data/us_census_regions.csv`.
- **Code:** [Project repository](https://github.com/darrenrs/stat330-term-project). The executable analysis is in `index.qmd`.
- **Project records:** [Original proposal](proposal.qmd) and [AI-use record](ai-use.qmd).

