## Data Visualization: 16 - Model Diagnostics
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/16/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 16.1 Internal Measures of Model Fit ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year == 2016, employed == 1) %>%
  # keep workers with no missing data on the model variables
  filter(complete.cases(wages, age, woman, degree, married, parent, region4)) %>%
  mutate(woman = as_factor(woman), degree = as_factor(degree), married = as_factor(married),
         parent = as_factor(parent), region4 = as_factor(region4)) %>%
  droplevels()

summary(select(gss, wages, age, woman, degree, married, parent, region4))

# Polynomial Model
wage_model <- lm(wages ~ poly(age, 2, raw = TRUE) + woman + degree + married + parent +
                   region4, data = gss)
summary(wage_model)

# Save the residuals and fitted values
fit <- gss %>%
  mutate(resid = residuals(wage_model), fitted = fitted(wage_model))

# 16.1.a - distribution of residuals
ggplot(fit, aes(x = resid)) +
  geom_histogram(aes(y = after_stat(count / sum(count) * 100)), binwidth = 2.5,
                 fill = NA, color = "black") +
  labs(x = "Residuals", y = "Percent",
       title = "[16.1.a] Distribution of residuals from linear model for wages")

# 16.1.b - compare distribution to the normal distribution (same mean and SD)
ggplot(fit, aes(x = resid)) +
  geom_density(aes(color = "Residuals"), key_glyph = "path") +
  stat_function(aes(color = "Normal"), fun = dnorm,
                args = list(mean = mean(fit$resid), sd = sd(fit$resid))) +
  scale_color_manual(values = c("Residuals" = "red3", "Normal" = "skyblue"),
                     breaks = c("Residuals", "Normal")) +
  labs(x = "Residuals", y = "Density", color = "",
       title = "[16.1.b] Distribution of residuals compared to normal distribution")

# 16.1.c - quantile-normal plot
ggplot(fit, aes(sample = resid)) +
  stat_qq(color = "red3", size = .8) +
  stat_qq_line(color = "darkgreen") +
  labs(x = "Inverse Normal", y = "Residuals",
       title = "[16.1.c] Quantile-normal plot of residuals")

# 16.1.d - residual vs fitted values plot
ggplot(fit, aes(x = fitted, y = resid)) +
  geom_point(size = .7, color = "red3") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = seq(0, 35, 5)) +
  scale_y_continuous(breaks = seq(-20, 60, 20)) +
  labs(x = "Fitted values", y = "Residuals",
       title = "[16.1.d] Residual vs Fitted Values Plot - Effect of Age on Wages",
       subtitle = "Age and Age^2 in Model")

# 16.1.e - show the age of each worker instead of a marker
ggplot(fit, aes(x = fitted, y = resid, label = age)) +
  geom_text(size = 2) +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = seq(0, 35, 5)) +
  scale_y_continuous(breaks = seq(-20, 60, 20)) +
  labs(x = "Fitted values", y = "Residuals",
       title = "[16.1.e] Residual vs Fitted Values Plot - Effect of Age on Wages",
       subtitle = "Age and Age^2 in Model", caption = "Markers show age of worker")

# 16.1.f - Only show large outliers to make plot easier to read
fit %>%
  filter(resid > 10 | resid < -10) %>%
  ggplot(aes(x = fitted, y = resid, label = age)) +
  geom_text(size = 2.5) +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = seq(0, 35, 5)) +
  scale_y_continuous(breaks = seq(-20, 60, 20)) +
  labs(x = "Fitted values", y = "Residuals",
       title = "[16.1.f] Residual vs Fitted Values Plot - Effect of Age on Wages",
       subtitle = "Age and Age^2 in Model",
       caption = "Markers show age of worker; only observations with residuals > |10| included")


#### 16.2 Examining Influence ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year == 2016, employed == 1) %>%
  # keep workers with no missing data on the model variables
  filter(complete.cases(wages, age, woman, degree, married, parent, region4)) %>%
  mutate(woman = as_factor(woman), degree = as_factor(degree), married = as_factor(married),
         parent = as_factor(parent), region4 = as_factor(region4)) %>%
  droplevels()

# Polynomial Model
wage_model <- lm(wages ~ poly(age, 2, raw = TRUE) + woman + degree + married + parent +
                   region4, data = gss)

gss <- gss %>%
  mutate(yhat      = fitted(wage_model),           # predicted value
         residstd  = rstandard(wage_model),        # standardized residual
         influence = cooks.distance(wage_model))   # influence stat

# 16.2.a
ggplot(gss, aes(x = age, y = residstd)) +
  geom_point(position = position_jitter(width = 1, height = 0), color = "red3") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  scale_y_continuous(breaks = -5:5, limits = c(-5, 5)) +
  labs(x = "Age", y = "Standardized residuals",
       title = "[16.2.a] Model Diagnostics: Predicting Wages",
       subtitle = "Standardized Residuals Over the Range of Age")

# 16.2.b - Scale marker size by influence statistic (hollow markers)
ggplot(gss, aes(x = age, y = residstd, size = influence)) +
  geom_point(position = position_jitter(width = 1, height = 0), shape = 1, color = "red3") +
  geom_hline(yintercept = 0) +
  scale_size(range = c(.5, 10), guide = "none") +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  scale_y_continuous(breaks = -5:5, limits = c(-5, 5)) +
  labs(x = "Age", y = "Standardized residuals",
       title = "[16.2.b] Model Diagnostics: Predicting Wages",
       subtitle = "Standardized Residuals: Sized by Influence of Observation")

# 16.2.c
ggplot(gss, aes(x = yhat, y = residstd, size = influence)) +
  geom_point(shape = 1, color = "red3") +
  geom_hline(yintercept = 0) +
  scale_size(range = c(.5, 10), guide = "none") +
  scale_x_continuous(breaks = seq(0, 35, 5)) +
  scale_y_continuous(breaks = -5:5, limits = c(-5, 5)) +
  labs(x = "Fitted Values (Predictions)", y = "Standardized residuals",
       title = "[16.2.c] Model Diagnostics: Residual vs Fitted Values Plot",
       subtitle = "Standardized Residuals: Sized by Influence of Observation")

# 16.2.d - Plot the value of a variable (age) inside the marker for large residuals
ggplot(gss, aes(x = yhat, y = residstd)) +
  geom_point(aes(size = influence), shape = 1, color = "red3") +
  geom_text(data = filter(gss, abs(residstd) > 4), aes(label = age), size = 2.5) +
  geom_hline(yintercept = 0) +
  scale_size(range = c(.5, 10), guide = "none") +
  scale_x_continuous(breaks = seq(0, 35, 5)) +
  scale_y_continuous(breaks = -5:5, limits = c(-5, 5)) +
  labs(x = "Fitted Values (Predictions)", y = "Standardized residuals",
       title = "[16.2.d] Model Diagnostics: Residual vs Fitted Values Plot",
       subtitle = "Standardized Residuals: Sized by Influence of Observation",
       caption = "Observed age of large standardized residuals (>4) shown inside marker")
