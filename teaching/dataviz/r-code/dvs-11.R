## Data Visualization: 11 - Presenting Model Results
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/11/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(marginaleffects)    # predictions and marginal effects
library(modelsummary)       # coefficient plots & nice tables
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 11.1 Coefficient Plots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
ah4 <- read_dta("https://tdmize.github.io/data/data/addhealth4.dta") %>%
  zap_missing() %>%
  mutate(subjclass = as.numeric(subjclass),
         woman = as_factor(woman), race3 = as_factor(race3),
         college = as_factor(college), workstat = as_factor(workstat)) %>%
  droplevels()

reg_sc <- lm(subjclass ~ woman + race3 + age + income + college + workstat, data = ah4)
summary(reg_sc)

# 11.1.a
modelplot(reg_sc, coef_omit = "Intercept") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-1, 1, .5)) +
  scale_y_discrete(limits = rev) +       # first predictor at the top
  labs(title = "[11.1.a] Predictors of Subjective Class Standing - Linear Regression",
       caption = "Effects above zero indicate higher subjective class standing")

# Separate models for men and women
reg_men <- lm(subjclass ~ race3 + age + income + college + workstat,
              data = filter(ah4, woman == "Man"))
reg_wom <- lm(subjclass ~ race3 + age + income + college + workstat,
              data = filter(ah4, woman == "Woman"))

# draw = FALSE saves the estimates as data for ggplot( )
mp_gender <- modelplot(list("Men" = reg_men, "Women" = reg_wom),
                       coef_omit = "Intercept", draw = FALSE)

# 11.1.b
ggplot(mp_gender, aes(x = estimate, y = term, color = model)) +
  geom_linerange(aes(xmin = conf.low, xmax = conf.high, group = model), color = "gray70",
                 position = position_dodge(width = .5)) +
  geom_point(size = 2.5, position = position_dodge(width = .5)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-1, 1, .5)) +
  scale_y_discrete(limits = rev) +
  guides(color = guide_legend(reverse = TRUE)) +   # legend order matches the plot
  labs(x = "Coefficient estimates and 95% confidence intervals", y = "", color = "",
       title = "[11.1.b] Predictors of Subjective Class Standing - Linear Regression",
       subtitle = "Separate Models for Men and Women",
       caption = "Effects above zero indicate higher subjective class standing")

# 11.1.d - Smoothed CIs: overlay faint confidence intervals from 50% to 99%,
#   so the color is darkest near the estimate and fades out toward the 99% limits
smooth_cis <- mp_gender %>%
  cross_join(data.frame(level = seq(.50, .99, .01))) %>%
  mutate(low  = estimate - qnorm(.5 + level / 2) * std.error,
         high = estimate + qnorm(.5 + level / 2) * std.error)

ggplot(mp_gender, aes(x = estimate, y = term, color = model)) +
  geom_linerange(data = smooth_cis, aes(xmin = low, xmax = high), linewidth = 4,
                 alpha = .04, position = position_dodge(width = .5)) +
  geom_point(size = 2.5, position = position_dodge(width = .5)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-1, 1, .5)) +
  scale_y_discrete(limits = rev) +
  guides(color = guide_legend(reverse = TRUE)) +   # legend order matches the plot
  labs(x = "Coefficient estimates and 50% to 99% confidence intervals", y = "", color = "",
       title = "[11.1.d] Predictors of Subjective Class Standing - Linear Regression",
       subtitle = "Separate Models for Men and Women",
       caption = "Effects above zero indicate higher subjective class standing")

gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(!is.na(wages), !is.na(edyrs))

# Mean and SD of wages and years of education
gss %>%
  summarise(across(c(wages, edyrs), list(mean = mean, sd = sd)))

wage_edyrs <- lm(wages ~ edyrs, data = gss)
summary(wage_edyrs)

b    <- coef(wage_edyrs)["edyrs"]
sd_x <- sd(gss$edyrs)
sd_y <- sd(gss$wages)

b * sd_x            # x-standardized coef
b / sd_y            # y-standardized coef
(b * sd_x) / sd_y   # xy (fully) standardized coef

# All three standardized coefficients in one table (like listcoef, std)
data.frame(b = b, bStdX = b * sd_x, bStdY = b / sd_y, bStdXY = b * sd_x / sd_y,
           SDofX = sd_x)

# scale( ) standardizes; as.numeric( ) keeps the result a simple variable
ah4 <- ah4 %>%
  mutate(ageSD = as.numeric(scale(age)),
         incomeSD = as.numeric(scale(income)))

reg_scSD <- lm(subjclass ~ woman + race3 + ageSD + incomeSD + college + workstat,
               data = ah4)

# 11.1.e
modelplot(reg_scSD, coef_omit = "Intercept") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-1, 1, .5)) +
  scale_y_discrete(limits = rev) +
  labs(title = "[11.1.e] Predictors of Subjective Class Standing - Linear Regression",
       subtitle = "x-standardized coefficients for continuous IVs",
       caption = "Effects above zero indicate higher subjective class standing")

# Standardize the continuous IVs inside the model formula
reg_scale <- lm(subjclass ~ woman + race3 + scale(age) + scale(income) + college + workstat,
                data = ah4)

# 11.1.f
modelplot(reg_scale, coef_omit = "Intercept") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-1, 1, .5)) +
  scale_y_discrete(limits = rev) +
  labs(title = "[11.1.f] Predictors of Subjective Class Standing - Linear Regression",
       subtitle = "x-standardized coefficients for continuous IVs",
       caption = "Effects above zero indicate higher subjective class standing")

# Standardize y (and the continuous IVs) inside the model formula
reg_ystd <- lm(scale(subjclass) ~ woman + race3 + scale(age) + scale(income) +
                 college + workstat, data = ah4)

# 11.1.g
modelplot(reg_ystd, coef_omit = "Intercept") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-1, 1, .5)) +
  scale_y_discrete(limits = rev) +
  labs(title = "[11.1.g] Predictors of Subjective Class Standing - Linear Regression",
       subtitle = "y-standardized coefficients",
       caption = "Effects above zero indicate higher subjective class standing")

pew <- read_dta("https://tdmize.github.io/data/data/pew16.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), religB = as_factor(religB),
         educ = relevel(as_factor(educ), ref = "Bachelors Degree"),   # like ib4.educ
         region = relevel(as_factor(region), ref = "South")) %>%      # like ib3.region
  droplevels()

logit_trump <- glm(trump ~ woman + age + educ + religB + income + region,
                   family = binomial, data = pew)

# Average marginal effects (AMEs) for all predictors
ames <- avg_slopes(logit_trump)
ames

# Nominal predictors in the model: name each estimate by its variable and contrast
ames$term <- paste(ames$term, ames$contrast)

# 11.2.a - Traditional CIs
ggplot(ames, aes(x = estimate, y = term)) +
  geom_linerange(aes(xmin = conf.low, xmax = conf.high), color = "gray70") +
  geom_point(size = 2.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-.4, .4, .1)) +
  scale_y_discrete(limits = rev) +
  labs(x = "Average marginal effect", y = "",
       title = "[11.2.a] Binary Logit: Average Marginal Effects of Support for Trump vs Clinton",
       caption = "Effects above zero indicate more support for Trump")

# 11.2.b - Traditional CIs but with "caps" at each end
ggplot(ames, aes(x = estimate, y = term)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = .3, color = "gray70") +
  geom_point(size = 2.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-.4, .4, .1)) +
  scale_y_discrete(limits = rev) +
  labs(x = "Average marginal effect", y = "",
       title = "[11.2.b] Binary Logit: Average Marginal Effects of Support for Trump vs Clinton",
       caption = "Effects above zero indicate more support for Trump")

# 11.2.c - Confidence intervals with multiple levels (99.9 99 95)
#   z values for each level: 99.9% = 3.29, 99% = 2.58, 95% = 1.96
ggplot(ames, aes(x = estimate, y = term)) +
  geom_linerange(aes(xmin = estimate - 3.29 * std.error, xmax = estimate + 3.29 * std.error),
                 linewidth = .5, color = "gray85") +
  geom_linerange(aes(xmin = estimate - 2.58 * std.error, xmax = estimate + 2.58 * std.error),
                 linewidth = 1.5, color = "gray70") +
  geom_linerange(aes(xmin = estimate - 1.96 * std.error, xmax = estimate + 1.96 * std.error),
                 linewidth = 3, color = "gray55") +
  geom_point(size = 2.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray20") +
  scale_x_continuous(breaks = seq(-.4, .4, .1)) +
  scale_y_discrete(limits = rev) +
  labs(x = "Average marginal effect", y = "",
       title = "[11.2.c] Binary Logit: Average Marginal Effects of Support for Trump vs Clinton",
       caption = "Effects above zero indicate more support for Trump")
