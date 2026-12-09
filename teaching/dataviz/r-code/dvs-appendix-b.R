## Data Visualization: Appendix B - Marginal Effects
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/appendix-b/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(marginaleffects)    # predictions and marginal effects
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### Marginal Effects in the Linear Context ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), college = as_factor(college)) %>%
  droplevels()

## Linear effect example ##
occ_model <- lm(occprest ~ age + woman + college, data = gss)
summary(occ_model)

occ_preds <- avg_predictions(occ_model, by = c("age", "woman"),
                             newdata = datagrid(age = seq(20, 80, 5), woman = unique,
                                                grid_type = "counterfactual"))

# 13.1.b
ggplot(occ_preds, aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low, group = woman), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = woman), color = "gray70", linetype = "dashed") +
  scale_y_continuous(breaks = seq(38, 46, 2), limits = c(38, 46)) +
  labs(x = "Age", y = "Occupational Prestige", color = "",
       title = "[13.1.b] Predicted Occupational Prestige Based on Person's Age")

# Calculate marginal effects of age by hand
36.62 + 0.04*40 - 0.18*1 + 16.42*0
36.62 + 0.04*50 - 0.18*1 + 16.42*0
38.44 - 38.04

36.62 + 0.04*40 - 0.18*1 + 16.42*1
36.62 + 0.04*50 - 0.18*1 + 16.42*1
54.86 - 54.46

# Predictions for women, without and with a college degree
women_preds <- avg_predictions(occ_model, by = c("age", "college"),
                               newdata = datagrid(age = seq(20, 90, 5), woman = "Women",
                                                  college = unique,
                                                  grid_type = "counterfactual"))

# 13.1.c
ggplot(women_preds, aes(x = age, y = estimate, color = college)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low, group = college), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = college), color = "gray70", linetype = "dashed") +
  scale_y_continuous(breaks = seq(35, 60, 5), limits = c(35, 60)) +
  labs(x = "Age", y = "Occupational Prestige", color = "",
       title = "[13.1.c] Predicted Occupational Prestige Based on Person's Age",
       subtitle = "Women Respondents Only")

# Calculate marginal effects of college by hand
36.62 + 0.04*40 - 0.18*1 + 16.42*0
36.62 + 0.04*40 - 0.18*1 + 16.42*1
54.46 - 38.04

36.62 + 0.04*40 - 0.18*0 + 16.42*0
36.62 + 0.04*40 - 0.18*0 + 16.42*1
54.64 - 38.22

# MEM: from the mean of age to a SD above, other variables at their means
comparisons(occ_model, variables = list(age = c(46.165, 63.32191)), newdata = "mean")

# AMEs: a SD change in age and college degree vs not
avg_comparisons(occ_model, variables = list(age = "sd", college = "reference"))

# AME: from the mean of age to a SD above, averaged over all observations
avg_comparisons(occ_model, variables = list(age = c(46.165, 63.32191)))


#### Centered vs Uncentered Changes for MEs ####

hrs <- read_dta("https://tdmize.github.io/data/data/hrs06.dta") %>%
  zap_missing() %>%
  mutate(black = as_factor(black), female = as_factor(female), ed4cat = as_factor(ed4cat)) %>%
  droplevels()

hrs %>%
  summarise(mean = mean(age), sd = sd(age), min = min(age), max = max(age))

# Pr(Diabetes)
diab_model <- glm(diabetes ~ bmi + I(bmi^2) + age + I(age^2) + black + female + ed4cat,
                  family = binomial, data = hrs)
summary(diab_model)

# Predictions at 4 ages with the other variables at their means (datagrid( ) default)
predictions(diab_model, newdata = datagrid(age = c(63.28, 68.81, 74.34, 79.87)))

mem_preds <- predictions(diab_model, newdata = datagrid(age = 50:105))

# 13.3.a - Uncentered Change
ggplot(mem_preds, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  geom_vline(xintercept = c(68.81, 79.87)) +
  annotate("text", x = c(71.5, 84), y = .32, label = c("Mean", "Mean + SD")) +
  scale_x_continuous(breaks = seq(50, 100, 10)) +
  scale_y_continuous(breaks = seq(0, .4, .1), limits = c(0, .4)) +
  labs(x = "Age", y = "Pr(Diabetes)",
       title = "[13.3.a] MEM Using Uncentered Change: (Mean + SD) - (Mean)")

68.81 - 11.06 / 2   # start: mean - SD/2
68.81 + 11.06 / 2   # end: mean + SD/2

# 13.3.b - Centered Change
ggplot(mem_preds, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  geom_vline(xintercept = c(63.28, 74.34)) +
  annotate("text", x = c(68.5, 79.5), y = .32, label = c("Mean - SD/2", "Mean + SD/2")) +
  scale_x_continuous(breaks = seq(50, 100, 10)) +
  scale_y_continuous(breaks = seq(0, .4, .1), limits = c(0, .4)) +
  labs(x = "Age", y = "Pr(Diabetes)",
       title = "[13.3.b] MEM Using Centered Change: (Mean + SD/2) - (Mean - SD/2)")

# Uncentered: from the mean (68.81) to the mean + SD (79.87), others at their means
comparisons(diab_model, variables = list(age = c(68.81, 79.87)), newdata = "mean")

# Centered: from the mean - SD/2 (63.28) to the mean + SD/2 (74.34)
comparisons(diab_model, variables = list(age = c(63.28, 74.34)), newdata = "mean")
