## Data Visualization: 13 - Interpretation with Marginal Effects
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/13/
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


#### 13.1 Example: Occupational Prestige ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), college = as_factor(college)) %>%
  droplevels()

# 13.1.a
ggplot(gss, aes(x = occprest)) +
  geom_histogram(aes(y = after_stat(count / sum(count) * 100)), binwidth = 2,
                 fill = NA, color = "black") +
  scale_y_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "Occupational prestige", y = "Percent",
       title = "[13.1.a] Distribution of occupational prestige scores")

# I( ) tells R to square age inside the model formula
occ_model <- lm(occprest ~ age + I(age^2) + woman + college, data = gss)

modelsummary(occ_model, stars = c("*" = .05, "**" = .01, "***" = .001), fmt = 3,
             gof_map = "nobs", title = "Occupational prestige linear regression model")

age_preds <- avg_predictions(occ_model, by = "age",
                             newdata = datagrid(age = seq(20, 80, 5),
                                                grid_type = "counterfactual"))

# 13.2.a
ggplot(age_preds, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_point(color = "red3") +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  scale_y_continuous(breaks = seq(38, 46, 2), limits = c(38, 46)) +
  labs(x = "Age", y = "Occupational Prestige",
       title = "[13.2.a] Predicted Occupational Prestige Based on Person's Age",
       subtitle = "Quadratic Term for Age")


#### 13.2 Summarizing Nonlinear Effects ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), college = as_factor(college)) %>%
  droplevels()

occ_model <- lm(occprest ~ age + I(age^2) + woman + college, data = gss)

age_preds <- avg_predictions(occ_model, by = "age",
                             newdata = datagrid(age = seq(20, 80, 5),
                                                grid_type = "counterfactual"))

# 13.2.b - with lines at the mean of age (46) and a SD above the mean (63.5)
ggplot(age_preds, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_point(color = "red3") +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  geom_vline(xintercept = c(46, 63.5), linetype = "dashed") +
  annotate("text", x = 41, y = 44, label = "mean of x") +
  annotate("text", x = 58, y = 44, label = "mean + SD") +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  scale_y_continuous(breaks = seq(38, 46, 2), limits = c(38, 46)) +
  labs(x = "Age", y = "Occupational Prestige",
       title = "[13.2.b] Predicted Occupational Prestige Based on Person's Age",
       subtitle = "Quadratic Term for Age")

# AMEs: a SD increase from each observed age (the function gives the start and
#   end values) and college degree vs not
avg_comparisons(occ_model,
                variables = list(age = function(x) data.frame(x, x + sd(x)),
                                 college = "reference"))


#### 13.4 Plotting Marginal Effects ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
hrs <- read_dta("https://tdmize.github.io/data/data/hrs06.dta") %>%
  zap_missing() %>%
  mutate(black = as_factor(black), female = as_factor(female),
         ed4cat = as_factor(ed4cat)) %>%
  droplevels()

# Pr(Diabetes)
diab_model <- glm(diabetes ~ black + bmi + I(bmi^2) + age + I(age^2) + female + ed4cat,
                  family = binomial, data = hrs)

# Average marginal effects (AMEs) of all IVs
diab_mes <- avg_slopes(diab_model)
diab_mes

# Name each estimate by its variable and contrast
diab_mes$term <- paste(diab_mes$term, diab_mes$contrast)

# 13.4.a - coef style plot for ME estimates
ggplot(diab_mes, aes(x = estimate, y = term)) +
  geom_linerange(aes(xmin = conf.low, xmax = conf.high), color = "red3") +
  geom_point(color = "red3", size = 2.5) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_y_discrete(limits = rev) +
  labs(x = "Marginal effect", y = "",
       title = "[13.4.a] Marginal effects on Pr(diabetes) in older adult sample")

# 13.4.b - Present MEs as a bar chart instead
ggplot(diab_mes, aes(x = estimate, y = term)) +
  geom_col(fill = "red3", width = .3) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = .2, color = "gray60") +
  geom_vline(xintercept = 0) +
  scale_y_discrete(limits = rev) +
  labs(x = "Marginal effect", y = "",
       title = "[13.4.b] Marginal effects on Pr(diabetes) in older adult sample")

# Separate models for white and black adults
diab_white <- glm(diabetes ~ bmi + I(bmi^2) + age + I(age^2) + female + ed4cat,
                  family = binomial, data = filter(hrs, black == "White"))
diab_black <- glm(diabetes ~ bmi + I(bmi^2) + age + I(age^2) + female + ed4cat,
                  family = binomial, data = filter(hrs, black == "Black"))

# Stack the AMEs from both models
group_mes <- bind_rows("White" = avg_slopes(diab_white),
                       "Black" = avg_slopes(diab_black), .id = "model") %>%
  mutate(term = paste(term, contrast),
         model = factor(model, levels = c("White", "Black")))

# 13.4.c - coef style plot for ME estimates
ggplot(group_mes, aes(x = estimate, y = term, color = model)) +
  geom_linerange(aes(xmin = conf.low, xmax = conf.high),
                 position = position_dodge(width = .5)) +
  geom_point(size = 2.5, position = position_dodge(width = .5)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_y_discrete(limits = rev) +
  guides(color = guide_legend(reverse = TRUE)) +   # legend order matches the plot
  labs(x = "Marginal effect", y = "", color = "",
       title = "[13.4.c] Marginal effects on Pr(diabetes) in older adult sample",
       subtitle = "Separate models for Black and White adults")

# 13.4.d - Present MEs as a bar chart instead
ggplot(group_mes, aes(x = estimate, y = term, fill = model)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = .2, color = "gray60",
                position = position_dodge(width = .6)) +
  geom_vline(xintercept = 0) +
  scale_y_discrete(limits = rev) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(x = "Marginal effect", y = "", fill = "",
       title = "[13.4.d] Marginal effects on Pr(diabetes) in older adult sample")


#### 13.5 Marginal Effects from More Advanced Models ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2010,
         complete.cases(partyid5, woman, edyrs, age, parent, married,
                        faminc, employed, region4, year)) %>%
  mutate(partyid5 = as_factor(partyid5), woman = as_factor(woman),
         parent = as_factor(parent), married = as_factor(married),
         employed = as_factor(employed), region4 = as_factor(region4),
         year = factor(year)) %>%
  droplevels()

# Ordinal logit (polr( ) from MASS) and multinomial logit (multinom( ) from nnet)
party_ologit <- MASS::polr(partyid5 ~ age + woman + edyrs + parent + married +
                             faminc + employed + region4 + year, data = gss, Hess = TRUE)
party_mlogit <- nnet::multinom(partyid5 ~ age + woman + edyrs + parent + married +
                                 faminc + employed + region4 + year, data = gss,
                               trace = FALSE)

# AME of gender on each outcome ("group"), stacked for the two models
woman_mes <- bind_rows(
  "Ordinal Logit"     = avg_slopes(party_ologit, variables = "woman"),
  "Multinomial Logit" = avg_slopes(party_mlogit, variables = "woman"),
  .id = "model") %>%
  mutate(model = factor(model, levels = c("Ordinal Logit", "Multinomial Logit")))

# 13.5.c - a panel for each model
ggplot(woman_mes, aes(x = group, y = estimate, fill = group)) +
  geom_col(width = .6) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .2, color = "gray40") +
  geom_hline(yintercept = 0) +
  facet_wrap(~ model) +
  scale_fill_manual(values = c("blue3", "skyblue", "gray60", "lightcoral", "red3"),
                    guide = "none") +
  scale_y_continuous(breaks = round(seq(-.075, .075, .025), 3)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "", y = "Effect of Gender (Woman = 1)",
       title = "[13.5.c] Comparison of MEs from ordinal and multinomial logit models")
