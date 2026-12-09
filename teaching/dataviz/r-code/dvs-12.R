## Data Visualization: 12 - Plots of Model Predictions
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/12/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(marginaleffects)    # predictions and marginal effects
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 12.1 Plotting Predictions ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2000, employed == 1) %>%
  mutate(woman = as_factor(woman), college = as_factor(college), race = as_factor(race)) %>%
  droplevels()

wage_model <- lm(wages ~ age + woman + college + race, data = gss)

# 12.1.a - basic plot_predictions with no options
plot_predictions(wage_model, by = "age",
                 newdata = datagrid(age = seq(18, 90, 2), grid_type = "counterfactual")) +
  labs(title = "[12.1.a] Predicted Hourly Wages Based on Worker Age")

# Save the predictions to build the graph with ggplot( )
age_preds <- avg_predictions(wage_model, by = "age",
                             newdata = datagrid(age = seq(18, 90, 2),
                                                grid_type = "counterfactual"))

# 12.1.b - prediction line with dashed lines for the CIs
ggplot(age_preds, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_line(aes(y = conf.low), color = "red3", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "red3", linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Hourly Wages",
       title = "[12.1.b] Predicted Hourly Wages Based on Age of Worker")

# 12.1.c - Change CIs to grey
ggplot(age_preds, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Hourly Wages",
       title = "[12.1.c] Predicted Hourly Wages Based on Age of Worker")

# 12.1.d - Make CIs a lighter shade of prediction line (alpha = transparency)
ggplot(age_preds, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_line(aes(y = conf.low), color = "red3", alpha = .4, linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "red3", alpha = .4, linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Hourly Wages",
       title = "[12.1.d] Predicted Hourly Wages Based on Age of Worker")

# 12.1.e - Light grey area CIs
ggplot(age_preds, aes(x = age, y = estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "gray80") +
  geom_line(color = "red3") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Hourly Wages",
       title = "[12.1.e] Predicted Hourly Wages Based on Age of Worker")

# 12.1.f - Area CIs that are lighter shade of prediction line
ggplot(age_preds, aes(x = age, y = estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "red3", alpha = .2) +
  geom_line(color = "red3") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Hourly Wages",
       title = "[12.1.f] Predicted Hourly Wages Based on Age of Worker")

# Predictions for each age, separately for men and women
gender_preds <- avg_predictions(wage_model, by = c("age", "woman"),
                                newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                                   grid_type = "counterfactual"))

# 12.1.g - prediction line for age, separate lines for men and women
ggplot(gender_preds, aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_line(aes(y = conf.low), alpha = .4, linetype = "dashed") +
  geom_line(aes(y = conf.high), alpha = .4, linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Hourly Wages", color = "",
       title = "[12.1.g] Predicted Hourly Wages Based on Worker Age and Gender")

wage_model2 <- lm(wages ~ poly(age, 2, raw = TRUE) + woman + college + race, data = gss)
summary(wage_model2)

age_preds2 <- avg_predictions(wage_model2, by = "age",
                              newdata = datagrid(age = seq(18, 90, 2),
                                                 grid_type = "counterfactual"))

# 12.1.h - Plot predictions for age
ggplot(age_preds2, aes(x = age, y = estimate)) +
  geom_line(color = "red3") +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 30, 5), limits = c(0, 30)) +
  labs(x = "Age in Years", y = "Hourly Wages",
       title = "[12.1.h] Predicted Hourly Wages Based on Age of Worker")

# 12.1.i - Separate lines by gender
gender_preds2 <- avg_predictions(wage_model2, by = c("age", "woman"),
                                 newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                                    grid_type = "counterfactual"))

ggplot(gender_preds2, aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_line(aes(y = conf.low, group = woman), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = woman), color = "gray70", linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 30, 5), limits = c(0, 30)) +
  labs(x = "Age in Years", y = "Hourly Wages", color = "",
       title = "[12.1.i] Predicted Hourly Wages Based on Age of Worker")


#### 12.2 Incorporating Distributional Information ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2000, employed == 1) %>%
  mutate(woman = as_factor(woman), college = as_factor(college), race = as_factor(race),
         age_jitter = age + rnorm(n(), 0, 1)) %>%    # "jitter" age for the rug plots
  droplevels()

wage_model <- lm(wages ~ poly(age, 2, raw = TRUE) * woman + college + race, data = gss)

# 12.2.a - Histogram to show distribution of x (on the same y-axis as the predictions)
plot_predictions(wage_model, by = c("age", "woman"),
                 newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                    grid_type = "counterfactual")) +
  geom_histogram(data = gss, aes(x = age), inherit.aes = FALSE) +
  labs(title = "[12.2.a] Predicted Hourly Wages Based on Age of Worker")

# Save the predictions and make a nicer plot to add each distribution to
wage_preds <- avg_predictions(wage_model, by = c("age", "woman"),
                              newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                                 grid_type = "counterfactual"))

nice_plot <- ggplot(wage_preds, aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_line(aes(y = conf.low, group = woman), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = woman), color = "gray70", linetype = "dashed") +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  labs(x = "Age in Years", y = "Hourly Wages", color = "")

# 12.2.b - histogram rescaled so the tallest bar is 5 units high
nice_plot +
  geom_histogram(data = gss, aes(x = age, y = after_stat(count / max(count) * 5)),
                 inherit.aes = FALSE, binwidth = 1, color = "gray60", fill = NA) +
  labs(title = "[12.2.b] Predicted Hourly Wages Based on Age of Worker")

# 12.2.c - Use a kernel density plot instead of a histogram
plot_predictions(wage_model, by = c("age", "woman"),
                 newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                    grid_type = "counterfactual")) +
  geom_density(data = gss, aes(x = age), inherit.aes = FALSE) +
  labs(title = "[12.2.c] Predicted Hourly Wages Based on Age of Worker")

# 12.2.d - density rescaled so its peak is 5 units high
nice_plot +
  geom_density(data = gss, aes(x = age, y = after_stat(scaled * 5)),
               inherit.aes = FALSE, color = "gray60") +
  labs(title = "[12.2.d] Predicted Hourly Wages Based on Age of Worker")

# 12.2.e - rug of the jittered ages
plot_predictions(wage_model, by = c("age", "woman"),
                 newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                    grid_type = "counterfactual")) +
  geom_rug(data = gss, aes(x = age_jitter), inherit.aes = FALSE, sides = "b") +
  labs(title = "[12.2.e] Predicted Hourly Wages Based on Age of Worker")

# 12.2.f - light gray rug of men's ages
nice_plot +
  geom_rug(data = filter(gss, woman == "Men"), aes(x = age_jitter), inherit.aes = FALSE,
           sides = "b", color = "gray70") +
  labs(title = "[12.2.f] Predicted Hourly Wages Based on Age of Worker")

# 12.2.g - separate rugs for men (at y = 1.2) and women (at y = 0)
nice_plot +
  geom_point(data = filter(gss, woman == "Men"), aes(x = age_jitter, y = 1.2),
             inherit.aes = FALSE, shape = "|", color = "red3") +
  geom_point(data = filter(gss, woman == "Women"), aes(x = age_jitter, y = 0),
             inherit.aes = FALSE, shape = "|", color = "skyblue") +
  labs(title = "[12.2.g] Predicted Hourly Wages Based on Age of Worker")


#### 12.4 Plotting Predictions of Nominal IVs ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  mutate(samesexAW = ifelse(samesexop == 1, 1, 0)) %>%   # 1 = Always Wrong; 0 = all else
  filter(complete.cases(samesexAW, reltrad, woman, college, race3, faminc, age, year)) %>%
  mutate(reltrad = as_factor(reltrad), woman = as_factor(woman),
         college = as_factor(college), race3 = as_factor(race3)) %>%
  droplevels()

count(gss, samesexAW)
count(gss, reltrad)

# Only including surveys beginning in 2000
rel_model <- glm(samesexAW ~ reltrad + woman + college + race3 + faminc + age,
                 family = binomial, data = filter(gss, year >= 2000))

# Get predictions for each category
rel_preds <- avg_predictions(rel_model, by = "reltrad",
                             newdata = datagrid(reltrad = unique,
                                                grid_type = "counterfactual"))
rel_preds

# 12.4.a - plot predictions
ggplot(rel_preds, aes(x = reltrad, y = estimate)) +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high), color = "red3", alpha = .4,
                 linewidth = 1) +
  geom_point(color = "red3", size = 3) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "", y = "Pr(Always Wrong)",
       title = "[12.4.a] Predicted Probability of Viewing Same-Sex Relationships As 'Always Wrong'",
       subtitle = "By Religious Affiliation (2000 - 2016)")

# 12.4.a_NOT - ex of what NOT to do (don't connect predictions w lines for nominal IV)
ggplot(rel_preds, aes(x = reltrad, y = estimate)) +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high), color = "red3", alpha = .4,
                 linewidth = 1) +
  geom_point(color = "red3", size = 3) +
  geom_line(aes(group = 1), color = "red3") +       # group = 1 connects all the points
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "", y = "Pr(Always Wrong)",
       title = "[12.4.a_NOT] Don't Do This: Do Not Connect Lines of Predictions for Nominal IVs",
       subtitle = "Connected lines suggest a continuous IV which this is not")

# 12.4.b - change chart type to a bar chart with CIs
ggplot(rel_preds, aes(x = reltrad, y = estimate)) +
  geom_col(width = .6, fill = "lightblue") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .2, color = "gray40") +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "", y = "Pr(Always Wrong)",
       title = "[12.4.b] Predicted Probability of Viewing Same-Sex Relationships As 'Always Wrong'",
       subtitle = "By Religious Affiliation (2000 - 2016)")

hrs <- read_dta("https://tdmize.github.io/data/data/cda_hrs.dta") %>%
  zap_missing() %>%
  filter(age >= 40, age <= 100,
         complete.cases(everdrink, age, race4cat, woman, degree)) %>%
  mutate(race4cat = as_factor(race4cat), woman = as_factor(woman),
         degree = as_factor(degree)) %>%
  droplevels()

count(hrs, everdrink)
count(hrs, race4cat)

drink_model <- glm(everdrink ~ poly(age, 2, raw = TRUE) * race4cat + woman + degree,
                   family = binomial, data = hrs)

drink_preds <- avg_predictions(drink_model, by = c("age", "race4cat"),
                               newdata = datagrid(age = seq(40, 100, 2.5), race4cat = unique,
                                                  grid_type = "counterfactual"))

# 12.4.c - No CIs
ggplot(drink_preds, aes(x = age, y = estimate, color = race4cat)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(40, 100, 10)) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Age", y = "Pr(Drinks Alcohol)", color = "",
       title = "[12.4.c] Predicted Probability of Drinking Alcohol by Age and Race")

# 12.4.d - area CIs
ggplot(drink_preds, aes(x = age, y = estimate, color = race4cat)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, group = race4cat),
              fill = "gray85", color = NA, alpha = .6) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(40, 100, 10)) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Age", y = "Pr(Drinks Alcohol)", color = "",
       title = "[12.4.d] Predicted Probability of Drinking Alcohol by Age and Race")

# 12.4.e - dashed CIs
ggplot(drink_preds, aes(x = age, y = estimate, color = race4cat)) +
  geom_line(linewidth = 1) +
  geom_line(aes(y = conf.low), alpha = .4, linetype = "dashed") +
  geom_line(aes(y = conf.high), alpha = .4, linetype = "dashed") +
  scale_x_continuous(breaks = seq(40, 100, 10)) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Age", y = "Pr(Drinks Alcohol)", color = "",
       title = "[12.4.e] Predicted Probability of Drinking Alcohol by Age and Race")

# 12.4.f - 4 panels with separate plots by racial group (facet_wrap)
ggplot(drink_preds, aes(x = age, y = estimate, color = race4cat)) +
  geom_line(linewidth = 1) +
  geom_line(aes(y = conf.low), alpha = .4, linetype = "dashed") +
  geom_line(aes(y = conf.high), alpha = .4, linetype = "dashed") +
  facet_wrap(~ race4cat) +
  scale_x_continuous(breaks = seq(40, 100, 10)) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1)) +
  guides(color = "none") +          # the panel titles name the groups
  labs(x = "Age", y = "Pr(Drinks Alcohol)",
       title = "[12.4.f] Predicted Probability of Drinking Alcohol By Age and Race")


#### 12.5 Advanced Topics in Plots of Predictions ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
ah4 <- read_dta("https://tdmize.github.io/data/data/addhealth4.dta") %>%
  zap_missing() %>%
  mutate(health = as_factor(health), woman = as_factor(woman),
         race = as_factor(race), educ = as_factor(educ)) %>%
  droplevels()

count(ah4, health)

# Ordinal logit with polr( ) from the MASS package
health_model <- MASS::polr(health ~ role + woman + age + income + race + educ,
                           data = ah4, Hess = TRUE)

# Predictions for each health category ("group") at 0 to 10 roles
health_preds <- avg_predictions(health_model, by = c("role", "group"),
                                newdata = datagrid(role = 0:10, grid_type = "counterfactual"))

# 12.5.a - Dashed line for CIs
ggplot(health_preds, aes(x = role, y = estimate, color = group)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low, group = group), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = group), color = "gray70", linetype = "dashed") +
  scale_x_continuous(breaks = 0:10) +
  scale_y_continuous(breaks = seq(0, .5, .1), limits = c(0, .5)) +
  labs(x = "Social Roles Count", y = "Pr(Self-Rated Health)", color = "",
       title = "[12.5.a] Predicted Health Status Based on Number of Social Roles Held")

gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2010, !is.na(partyid5)) %>%
  mutate(partyid5 = as_factor(partyid5), woman = as_factor(woman),
         parent = as_factor(parent), married = as_factor(married),
         race = as_factor(race), employed = factor(employed),
         region4 = as_factor(region4), year = factor(year)) %>%
  droplevels()

count(gss, partyid5)

# Ordinal logit and multinomial logit (multinom( ) from the nnet package) with the same IVs
party_ologit <- MASS::polr(partyid5 ~ poly(age, 2, raw = TRUE) + woman + edyrs + parent +
                             married + race + faminc + employed + region4 + year,
                           data = gss, Hess = TRUE)
party_mlogit <- nnet::multinom(partyid5 ~ poly(age, 2, raw = TRUE) + woman + edyrs + parent +
                                 married + race + faminc + employed + region4 + year,
                               data = gss, trace = FALSE)

# Predictions by age from each model, stacked into one dataset
party_preds <- bind_rows(
  "Ordinal Logit" = avg_predictions(party_ologit, by = c("age", "group"),
                                    newdata = datagrid(age = seq(18, 82, 4),
                                                       grid_type = "counterfactual")),
  "Multinomial Logit" = avg_predictions(party_mlogit, by = c("age", "group"),
                                        newdata = datagrid(age = seq(18, 82, 4),
                                                           grid_type = "counterfactual")),
  .id = "model") %>%
  mutate(model = factor(model, levels = c("Ordinal Logit", "Multinomial Logit")))

# 12.5.b - a panel for each model
ggplot(party_preds, aes(x = age, y = estimate, color = group, linetype = group)) +
  geom_line(linewidth = 1) +
  facet_wrap(~ model) +
  scale_color_manual(values = c("blue3", "skyblue", "gray60", "lightcoral", "red3")) +
  scale_linetype_manual(values = c("solid", "dashed", "solid", "dashed", "solid")) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  scale_y_continuous(breaks = seq(0, .4, .1), limits = c(0, .4)) +
  theme(legend.position = "bottom") +
  labs(x = "Age in Years", y = "Pr(Party Affiliation)", color = "", linetype = "",
       title = "[12.5.b] Predicted Party Affiliation by Age: Ordinal vs Multinomial Logit")


#### 12.6 Confidence Intervals and Statistical Significance ####

# Simulated data: b = 0 for the first 500 cases and 1 for the next 500
set.seed(4517)
sim <- data.frame(b = rep(0:1, each = 500)) %>%
  mutate(y10 = 50 + 5 * b + rnorm(1000, 0, 10),
         y20 = 50 + 5 * b + rnorm(1000, 0, 20),
         y25 = 50 + 5 * b + rnorm(1000, 0, 25),
         y30 = 50 + 5 * b + rnorm(1000, 0, 30),
         b = factor(b))

# The plot of the two predictions used for all the graphs below
ci_plot <- function(preds) {
  ggplot(preds, aes(x = b, y = estimate)) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .1, color = "gray60") +
    geom_point(size = 3) +
    scale_x_discrete(labels = c("b = 0", "b = 1")) +
    scale_y_continuous(breaks = 45:60, limits = c(45, 60)) +
    labs(x = "", y = "y-hat")
}

# Error term has SD of 10
model10 <- lm(y10 ~ b, data = sim)
preds10 <- avg_predictions(model10, by = "b")

# 12.6.a
ci_plot(preds10) +
  labs(title = "[12.6.a] Predictions and 95% Confidence Intervals - Linear Regression Model")

# Error term has SD of 30
model30 <- lm(y30 ~ b, data = sim)
preds30 <- avg_predictions(model30, by = "b")

# 12.6.c
ci_plot(preds30) +
  labs(title = "[12.6.c] Predictions and 95% Confidence Intervals - Linear Regression Model")

# Error term has SD of 20
model20 <- lm(y20 ~ b, data = sim)
preds20 <- avg_predictions(model20, by = "b")

# 12.6.e
ci_plot(preds20) +
  labs(title = "[12.6.e] Predictions and 95% Confidence Intervals - Linear Regression Model")

# Error term has SD of 25
model25 <- lm(y25 ~ b, data = sim)
preds25 <- avg_predictions(model25, by = "b")

# 12.6.g
ci_plot(preds25) +
  labs(title = "[12.6.g] Predictions and 95% Confidence Intervals - Linear Regression Model")

# Difference in the predictions for b = 1 vs b = 0, with its p-value
avg_comparisons(model10, variables = "b")
avg_comparisons(model30, variables = "b")
avg_comparisons(model20, variables = "b")
avg_comparisons(model25, variables = "b")

# 12.6.b
ci_plot(preds10) +
  labs(title = "[12.6.b] Predictions and 95% Confidence Intervals - Linear Regression Model",
       subtitle = "Group Difference (b0 vs b1) is significant: p < 0.001 (two-tailed test)")

# 12.6.d
ci_plot(preds30) +
  labs(title = "[12.6.d] Predictions and 95% Confidence Intervals - Linear Regression Model",
       subtitle = "Group Difference (b0 vs b1) is significant: p < 0.001 (two-tailed test)")

# 12.6.f
ci_plot(preds20) +
  labs(title = "[12.6.f] Predictions and 95% Confidence Intervals - Linear Regression Model",
       subtitle = "Group Difference (b0 vs b1) is significant: p = 0.007 (two-tailed test)")

# 12.6.h
ci_plot(preds25) +
  labs(title = "[12.6.h] Predictions and 95% Confidence Intervals - Linear Regression Model",
       subtitle = "Group Difference (b0 vs b1) is significant: p = 0.034 (two-tailed test)")

# 12.6.i - Add significance info to the graph with annotate( )
ci_plot(preds25) +
  annotate("text", x = 1.5, y = 53, label = "diff p = 0.034") +
  labs(title = "[12.6.i] Predictions and 95% Confidence Intervals - Linear Regression Model")
