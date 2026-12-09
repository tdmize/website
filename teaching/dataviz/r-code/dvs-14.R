## Data Visualization: 14 - Interaction Effects
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/14/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(marginaleffects)    # predictions and marginal effects
library(patchwork)          # combine graphs
library(modelsummary)       # coefficient plots & nice tables
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 14.0 Interaction Effects Defined ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
wage_data <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2000, employed == 1,
         complete.cases(wages, woman, age, college, race4, married, parent)) %>%
  mutate(woman = as_factor(woman), college = as_factor(college), race4 = as_factor(race4),
         married = as_factor(married), parent = as_factor(parent)) %>%
  droplevels()

# 14.0.a - Linear regression ex - Continuous x Binary interaction
noint_model <- lm(wages ~ woman + age + college + race4 + married + parent, data = wage_data)

noint_plot <- avg_predictions(noint_model, by = c("age", "woman"),
                              newdata = datagrid(age = seq(18, 83, 5), woman = unique,
                                                 grid_type = "counterfactual")) %>%
  ggplot(aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Predicted Hourly Wages", color = "",
       title = "Intercept Shift - No Interaction Term")

# add an interaction
int_model <- lm(wages ~ woman * age + college + race4 + married + parent, data = wage_data)

int_plot <- avg_predictions(int_model, by = c("age", "woman"),
                            newdata = datagrid(age = seq(18, 83, 5), woman = unique,
                                               grid_type = "counterfactual")) %>%
  ggplot(aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Age in Years", y = "Predicted Hourly Wages", color = "",
       title = "Interaction Term: Age X Gender")

# Side by side with one shared legend (patchwork)
noint_plot + int_plot +
  plot_layout(guides = "collect") +
  plot_annotation(title = "[14.0.a] Comparison of Predictions with and without Interaction Term") &
  theme(legend.position = "bottom")

# 14.0.b - Linear regression ex - Binary x Binary interaction
noint_model2 <- lm(wages ~ woman + college + age + race4 + married + parent, data = wage_data)

bin_no <- avg_predictions(noint_model2, by = c("college", "woman"),
                          newdata = datagrid(college = unique, woman = unique,
                                             grid_type = "counterfactual")) %>%
  ggplot(aes(x = college, y = estimate, fill = woman)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .15,
                position = position_dodge(width = .6)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Educational attainment", y = "Hourly wages", fill = "",
       title = "No interaction term")

# add an interaction
int_model2 <- lm(wages ~ woman * college + age + race4 + married + parent, data = wage_data)

bin_int <- avg_predictions(int_model2, by = c("college", "woman"),
                           newdata = datagrid(college = unique, woman = unique,
                                              grid_type = "counterfactual")) %>%
  ggplot(aes(x = college, y = estimate, fill = woman)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .15,
                position = position_dodge(width = .6)) +
  scale_y_continuous(breaks = seq(0, 35, 5), limits = c(0, 35)) +
  labs(x = "Educational attainment", y = "Hourly wages", fill = "",
       title = "Including gender X college interaction")

bin_no + bin_int +
  plot_layout(guides = "collect") +
  plot_annotation(title = "[14.0.b] Comparison of predictions with and without interaction term") &
  theme(legend.position = "bottom")

gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), college = as_factor(college)) %>%
  droplevels()

# age * woman includes age, woman, and their product term
occ_int <- lm(occprest ~ age * woman + college, data = gss)
summary(occ_int)

occ_preds <- avg_predictions(occ_int, by = c("age", "woman"),
                             newdata = datagrid(age = seq(20, 80, 5), woman = unique,
                                                grid_type = "counterfactual"))

# 14.0.c
ggplot(occ_preds, aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low, group = woman), color = "gray80", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = woman), color = "gray80", linetype = "dashed") +
  scale_y_continuous(breaks = seq(38, 46, 2), limits = c(38, 46)) +
  labs(x = "Age", y = "Occupational Prestige", color = "",
       title = "[14.0.c] Predicted Occupational Prestige Based on Person's Age and Gender",
       subtitle = "Interaction Term: Gender X Age")

# Calculate AMEs of age for men and women
avg_slopes(occ_int, variables = "age", by = "woman")


#### 14.1 Nonlinear Interaction Effects ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), college = as_factor(college)) %>%
  droplevels()

# (age + I(age^2)) * woman: age, age squared, woman, and both product terms
occ_nl <- lm(occprest ~ (age + I(age^2)) * woman + college, data = gss)

modelsummary(occ_nl, stars = c("*" = .05, "**" = .01, "***" = .001), fmt = 3,
             gof_map = "nobs",
             title = "Occupational prestige linear regression model: Nonlinear interaction effects")

occ_preds <- avg_predictions(occ_nl, by = c("age", "woman"),
                             newdata = datagrid(age = seq(20, 80, 5), woman = unique,
                                                grid_type = "counterfactual"))

# 14.1.a
ggplot(occ_preds, aes(x = age, y = estimate, color = woman)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low, group = woman), color = "gray80", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = woman), color = "gray80", linetype = "dashed") +
  scale_y_continuous(breaks = seq(38, 46, 2), limits = c(38, 46)) +
  labs(x = "Age", y = "Occupational Prestige", color = "",
       title = "[14.1.a] Predicted Occupational Prestige Based on Person's Age and Gender",
       subtitle = "Interactive and Nonlinear Effect")

# 14.1.b - Plot marginal effect of gender over the range of age
gender_mes <- avg_comparisons(occ_nl, variables = "woman", by = "age",
                              newdata = datagrid(age = seq(20, 80, 5),
                                                 grid_type = "counterfactual"))

ggplot(gender_mes, aes(x = age, y = estimate)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low), color = "gray80", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray80", linetype = "dashed") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(breaks = -2:2) +
  coord_cartesian(ylim = c(-2, 2)) +
  labs(x = "Age", y = "Effect of Gender: Women - Men",
       title = "[14.1.b] Marginal Effect of Gender across Range of Age",
       subtitle = "Effects above zero indicate women have higher job prestige")

# Predictions for men and women at each age from 20 to 80
pred_gender <- avg_predictions(occ_nl, by = c("age", "woman"),
                               newdata = datagrid(age = 20:80, woman = unique,
                                                  grid_type = "counterfactual"))

# Gender difference at each age, with its p-value
gap <- avg_comparisons(occ_nl, variables = "woman", by = "age",
                       newdata = datagrid(age = 20:80, grid_type = "counterfactual"))

# Keep a prediction for the solid line only where the gender difference is significant
pred_gender <- pred_gender %>%
  left_join(data.frame(age = gap$age, gap_p = gap$p.value), by = "age") %>%
  mutate(sig_estimate = ifelse(gap_p < .05, estimate, NA))

# 14.1.c - dashed lines everywhere, solid lines where the difference is significant
ggplot(pred_gender, aes(x = age, color = woman)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, group = woman),
              fill = "gray90", color = NA) +
  geom_line(aes(y = estimate), linetype = "dashed") +
  geom_line(aes(y = sig_estimate), linewidth = 1.2, na.rm = TRUE) +
  scale_x_continuous(breaks = seq(20, 80, 5)) +
  scale_y_continuous(breaks = seq(38, 46, 2), limits = c(38, 46)) +
  labs(x = "Age", y = "Occupational Prestige", color = "",
       title = "[14.1.c] Predicted Occupational Prestige Based on Age and Gender",
       subtitle = "Interactive Effect and Nonlinearity",
       caption = "NOTE: Group difference (men vs women) is significant at the p < 0.05 level when lines are solid")


#### 14.2 Nominal X Continuous Interactions: Summary Advice ####

love <- read_dta("https://tdmize.github.io/data/data/doan_love_SF.dta") %>%
  mutate(cond = as_factor(cond))

# Binary DV: Support for Legal Marriage
marry_mod <- glm(Bmarry ~ cond * love10 + rfem + age + rce_wht + ed_coll + ed_hs + inc_50k +
                   married + childyn + children + ideo + evangel + mainline + blackprot +
                   catholic + ofaithV2, family = binomial, data = love)

marry_preds <- avg_predictions(marry_mod, by = c("love10", "cond"),
                               newdata = datagrid(love10 = seq(0, 10, .5), cond = unique,
                                                  grid_type = "counterfactual"))

# 14.2.a - plot predictions
ggplot(marry_preds, aes(x = love10, y = estimate, color = cond)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low), alpha = .4, linetype = "dashed") +
  geom_line(aes(y = conf.high), alpha = .4, linetype = "dashed") +
  scale_x_continuous(breaks = seq(0, 10, 2)) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  theme(legend.title = element_text()) +
  labs(x = "Perceptions of Love", y = "Pr(Support Marriage)", color = "Couple Type",
       title = "[14.2.a] Pred Prob of Supporting Legal Marriage by Perceptions of Love")

# 1st differences: the AME of love for each couple type
avg_slopes(marry_mod, variables = "love10", by = "cond")

# 2nd differences: gay vs heterosexual and lesbian vs heterosexual couples
avg_slopes(marry_mod, variables = "love10", by = "cond", hypothesis = ~ reference)

# 14.2.b - Show ME of gay vs hetero & of lesbian vs hetero
cond_mes <- avg_comparisons(marry_mod, variables = "cond", by = "love10",
                            newdata = datagrid(love10 = seq(0, 10, .5),
                                               grid_type = "counterfactual"))

ggplot(cond_mes, aes(x = love10, y = estimate, color = contrast)) +
  geom_line(linewidth = 1) +
  geom_line(aes(y = conf.low), alpha = .4, linetype = "dashed") +
  geom_line(aes(y = conf.high), alpha = .4, linetype = "dashed") +
  geom_hline(yintercept = 0) +
  scale_color_manual(values = c("skyblue", "gray50"),
                     labels = c("Gay vs Hetero", "Lesbian vs Hetero")) +
  scale_x_continuous(breaks = 0:10) +
  scale_y_continuous(breaks = seq(-1, .2, .2)) +
  theme(legend.position = "bottom") +
  labs(x = "Perceptions of Love", y = "Pr(Support): Gay/Lesbian - Heterosexual", color = "",
       title = "[14.2.b] Difference in Support for Marriage: Gay/Lesbian vs Heterosexual Couple",
       subtitle = "Effects Below Zero Indicate Lower Support for Gay/Lesbian Couple's Marriage Rights")


#### 14.3 Nominal X Nominal Interactions ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
ah4 <- read_dta("https://tdmize.github.io/data/data/addhealth4.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), parrole = as_factor(parrole), race = as_factor(race),
         educ = as_factor(educ), health = as.numeric(health)) %>%
  droplevels()

count(ah4, alcB)

alc_model <- glm(alcB ~ woman * parrole + age + race + educ + wages,
                 family = binomial, data = ah4)

# Predictions
alc_preds <- avg_predictions(alc_model, by = c("parrole", "woman"),
                             newdata = datagrid(woman = unique, parrole = unique,
                                                grid_type = "counterfactual"))
alc_preds

# 14.3.a
ggplot(alc_preds, aes(x = parrole, y = estimate, fill = woman)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .15, color = "gray50",
                position = position_dodge(width = .6)) +
  scale_y_continuous(breaks = seq(0, 1, .1), limits = c(0, 1)) +
  labs(x = "", y = "Pr(Alcohol Use)", fill = "",
       title = "[14.3.a] Prob. of Alcohol Use Based on Gender & Parental Status")

# Get sig of 1st diffs (effect of gender for those without and with children)
avg_comparisons(alc_model, variables = "woman", by = "parrole")

# 14.3.b - Add notes on significance to plot with annotate( ); saved for 14.3.f
pr_bar_sig <- ggplot(alc_preds, aes(x = parrole, y = estimate, fill = woman)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .15, color = "gray50",
                position = position_dodge(width = .6)) +
  annotate("text", x = 1:2, y = .85, label = "1st diff p < .01", size = 3.5) +
  scale_y_continuous(breaks = seq(0, 1, .1), limits = c(0, 1)) +
  labs(x = "", y = "Pr(Alcohol Use)", fill = "",
       title = "[14.3.b] Prob. of Alcohol Use Based on Gender & Parental Status")
pr_bar_sig

# 1st diffs: effect of gender for each parental status
gender_diffs <- avg_comparisons(alc_model, variables = "woman", by = "parrole")

# 2nd diff test: does the effect of gender differ for parents vs non-parents?
avg_comparisons(alc_model, variables = "woman", by = "parrole", hypothesis = ~ reference)

# 14.3.d - Visualize the 1st differences; add a note on significance of the 2nd diff
me_bar_sig <- ggplot(gender_diffs, aes(x = parrole, y = estimate)) +
  geom_col(width = .3, fill = "black") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .1, color = "gray50") +
  geom_hline(yintercept = 0) +
  annotate("text", x = 1.5, y = .07, label = "2nd diff p < .01", size = 3.5) +
  scale_y_continuous(breaks = round(seq(-.3, .3, .1), 1), limits = c(-.3, .3)) +
  labs(x = "", y = "ME(gender) = pr(women) - pr(men)",
       title = "[14.3.d] Effect of gender by parental status (1st diffs)",
       subtitle = "Negative effects indicate women drink less")
me_bar_sig

# 14.3.f - combined plot with sig notes
pr_bar_sig + me_bar_sig

count(ah4, educ)

alc_model2 <- glm(alcB ~ woman * educ + age + race + parrole + wages + health,
                  family = binomial, data = ah4)

educ_preds <- avg_predictions(alc_model2, by = c("educ", "woman"),
                              newdata = datagrid(woman = unique, educ = unique,
                                                 grid_type = "counterfactual"))

# 14.3.g - Dot plot with CIs
ggplot(educ_preds, aes(x = educ, y = estimate, color = woman)) +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high, group = woman), color = "gray70",
                 position = position_dodge(width = .3)) +
  geom_point(size = 2.5, position = position_dodge(width = .3)) +
  scale_y_continuous(breaks = seq(0, 1, .2), limits = c(0, 1)) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
  labs(x = "", y = "Pr(Alcohol Use)", color = "",
       title = "[14.3.g] Probability of Alcohol Use",
       subtitle = "Interaction Effect: Gender X Educational Degree")

# 14.3.h - horizontal dot plot (coefplot style)
ggplot(educ_preds, aes(x = estimate, y = educ, color = woman)) +
  geom_linerange(aes(xmin = conf.low, xmax = conf.high),
                 position = position_dodge(width = .4)) +
  geom_point(size = 2.5, position = position_dodge(width = .4)) +
  scale_x_continuous(breaks = seq(0, 1, .2), limits = c(0, 1)) +
  scale_y_discrete(limits = rev) +
  guides(color = guide_legend(reverse = TRUE)) +
  labs(x = "Pr(Alcohol Use)", y = "", color = "",
       title = "[14.3.h] Probability of Alcohol Use",
       subtitle = "Interaction Effect: Gender X Educational Degree")

# 14.3.i - Bar chart; guide_axis(n.dodge = 2) offsets every other x-axis label
pr_bar_educ <- ggplot(educ_preds, aes(x = educ, y = estimate, fill = woman)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .15, color = "gray50",
                position = position_dodge(width = .6)) +
  scale_y_continuous(breaks = seq(0, 1, .1), limits = c(0, 1)) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
  labs(x = "", y = "Pr(Alcohol Use)", fill = "",
       title = "[14.3.i] Probability of Alcohol Use Based on Gender and Educational Attainment",
       subtitle = "Interaction Effect: Gender X Educational Degree")
pr_bar_educ

# Calculate 1st diffs (effects of gender) for each education level
educ_diffs <- avg_comparisons(alc_model2, variables = "woman", by = "educ")
educ_diffs

# 14.3.j - add sig info on 1st diffs to prediction plot
pr_bar_educ +
  annotate("text", x = 1:5, y = .85, size = 3,
           label = c("1st diff p < .01", "1st diff p < .05", "1st diff p < .01",
                     "1st diff p = n.s.", "1st diff p < .01")) +
  labs(title = "[14.3.j] Probability of Alcohol Use Based on Gender and Educational Attainment")

# 14.3.k - visualize the 1st differences directly
me_bar_educ <- ggplot(educ_diffs, aes(x = educ, y = estimate)) +
  geom_col(width = .3, fill = "black") +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .1, color = "gray50") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(breaks = round(seq(-.5, .2, .1), 1)) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
  labs(x = "", y = "ME(gender) = pr(women) - pr(men)",
       title = "[14.3.k] Effect of gender by educational attainment (1st diffs)",
       subtitle = "Negative effects indicate women drink less")
me_bar_educ

# 14.3.l - combine plots of predictions and 1st diffs (MEs)
pr_bar_educ + me_bar_educ


#### 14.4 Continuous X Continuous Interactions ####

# Drop any missing data on model vars
nli <- read_dta("https://tdmize.github.io/data/data/nli_gss.dta") %>%
  zap_missing() %>%
  filter(complete.cases(sameokB, year1976, conviewSS, age, white, male, income,
                        married, college))

count(nli, sameokB)
summary(select(nli, conviewSS, year1976))

# year, year squared, political views, and their product terms
same_model <- glm(sameokB ~ (year1976 + I(year1976^2)) * conviewSS + age + white + male +
                    income + married + college, family = binomial, data = nli)

# 14.4.a - Plots of ideal types: -1 SD (liberal) and +1 SD (conservative)
ideal_preds <- avg_predictions(same_model, by = c("year1976", "conviewSS"),
                               newdata = datagrid(conviewSS = c(-1, 1),
                                                  year1976 = seq(0, 40, 2),
                                                  grid_type = "counterfactual")) %>%
  mutate(views = factor(conviewSS, labels = c("Liberal", "Conservative")))

ggplot(ideal_preds, aes(x = year1976, y = estimate, color = views)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low, group = views), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high, group = views), color = "gray70", linetype = "dashed") +
  scale_color_manual(values = c("blue3", "lightcoral")) +
  scale_x_continuous(breaks = seq(0, 40, 4), labels = seq(1976, 2016, 4)) +
  scale_y_continuous(breaks = seq(0, 1, .2), limits = c(0, 1)) +
  labs(x = "GSS Survey Year", y = "Pr(Same-Sex Relationships OK)", color = "",
       title = "[14.4.a] Probability of thinking same-sex relationships are acceptable")

# 14.4.b - Marginal effect of Political Views across range of year
views_mes <- avg_slopes(same_model, variables = "conviewSS", by = "year1976",
                        newdata = datagrid(year1976 = seq(0, 40, 1),
                                           grid_type = "counterfactual"))

ggplot(views_mes, aes(x = year1976, y = estimate)) +
  geom_line(linewidth = 1) +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = seq(0, 40, 4), labels = seq(1976, 2016, 4)) +
  scale_y_continuous(breaks = round(seq(-.25, .05, .05), 2)) +
  labs(x = "GSS Survey Year", y = "AME of Conservative Political Views",
       title = "[14.4.b] Marginal effect of political views, across survey year",
       subtitle = "DV = probability of thinking same-sex relationships are acceptable",
       caption = "NOTE: Negative effects indicate conservatives are less supportive of same-sex relationships")

# Test the 2nd diff: effect of political views in 1980 (4) vs 2016 (40)
avg_slopes(same_model, variables = "conviewSS", by = "year1976",
           newdata = datagrid(year1976 = c(4, 40), grid_type = "counterfactual"))

avg_slopes(same_model, variables = "conviewSS", by = "year1976",
           newdata = datagrid(year1976 = c(4, 40), grid_type = "counterfactual"),
           hypothesis = ~ reference)

# 14.4.c - Marginal effect of Year (time) across range of political views
year_mes <- avg_slopes(same_model, variables = "year1976", by = "conviewSS",
                       newdata = datagrid(conviewSS = seq(-2, 2, .1),
                                          grid_type = "counterfactual"))

ggplot(year_mes, aes(x = conviewSS, y = estimate)) +
  geom_line(linewidth = 1) +
  geom_line(aes(y = conf.low), color = "gray70", linetype = "dashed") +
  geom_line(aes(y = conf.high), color = "gray70", linetype = "dashed") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = c(-1.9, -1, 0, 1, 1.9),
                     labels = c("-2 SDs\nVery Liberal", "-1 SD\nLiberal", "0\nModerate",
                                "+1 SD\nConservative", "+2 SDs\nVery Conservative")) +
  scale_y_continuous(breaks = seq(-.02, .02, .01), limits = c(-.02, .02)) +
  labs(x = "", y = "AME of Survey Year (Time)",
       title = "[14.4.c] Marginal effect of time, across political views",
       subtitle = "DV = probability of thinking same-sex relationships are acceptable",
       caption = "NOTE: Positive effects = group has become more supportive of same-sex relationships over time")

# Make predictions at all combinations of both variables
#   (vcov = FALSE skips the standard errors, which the contour plot does not use)
contour_preds <- avg_predictions(same_model, by = c("year1976", "conviewSS"),
                                 newdata = datagrid(conviewSS = seq(-2, 2, .2),
                                                    year1976 = seq(0, 40, 2),
                                                    grid_type = "counterfactual"),
                                 vcov = FALSE)

# The predictions keep the variables' names; estimate holds the predictions
head(contour_preds)

# Axis labels shared by the contour plots below
year_axis  <- scale_x_continuous(breaks = seq(0, 40, 4), labels = seq(1976, 2016, 4),
                                 expand = c(0, 0))
views_axis <- scale_y_continuous(breaks = c(-1.9, -1, 0, 1, 1.9), expand = c(0, 0),
                                 labels = c("(-2 SD)\nVery Liberal", "(-1 SD)\nLiberal",
                                            "(0 SD)\nModerate", "(+1 SD)\nConservative",
                                            "(+2 SD)\nVery Conservative"))

# 14.4.f - Grayscale version: bands of .05 from white (low) to black (high)
ggplot(contour_preds, aes(x = year1976, y = conviewSS, z = estimate)) +
  geom_contour_filled(breaks = seq(0, 1, .05)) +
  scale_fill_grey(start = 1, end = 0, drop = FALSE) +
  year_axis + views_axis +
  guides(fill = guide_legend(reverse = TRUE)) +
  theme(legend.title = element_text(), legend.text = element_text(size = 8)) +
  labs(x = "", y = "", fill = "Pr(Same-Sex\nRelationships OK)",
       title = "[14.4.f] Predicted probability of thinking same-sex relationships are acceptable",
       subtitle = "Interaction: Political beliefs X survey year")

# 14.4.d - Rainbow colors version: red (low) to purple (high)
ggplot(contour_preds, aes(x = year1976, y = conviewSS, z = estimate)) +
  geom_contour_filled(breaks = seq(0, 1, .05)) +
  scale_fill_manual(values = rainbow(20, end = .8), drop = FALSE) +
  year_axis + views_axis +
  guides(fill = guide_legend(reverse = TRUE)) +
  theme(legend.title = element_text(), legend.text = element_text(size = 8)) +
  labs(x = "", y = "", fill = "Pr(Same-Sex\nRelationships OK)",
       title = "[14.4.d] Predicted probability of thinking same-sex relationships are acceptable",
       subtitle = "Interaction: Political beliefs X survey year")

# 14.4.e - A continuous rainbow color version: geom_raster( ) smooths between predictions
ggplot(contour_preds, aes(x = year1976, y = conviewSS, fill = estimate)) +
  geom_raster(interpolate = TRUE) +
  scale_fill_gradientn(colors = rainbow(7, end = .8), limits = c(0, 1),
                       breaks = seq(0, 1, .1)) +
  year_axis + views_axis +
  theme(legend.title = element_text(), legend.key.height = unit(3, "lines")) +
  labs(x = "", y = "", fill = "Pr(Same-Sex\nRelationships OK)",
       title = "[14.4.e] Predicted probability of thinking same-sex relationships are acceptable",
       subtitle = "Interaction: Political beliefs X survey year")


#### 14.5 Three-Way Interactions ####

# Drop any missing data on model vars
nli <- read_dta("https://tdmize.github.io/data/data/nli_gss.dta") %>%
  zap_missing() %>%
  filter(complete.cases(sameokB, year1976, conviewSS, age, white, male, income,
                        married, college, conserv)) %>%
  mutate(white = as_factor(white), woman = as_factor(woman),
         conserv = factor(conserv, levels = 0:1, labels = c("Not Conserv", "Conservative")))

count(nli, conserv)

# Continuous X Binary X Binary Ex
same_model <- glm(sameokB ~ (year1976 + I(year1976^2)) * white * conserv + age + male +
                    income + married + college, family = binomial, data = nli)

# Predictions for the four race X conservative groups across survey year
group_preds <- avg_predictions(same_model, by = c("year1976", "white", "conserv"),
                               newdata = datagrid(year1976 = seq(0, 40, 2), white = unique,
                                                  conserv = unique,
                                                  grid_type = "counterfactual")) %>%
  mutate(group = paste(white, conserv))

# 14.5.a - Plots of ideal types
ggplot(group_preds, aes(x = year1976, y = estimate, color = group)) +
  geom_line() +
  geom_point() +
  geom_line(aes(y = conf.low), alpha = .4, linetype = "dashed") +
  geom_line(aes(y = conf.high), alpha = .4, linetype = "dashed") +
  scale_x_continuous(breaks = seq(0, 40, 4)) +
  scale_y_continuous(breaks = seq(0, 1, .2), limits = c(0, 1)) +
  theme(legend.position = "bottom") +
  labs(x = "Year (1976 = 0)", y = "Pr(Same-Sex Relationships OK)", color = "",
       title = "[14.5.a] Probability of thinking same-sex relationships are acceptable")

# 14.5.b - small multiples graph: a panel for each group
ggplot(group_preds, aes(x = year1976, y = estimate, color = group)) +
  geom_line(linewidth = 1) +
  geom_line(aes(y = conf.low), linetype = "dashed") +
  geom_line(aes(y = conf.high), linetype = "dashed") +
  facet_wrap(~ group) +
  scale_color_manual(values = c("red3", "gray50", "black", "skyblue"), guide = "none") +
  scale_x_continuous(breaks = seq(0, 40, 4)) +
  scale_y_continuous(breaks = seq(0, 1, .2), limits = c(0, 1)) +
  labs(x = "Year (1976 = 0)", y = "Pr(Same-Sex Relationships OK)",
       title = "[14.5.b] Views of same-sex relationships as acceptable: year * race * conservative")

same_model2 <- glm(sameokB ~ white * woman * conserv + year1976 + I(year1976^2) +
                     age + income + married + college, family = binomial, data = nli)

# See all 8 combinations pred prob
pred_8 <- avg_predictions(same_model2, by = c("white", "woman", "conserv"),
                          newdata = datagrid(white = unique, woman = unique, conserv = unique,
                                             grid_type = "counterfactual"))
pred_8

# 14.5.c - separate panels for each racial group
ggplot(pred_8, aes(x = conserv, y = estimate, fill = woman)) +
  geom_col(width = .5, position = position_dodge(width = .5)) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .15, color = "gray40",
                position = position_dodge(width = .5)) +
  facet_wrap(~ white) +
  scale_y_continuous(breaks = seq(0, .5, .1)) +
  theme(legend.position = "bottom") +
  labs(x = "", y = "Pr(Same-sex relationships OK)", fill = "",
       title = "[14.5.c] Probability of thinking same-sex relationships are acceptable")
