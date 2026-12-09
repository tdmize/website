## Data Visualization: 15 - Diagnosing and Modeling Nonlinearities
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/15/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(marginaleffects)    # predictions and marginal effects
library(modelsummary)       # coefficient plots & nice tables
library(splines)            # cubic splines: ns( )
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 15.1 Scatterplot Smoothing ####

jobs <- read_dta("https://tdmize.github.io/data/data/regjob3.dta")
summary(select(jobs, job, phd))

# lowess( ) with f = 0.4 (like bwidth(0.4)); saved for future use
low <- as.data.frame(lowess(jobs$phd, jobs$job, f = .4))

# 15.1.a
ggplot(jobs, aes(x = phd, y = job)) +
  geom_point() +
  geom_line(data = low, aes(x = x, y = y)) +
  labs(x = "Prestige of PhD department", y = "Prestige of first job",
       title = "[15.1.a] Relationship between PhD department prestige and 1st job prestige",
       subtitle = "With lowess smoothed line")

# Try a few parametric models: phd, then adding phd^2, phd^3, and phd^4
job1 <- lm(job ~ phd, data = jobs)
job2 <- lm(job ~ poly(phd, 2, raw = TRUE), data = jobs)
job3 <- lm(job ~ poly(phd, 3, raw = TRUE), data = jobs)
job4 <- lm(job ~ poly(phd, 4, raw = TRUE), data = jobs)

modelsummary(list(job1, job2, job3, job4), stars = c("*" = .05, "**" = .01, "***" = .001),
             fmt = 3, gof_map = c("nobs", "r.squared"),
             title = "Prestige of first job by prestige of PhD")

# Predictions from the linear and phd^4 models, plus the lowess line
fits <- bind_rows(
  "Lowess"            = data.frame(phd = low$x, estimate = low$y),
  "Phd Regression"    = predictions(job1, newdata = datagrid(phd = seq(1, 5, .1))),
  "Phd^4 Regression"  = predictions(job4, newdata = datagrid(phd = seq(1, 5, .1))),
  .id = "model")

# 15.1.b - Comparison of various approaches
ggplot(fits, aes(x = phd, y = estimate, color = model)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(breaks = 1:5, limits = c(1, 5)) +
  labs(x = "Prestige of PhD department", y = "Prestige of first job", color = "",
       title = "[15.1.b] Comparison of Predictions from Lowess and Parametric Regression")


#### 15.2 Binned Scatterplots ####
# This page uses restricted-access data (the HILDA survey), so its code is commented out

# hilda <- read_dta("RaRc-03-analysis.dta")
#
# # 15.2.a
# ggplot(hilda, aes(x = age, y = PHscale)) +
#   geom_jitter(width = 3, height = 3) +
#   labs(x = "Age", y = "Physical health scale",
#        title = "[15.2.a] Relationship between age and physical health (N = 242,933)")

# # 15.2.b - Binned scatterplot: mean of physical health in 20 bins of age
# ggplot(hilda, aes(x = age, y = PHscale)) +
#   stat_summary_bin(fun = mean, bins = 20, geom = "point", size = 3) +
#   labs(x = "Age", y = "Physical health scale",
#        title = "[15.2.b] Binned scatterplot for physical health by age")

# # 15.2.c - Add a linear fit line
# ggplot(hilda, aes(x = age, y = PHscale)) +
#   stat_summary_bin(fun = mean, bins = 20, geom = "point", size = 3) +
#   geom_smooth(method = "lm", se = FALSE) +
#   labs(x = "Age", y = "Physical health scale",
#        title = "[15.2.c] Binned scatterplot for physical health by age")

# # 15.2.d - Try a quadratic line fit
# ggplot(hilda, aes(x = age, y = PHscale)) +
#   stat_summary_bin(fun = mean, bins = 20, geom = "point", size = 3) +
#   geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE) +
#   labs(x = "Age", y = "Physical health scale",
#        title = "[15.2.d] Binned scatterplot for physical health by age",
#        subtitle = "Including a quadratic line fit")


#### 15.3 Treating a Continuous or Ordinal IV as Nominal ####

ah4 <- read_dta("https://tdmize.github.io/data/data/cda_ah4.dta") %>%
  zap_missing() %>%
  mutate(race = as_factor(race)) %>%
  droplevels()

# 15.3.a - Treat a continuous var as nominal with factor( )
nom_model <- lm(masterySS ~ factor(role) + age + income + race + exercisSS, data = ah4)

# Save predictions for later use
#   (as.numeric(as.character( )) turns role back into a number for the x-axis)
prs_nom <- avg_predictions(nom_model, by = "role",
                           newdata = datagrid(role = 0:10, grid_type = "counterfactual")) %>%
  mutate(role = as.numeric(as.character(role)))

ggplot(prs_nom, aes(x = role, y = estimate)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .2) +
  scale_x_continuous(breaks = 0:10) +
  labs(x = "Number of social roles", y = "Mastery",
       title = "[15.3.a] Predicted mastery levels based on # of social roles held")

# 15.3.b - Looks like a role^2 based on last graph; try
sq_model <- lm(masterySS ~ poly(role, 2, raw = TRUE) + age + income + race + exercisSS,
               data = ah4)

prs_sq <- avg_predictions(sq_model, by = "role",
                          newdata = datagrid(role = 0:10, grid_type = "counterfactual"))

ggplot(prs_sq, aes(x = role, y = estimate)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .2) +
  scale_x_continuous(breaks = 0:10) +
  labs(x = "Number of social roles", y = "Mastery",
       title = "[15.3.b] Predicted mastery levels based on # of social roles held",
       subtitle = "roles and roles squared included in model")

# 15.3.c - Combine predictions into one graph for comparison
both_preds <- bind_rows("Categorical Model" = prs_nom, "Roles^2 Model" = prs_sq,
                        .id = "model")

ggplot(both_preds, aes(x = role, y = estimate, color = model)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .2) +
  scale_x_continuous(breaks = 0:10) +
  theme(legend.position = "bottom") +
  labs(x = "Number of Social Roles", y = "Mastery", color = "",
       title = "[15.3.c] Comparison of Predictions for Various Functional Forms of Roles")

gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(!is.na(freespchSS), !is.na(edyrs))

summary(select(gss, freespchSS, edyrs))

# 15.3.d - plot smoothed relationship
ggplot(gss, aes(x = edyrs, y = freespchSS)) +
  geom_jitter(width = .3, height = .02, alpha = .1) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), color = "red3") +  # smoothed line + CI
  scale_x_continuous(breaks = seq(0, 20, 2)) +
  labs(x = "Educational years completed", y = "Support for free speech",
       title = "[15.3.d] Smoothed relationship of education and support for free speech rights")

# 15.3.e - Treat edyrs as nominal to assess functional form; then try edyrs, edyrs^2, edyrs^3
ed_nom <- lm(freespchSS ~ factor(edyrs), data = gss)
ed1    <- lm(freespchSS ~ edyrs, data = gss)
ed2    <- lm(freespchSS ~ poly(edyrs, 2, raw = TRUE), data = gss)
ed3    <- lm(freespchSS ~ poly(edyrs, 3, raw = TRUE), data = gss)

# Compare predictions from each model
ed_preds <- bind_rows(
  "Categorical Model" = predictions(ed_nom, newdata = datagrid(edyrs = 0:20)) %>%
    mutate(edyrs = as.numeric(as.character(edyrs))),
  "edyrs^1 Model"     = predictions(ed1, newdata = datagrid(edyrs = 0:20)),
  "edyrs^2 Model"     = predictions(ed2, newdata = datagrid(edyrs = 0:20)),
  "edyrs^3 Model"     = predictions(ed3, newdata = datagrid(edyrs = 0:20)),
  .id = "model")

ggplot(ed_preds, aes(x = edyrs, y = estimate, color = model)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .2) +
  scale_x_continuous(breaks = seq(0, 20, 2)) +
  theme(legend.position = "bottom") +
  labs(x = "Educational years completed", y = "Support for free speech", color = "",
       title = "[15.3.e] Comparison of Predictions for Various Functional Forms of Educ. Years")

modelsummary(list(ed_nom, ed1, ed2, ed3), stars = c("*" = .05, "**" = .01, "***" = .001),
             fmt = 3, gof_map = c("nobs", "r.squared", "bic"),
             title = "Support for free speech by education in years")


#### 15.4 Ordinal Independent Variables ####

# 2020 US Election Data
anes <- read_dta("https://tdmize.github.io/data/data/cda_anes.dta") %>%
  zap_missing() %>%
  filter(complete.cases(vote_trump, age, hhincome, woman, lgb, race4, educ,
                        relimport, wrongtrack)) %>%
  mutate(woman = as_factor(woman), lgb = as_factor(lgb), race4 = as_factor(race4),
         wrongtrack = as_factor(wrongtrack),
         educ = as.numeric(educ), relimport = as.numeric(relimport)) %>%
  droplevels()

count(anes, vote_trump)
count(anes, educ)
count(anes, relimport)

# Compare continuous vs nominal specification of relimport: nominal first
nom_rel <- glm(vote_trump ~ factor(educ) + factor(relimport) + age + hhincome + woman +
                 lgb + race4 + wrongtrack, family = binomial, data = anes)
summary(nom_rel)

# 15.4.a - ordinal IV as nominal
#   (as.numeric(as.character( )) turns relimport back into a number for the x-axis)
pr_rel_nom <- avg_predictions(nom_rel, by = "relimport",
                              newdata = datagrid(relimport = 1:5,
                                                 grid_type = "counterfactual")) %>%
  mutate(relimport = as.numeric(as.character(relimport)))

ggplot(pr_rel_nom, aes(x = relimport, y = estimate)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .1) +
  scale_x_continuous(breaks = 1:5,
                     labels = c("Ext. Important", "Very Important", "Moderately Important",
                                "A Little Important", "Not Important")) +
  labs(x = "", y = "Pr(Vote Trump)",
       title = "[15.4.a] Pr(support trump) by importance of religion -- Nominal specification of religiosity")

# ordinal IV as continuous
con_rel <- glm(vote_trump ~ relimport + factor(educ) + age + hhincome + woman +
                 lgb + race4 + wrongtrack, family = binomial, data = anes)
summary(con_rel)

# Likelihood ratio test and information criteria
anova(con_rel, nom_rel, test = "Chisq")
AIC(nom_rel, con_rel)
BIC(nom_rel, con_rel)

# Predictions from the continuous specification for comparison
pr_rel_con <- avg_predictions(con_rel, by = "relimport",
                              newdata = datagrid(relimport = 1:5,
                                                 grid_type = "counterfactual"))

# 15.4.b - combine two sets of predictions into one graph
bind_rows("Nominal spec." = pr_rel_nom, "Continuous spec." = pr_rel_con, .id = "spec") %>%
  mutate(spec = factor(spec, levels = c("Nominal spec.", "Continuous spec."))) %>%
  ggplot(aes(x = relimport, y = estimate, color = spec)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .1) +
  scale_x_continuous(breaks = 1:5,
                     labels = c("E. Important", "V. Important", "Mod. Important",
                                "Little Important", "Not Important")) +
  labs(x = "", y = "Pr(support Trump)", color = "",
       title = "[15.4.b] Pr(support Trump) by importance of religion - comparing IV specifications")

# Compare continuous vs nominal specification of educ: the nominal model is nom_rel above
# 15.4.c - ordinal IV as nominal
pr_ed_nom <- avg_predictions(nom_rel, by = "educ",
                             newdata = datagrid(educ = 1:5, grid_type = "counterfactual")) %>%
  mutate(educ = as.numeric(as.character(educ)))

ggplot(pr_ed_nom, aes(x = educ, y = estimate)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .1) +
  scale_x_continuous(breaks = 1:5, labels = c("< High School", "High School", "Some College",
                                              "College Degree", "Grad+")) +
  labs(x = "", y = "Pr(Vote Trump)",
       title = "[15.4.c] Pr(support trump) by educational attainment -- Nominal specification of education")

# ordinal IV as continuous
con_educ <- glm(vote_trump ~ educ + factor(relimport) + age + hhincome + woman +
                  lgb + race4 + wrongtrack, family = binomial, data = anes)
summary(con_educ)

anova(con_educ, nom_rel, test = "Chisq")
AIC(nom_rel, con_educ)
BIC(nom_rel, con_educ)

pr_ed_con <- avg_predictions(con_educ, by = "educ",
                             newdata = datagrid(educ = 1:5, grid_type = "counterfactual"))

# 15.4.d - combine two sets of predictions into one graph
bind_rows("Nominal spec." = pr_ed_nom, "Continuous spec." = pr_ed_con, .id = "spec") %>%
  mutate(spec = factor(spec, levels = c("Nominal spec.", "Continuous spec."))) %>%
  ggplot(aes(x = educ, y = estimate, color = spec)) +
  geom_line() +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .1) +
  scale_x_continuous(breaks = 1:5, labels = c("< High School", "High School", "Some College",
                                              "College Degree", "Grad+")) +
  labs(x = "", y = "Pr(support Trump)", color = "",
       title = "[15.4.d] Pr(support Trump) by educational attainment - comparing IV specifications")


#### 15.5 Splines ####

gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(!is.na(samesexop), !is.na(year)) %>%
  mutate(samesexop = as.numeric(samesexop))

# 15.5.a - smoothed line with its CI (gam smoother from the mgcv package, which comes with R)
ggplot(gss, aes(x = year, y = samesexop)) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), color = "red3") +
  scale_x_continuous(breaks = seq(1974, 2018, 4)) +
  scale_y_continuous(breaks = 1:4, limits = c(1, 4)) +
  labs(x = "Year", y = "Support for same-gender relationships",
       title = "[15.5.a] Change in supportive attitudes toward same-gender relationships from 1972 to 2020",
       subtitle = "Smoothed line")

# Spline variables with knots at 1990, 1996, and 2006 (like mkspline)
gss <- gss %>%
  mutate(year_lt90  = pmin(year, 1990),                    # year, up to 1990
         year_90_96 = pmax(pmin(year, 1996) - 1990, 0),    # years past 1990, up to 1996
         year_96_06 = pmax(pmin(year, 2006) - 1996, 0),    # years past 1996, up to 2006
         year_06_18 = pmax(year - 2006, 0))                # years past 2006

summary(select(gss, starts_with("year")))

splinemod <- lm(samesexop ~ year_lt90 + year_90_96 + year_96_06 + year_06_18, data = gss)
summary(splinemod)

modelsummary(splinemod, stars = c("*" = .05, "**" = .01, "***" = .001), fmt = 3,
             gof_map = "nobs",
             title = "Spline regression model for opinion of same-gender relationships")

# 15.5.b - average prediction for each year of the survey
spline_preds <- avg_predictions(splinemod, by = "year")

ggplot(spline_preds, aes(x = year, y = estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "gray85") +
  geom_line(color = "red3") +
  scale_x_continuous(breaks = seq(1974, 2018, 4)) +
  scale_y_continuous(breaks = 1:4, limits = c(1, 4)) +
  labs(x = "Year of survey", y = "Support for same-gender relationships",
       title = "[15.5.b] Support for same-gender relationships - GSS 1973 - 2018",
       subtitle = "Regression splines with knots at 1990, 1996, and 2006")

# Natural (restricted) cubic splines: df = 4 places 5 knots at quantiles of year
cubicmod <- lm(samesexop ~ ns(year, df = 4), data = gss)
summary(cubicmod)

cubic_preds <- predictions(cubicmod, newdata = datagrid(year = 1973:2021))

# 15.5.c
ggplot(cubic_preds, aes(x = year, y = estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), fill = "gray85") +
  geom_line(color = "red3") +
  scale_x_continuous(breaks = seq(1974, 2018, 4)) +
  scale_y_continuous(breaks = 1:4, limits = c(1, 4)) +
  labs(x = "Year of survey", y = "Support for same-gender relationships",
       title = "[15.5.c] Support for same-gender relationships - GSS 1973 - 2018",
       subtitle = "Restricted cubic splines with 5 knots")
