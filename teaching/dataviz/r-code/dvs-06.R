## Data Visualization: 06 - Balance Plots
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/06/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(cobalt)             # balance tables and plots
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 6.1 Balance Plots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
pew <- read_dta("https://tdmize.github.io/data/data/pew16.dta") %>%
  zap_missing() %>%
  mutate(across(c(trump, polparty3, woman, educ, race, religB, region), as_factor)) %>%
  droplevels()

table(pew$trump)
table(pew$polparty3)

# 6.1.a - 2 groups (one set of imbalance statistics)
bal.tab(trump ~ woman + age + educ + race + religB + income + region, data = pew,
        binary = "std", s.d.denom = "pooled")

love.plot(trump ~ woman + age + educ + race + religB + income + region, data = pew,
          binary = "std", s.d.denom = "pooled", abs = FALSE) +
  labs(title = "[6.1.a] Imbalance in Covariates Across Groups of Trump",
       subtitle = "Clinton Voter vs Trump Voter")

# 6.1.b - 3 groups (each compared with Independents)
love.plot(polparty3 ~ woman + age + educ + race + religB + income + region, data = pew,
          binary = "std", s.d.denom = "pooled", abs = FALSE,
          which.treat = "Independent") +
  labs(title = "[6.1.b] Imbalance in Covariates Across Groups of Polparty3")


#### 6.2 Balance Plots/Tests for Experimental Data ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
pmh <- read_dta("https://tdmize.github.io/data/data/pmh_tess.dta") %>%
  zap_missing() %>%
  mutate(across(c(cond, educ, race), as_factor)) %>%
  droplevels()

# 6.2.a - each condition compared with Male Het Past
bal.tab(cond ~ age + educ + race + hhincome, data = pmh,
        binary = "std", s.d.denom = "pooled", which.treat = "Male Het Past")

love.plot(cond ~ age + educ + race + hhincome, data = pmh,
          binary = "std", s.d.denom = "pooled", abs = FALSE,
          which.treat = "Male Het Past") +
  theme(strip.text = element_text(size = 9)) +    # smaller panel titles so they fit
  labs(title = "[6.2.a] Imbalance across randomly assigned experimental conditions")


#### 6.3 Balance Plots for Treatment Effect Models ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
# na.omit( ) keeps the observations with no missing values on the model variables
plp <- read_dta("https://tdmize.github.io/data/data/plp-1_2-merged.dta") %>%
  zap_missing() %>%
  select(workmomM, mid_covid, woman, age, race, employed, married, parent,
         college, income, hetero, relattend, polviews) %>%
  na.omit() %>%
  mutate(across(c(woman, race, employed, married, parent, college, income,
                  hetero, relattend, polviews), as_factor)) %>%
  droplevels()

# Treatment model: probability of being in the mid-COVID sample
ps_model <- glm(mid_covid ~ woman + age + race + employed + married + parent +
                  college + income + hetero + relattend + polviews,
                family = binomial, data = plp)

# Inverse probability weights
plp <- plp %>%
  mutate(ps = fitted(ps_model),
         ipw = ifelse(mid_covid == 1, 1 / ps, 1 / (1 - ps)))

bal.tab(mid_covid ~ woman + age + race + employed + married + parent +
          college + income + hetero + relattend + polviews,
        data = plp, weights = "ipw", binary = "std", s.d.denom = "pooled", un = TRUE)

# 6.3.a - var.order = "unadjusted" sorts by the raw differences
love.plot(mid_covid ~ woman + age + race + employed + married + parent +
            college + income + hetero + relattend + polviews,
          data = plp, weights = "ipw", binary = "std", s.d.denom = "pooled",
          abs = FALSE, var.order = "unadjusted") +
  labs(title = "[6.3.a] Covariate standardized differences in pre- vs mid-COVID samples",
       subtitle = "Raw (unweighted) vs inverse probability weighted data")


#### 6.4 Customizing Your Balance Plot ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
# na.omit( ) keeps the observations with no missing values, including the outcome
mls <- read_dta("https://tdmize.github.io/data/data/mls_gss.dta") %>%
  zap_missing() %>%
  select(L_mentlillB, socdistSS, cntct_tot, female, metro, age, coninc,
         race, region, degree, year) %>%
  na.omit() %>%
  mutate(across(c(L_mentlillB, cntct_tot, female, metro, race, region, degree, year),
                as_factor)) %>%
  droplevels()

# 6.4.a - add features to the plot with ggplot2 functions
love.plot(L_mentlillB ~ cntct_tot + female + metro + age + coninc +
            race + region + degree + year,
          data = mls, binary = "std", s.d.denom = "pooled", abs = FALSE) +
  labs(x = "Standardized Difference",
       title = "[6.4.a] Standardized differences in rates of labeling behavior as a mental illness",
       subtitle = "Positive differences indicate higher rates of labeling as a mental illness")
