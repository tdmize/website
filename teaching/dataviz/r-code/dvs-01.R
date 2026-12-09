## Data Visualization: 01 - Introduction
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/01/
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


#### 1.1 Why Visualize Data? ####

# Simulate data to show linear regression interaction
set.seed(30004)
sim <- data.frame(x1 = rnorm(2000), e = rnorm(2000)) %>%
  mutate(x2 = 0.2*x1 + sqrt(1 - 0.2^2)*e,    # small correlation with x1
         b  = rep(c(0, 1), each = 1000),
         c  = rnorm(2000, 0, 40),
         y  = 30 - 1*c + 2*b + 1*c*b + 4*x1 - 6*x2 + rnorm(2000, 0, 80),
         b  = factor(b, labels = c("b=0", "b=1")))

m1 <- lm(y ~ b * c, data = sim)
m2 <- lm(y ~ b * c + x1, data = sim)
m3 <- lm(y ~ b * c + x2, data = sim)
m4 <- lm(y ~ b * c + x1 + x2, data = sim)

modelsummary(list(m1, m2, m3, m4), stars = TRUE, fmt = 2, gof_map = "nobs",
             title = "Linear Regression Results - b*c Interaction")

# 1.1.a
# Average predictions across c for b = 0 and b = 1 (like Stata's margins)
plot_predictions(m4, by = c("c", "b"),
                 newdata = datagrid(c = seq(-150, 150, 5), b = unique,
                                    grid_type = "counterfactual")) +
  geom_rug(data = sim, aes(x = c), sides = "b", alpha = 0.3, inherit.aes = FALSE) +
  geom_hline(yintercept = 0) + geom_vline(xintercept = 0) +
  scale_x_continuous(breaks = seq(-100, 100, 25)) +
  scale_y_continuous(breaks = seq(-150, 150, 50)) +
  labs(x = "Continuous Independent Variable", y = "Prediction",
       color = "", fill = "",
       title = "[1.1.a] Predictions from Linear Regression Model That Includes b*c Product Term")

# Simulate data to show binary logit interaction
set.seed(30004)
sim2 <- data.frame(x1 = rnorm(2000), e = rnorm(2000)) %>%
  mutate(x2 = 0.2*x1 + sqrt(1 - 0.2^2)*e,    # small correlation with x1
         b  = rep(c(0, 1), each = 1000),
         c  = rnorm(2000, 6, 1.2),
         y  = rbinom(2000, 1, plogis(3 + 0.2*c - 6*b + 0.3*c*b + .1*x1 - .2*x2)),
         b  = factor(b, labels = c("b=0", "b=1")))

m1 <- glm(y ~ b * c, family = binomial, data = sim2)
m2 <- glm(y ~ b * c + x1, family = binomial, data = sim2)
m3 <- glm(y ~ b * c + x2, family = binomial, data = sim2)
m4 <- glm(y ~ b * c + x1 + x2, family = binomial, data = sim2)

modelsummary(list(m1, m2, m3, m4), stars = TRUE, fmt = 2, gof_map = "nobs",
             title = "Logistic Regression Results - b*c Interaction Effect")

# 1.1.b
plot_predictions(m4, by = c("c", "b"),
                 newdata = datagrid(c = seq(1, 10, .5), b = unique,
                                    grid_type = "counterfactual")) +
  geom_rug(data = sim2, aes(x = c), sides = "b", alpha = 0.3, inherit.aes = FALSE) +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  labs(x = "Continuous Independent Variable", y = "Predicted Probability",
       color = "", fill = "",
       title = "[1.1.b] Predicted Probabilities From Binary Logit Model That Includes c*b Product Term")

anscombe <- read_dta("https://tdmize.github.io/data/data/anscombe.dta")

datasummary(Ya + Yb + Yc + Yd + Xabc + Xd ~ Mean + SD + Min + Max,
            data = anscombe, fmt = 2)

amod1 <- lm(Ya ~ Xabc, data = anscombe)
amod2 <- lm(Yb ~ Xabc, data = anscombe)
amod3 <- lm(Yc ~ Xabc, data = anscombe)
amod4 <- lm(Yd ~ Xd,   data = anscombe)

modelsummary(list("Ya" = amod1, "Yb" = amod2, "Yc" = amod3, "Yd" = amod4),
             stars = TRUE, fmt = 2, gof_map = "nobs",
             title = "Linear Regression Estimates")

# 1.2.a
ggplot(anscombe) +
  geom_point(aes(x = Xabc, y = Ya, color = "Ya"), size = 3) +
  geom_point(aes(x = Xabc, y = Yb, color = "Yb"), size = 3) +
  geom_point(aes(x = Xabc, y = Yc, color = "Yc"), size = 3) +
  geom_point(aes(x = Xd,   y = Yd, color = "Yd"), size = 3) +
  scale_x_continuous(breaks = seq(0, 20, 5), limits = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 15, 5), limits = c(0, 15)) +
  labs(x = "X", y = "Y", color = "",
       title = "[1.2.a] Anscombe's Quartet - All y & x Variables Have Same Mean and SD")

# 1.2.b - geom_line( ) connects the points from left to right
ggplot(anscombe) +
  geom_point(aes(x = Xabc, y = Ya, color = "Ya"), size = 3) +
  geom_line( aes(x = Xabc, y = Ya, color = "Ya")) +
  geom_point(aes(x = Xabc, y = Yb, color = "Yb"), size = 3) +
  geom_line( aes(x = Xabc, y = Yb, color = "Yb")) +
  geom_point(aes(x = Xabc, y = Yc, color = "Yc"), size = 3) +
  geom_line( aes(x = Xabc, y = Yc, color = "Yc")) +
  geom_point(aes(x = Xd,   y = Yd, color = "Yd"), size = 3) +
  scale_x_continuous(breaks = seq(0, 20, 5), limits = c(0, 20)) +
  scale_y_continuous(breaks = seq(0, 15, 5), limits = c(0, 15)) +
  labs(x = "X", y = "Y", color = "",
       title = "[1.2.b] Anscombe's Quartet - All y & x Variables Have Same Mean and SD")
