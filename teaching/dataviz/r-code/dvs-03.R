## Data Visualization: 03 - Transforming Distributions
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/03/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 3.1 Choosing the Right Transformation ####

# Add Health Wave 4 Data
ah4 <- read_dta("https://tdmize.github.io/data/data/cda_ah4.dta")

# 3.1.a
ggplot(ah4, aes(x = height)) +
  geom_density() +
  labs(x = "Height in inches", y = "Density",
       title = "[3.1.a] Distribution of height of young adults (mean age = 28)")

# The nine transformations that Stata's gladder uses, stacked into one dataset
ladder <- function(x) {
  x <- x[!is.na(x)]
  bind_rows(data.frame(power = "cubic",    value = x^3),
            data.frame(power = "square",   value = x^2),
            data.frame(power = "identity", value = x),
            data.frame(power = "sqrt",     value = sqrt(x)),
            data.frame(power = "log",      value = log(x)),
            data.frame(power = "1/sqrt",   value = 1/sqrt(x)),
            data.frame(power = "inverse",  value = 1/x),
            data.frame(power = "1/square", value = 1/x^2),
            data.frame(power = "1/cubic",  value = 1/x^3)) %>%
    mutate(power = factor(power, levels = unique(power)))
}

# Histograms of each transformation with a normal curve overlaid
gladder <- function(x, xtitle, title) {
  lad <- ladder(x)
  curves <- lad %>%
    group_by(power) %>%
    reframe(m = mean(value), s = sd(value),
            value = seq(min(value), max(value), length.out = 100)) %>%
    mutate(density = dnorm(value, m, s))
  ggplot(lad, aes(x = value)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = NA, color = "gray20") +
    geom_line(data = curves, aes(y = density), color = cleanplots_colors("red")) +
    facet_wrap(~ power, scales = "free") +
    theme(axis.text = element_blank()) +
    labs(x = xtitle, y = "Density", title = title)
}

# 3.1.b - examine possible transformations
gladder(ah4$height, "Height in inches",
        "[3.1.b] Distributions of Possible Transformations of Height")

# 3.1.c - quantile-normal plot of each transformation
ggplot(ladder(ah4$height), aes(sample = value)) +
  stat_qq(shape = 1, size = 1) +
  stat_qq_line(color = cleanplots_colors("red")) +
  facet_wrap(~ power, scales = "free") +
  theme(axis.text = element_blank()) +
  labs(x = "Inverse Normal", y = "Height in inches",
       title = "[3.1.c] Quantile-Normal Plots for Possible Transformations of Height")


#### 3.2 Additional Examples of Transformations ####

# Add Health Wave 4 Data
ah4 <- read_dta("https://tdmize.github.io/data/data/cda_ah4.dta")

# 3.2.a
ggplot(ah4, aes(x = wages)) +
  geom_density() +
  labs(x = "Hourly Wages", y = "Density",
       title = "[3.2.a] Distribution of Hourly Wages")

# The nine transformations that Stata's gladder uses, stacked into one dataset
ladder <- function(x) {
  x <- x[!is.na(x)]
  bind_rows(data.frame(power = "cubic",    value = x^3),
            data.frame(power = "square",   value = x^2),
            data.frame(power = "identity", value = x),
            data.frame(power = "sqrt",     value = sqrt(x)),
            data.frame(power = "log",      value = log(x)),
            data.frame(power = "1/sqrt",   value = 1/sqrt(x)),
            data.frame(power = "inverse",  value = 1/x),
            data.frame(power = "1/square", value = 1/x^2),
            data.frame(power = "1/cubic",  value = 1/x^3)) %>%
    mutate(power = factor(power, levels = unique(power)))
}

# Histograms of each transformation with a normal curve overlaid
gladder <- function(x, xtitle, title) {
  lad <- ladder(x)
  curves <- lad %>%
    group_by(power) %>%
    reframe(m = mean(value), s = sd(value),
            value = seq(min(value), max(value), length.out = 100)) %>%
    mutate(density = dnorm(value, m, s))
  ggplot(lad, aes(x = value)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = NA, color = "gray20") +
    geom_line(data = curves, aes(y = density), color = cleanplots_colors("red")) +
    facet_wrap(~ power, scales = "free") +
    theme(axis.text = element_blank()) +
    labs(x = xtitle, y = "Density", title = title)
}

# 3.2.b - examine possible transformations
gladder(ah4$wages, "Hourly Wages",
        "[3.2.b] Distributions of Possible Transformations of Wages")

# 3.2.c - quantile-normal plot of each transformation
ggplot(ladder(ah4$wages), aes(sample = value)) +
  stat_qq(shape = 1, size = 1) +
  stat_qq_line(color = cleanplots_colors("red")) +
  facet_wrap(~ power, scales = "free") +
  theme(axis.text = element_blank()) +
  labs(x = "Inverse Normal", y = "Hourly Wages",
       title = "[3.2.c] Quantile-Normal Plots for Possible Transformations of Wages")

# B/c of zeroes want to add a constant to start at one
ah4$exercisSS1 <- ah4$exercisSS + 1

# 3.3.a - Count variable of exercise/activity count
ggplot(ah4, aes(x = exercisSS)) +
  geom_histogram(aes(y = after_stat(count / sum(count) * 100)), binwidth = 1,
                 fill = NA, color = "gray20") +
  labs(x = "Exercise Activity Scale Times Active in Wk", y = "Percent",
       title = "[3.3.a] Distribution of count of exercise/activity in last week")

# 3.3.b - Possible transformations
gladder(ah4$exercisSS1, "Exercise Activity Scale Times Active in Wk + 1",
        "[3.3.b] Distributions of Possible Transformations of Exercise Count")
