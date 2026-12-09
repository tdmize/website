## Data Visualization: 09 - General Advice for Effective Graphs
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/09/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(marginaleffects)    # predictions and marginal effects
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 9.2 Should Your Y-Axis Always Start at Zero? ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
ah4 <- read_dta("https://tdmize.github.io/data/data/addhealth4.dta") %>%
  zap_missing() %>%
  filter(employed == 1) %>%
  mutate(educ = as_factor(educ))

summary(ah4$wages)
quantile(ah4$wages, c(.05, .10, .25, .50, .75, .90, .95), na.rm = TRUE)

# Regression without a constant: one coefficient (mean) per education level
wage_model <- lm(wages ~ 0 + educ, data = ah4)
summary(wage_model)

# Predicted wages for each education level, with 95% CIs
wage_preds <- avg_predictions(wage_model, by = "educ")
wage_preds

# 9.2.a - y-axis covers the range of observed wages
ggplot(wage_preds, aes(x = educ, y = estimate)) +
  geom_point(size = 3) +
  scale_y_continuous(breaks = seq(0, 500, 50), limits = c(0, 500)) +
  labs(x = "", y = "Hourly Wages in $",
       title = "[9.2.a] Predicted Hourly Wages Based on Educational Attainment",
       subtitle = "y-axis range = range of observed values in data")

# 9.2.b - y-axis covers the 10th to 90th percentile
ggplot(wage_preds, aes(x = educ, y = estimate)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high)) +
  scale_y_continuous(breaks = seq(5, 30, 5)) +
  coord_cartesian(ylim = c(5, 30)) +
  labs(x = "", y = "Hourly Wages in $",
       title = "[9.2.b] Predicted Hourly Wages Based on Educational Attainment",
       subtitle = "y-axis range = 10th to 90th percentile of observed values in data")

# 9.2.c - y-axis covers the 5th to 95th percentile
ggplot(wage_preds, aes(x = educ, y = estimate)) +
  geom_pointrange(aes(ymin = conf.low, ymax = conf.high)) +
  scale_y_continuous(breaks = seq(0, 40, 5)) +
  coord_cartesian(ylim = c(0, 40)) +
  labs(x = "", y = "Hourly Wages in $",
       title = "[9.2.c] Predicted Hourly Wages Based on Educational Attainment",
       subtitle = "y-axis range = 5th to 95th percentile of observed values in data")

# World Values Survey 7 Data
wvs <- read_dta("https://tdmize.github.io/data/data/cda_wvs7.dta") %>%
  mutate(country = as_factor(country))

# Trust scale: the sum of the six items, reversed so higher #s = more trust
wvs <- wvs %>%
  mutate(trustSS = rowSums(across(c(trustfam, trustfrnd, trustneigh, truststrang,
                                    trustorel, trustonat)), na.rm = TRUE),
         trustSS = max(trustSS) - trustSS)

# 9.2.d - distribution of trust scale
ggplot(wvs, aes(x = trustSS)) +
  geom_histogram(aes(y = after_stat(count / sum(count) * 100)), binwidth = 1,
                 fill = NA, color = "gray20") +
  scale_x_continuous(breaks = seq(0, 24, 4)) +
  labs(x = "Trust in others scale", y = "Percent",
       title = "[9.2.d] Distribution of trust in others scale")

# all min, max, and means, by country
wvs %>%
  group_by(country) %>%
  summarise(min = min(trustSS), mean = mean(trustSS), max = max(trustSS)) %>%
  print(n = Inf)

# Country means of trust with 95% CIs, for countries with a democracy score
country_trust <- wvs %>%
  filter(!is.na(demoscore)) %>%
  group_by(country) %>%
  summarise(mean = mean(trustSS), se = sd(trustSS) / sqrt(n()),
            demoscore = first(demoscore)) %>%
  mutate(lower = mean - 1.96 * se, upper = mean + 1.96 * se)

# 9.2.e - country averages; reorder( ) sorts the countries by their mean
ggplot(country_trust, aes(x = mean, y = reorder(country, -mean))) +
  geom_pointrange(aes(xmin = lower, xmax = upper), size = .2) +
  scale_x_continuous(breaks = seq(0, 24, 4), limits = c(0, 24)) +
  theme(axis.text.y = element_text(size = 5)) +
  labs(x = "Trust in others (country mean)", y = "",
       title = "[9.2.e] Average trust in others across 87 countries")

# 9.2.f - democracy score of each country
ggplot(country_trust, aes(x = demoscore, y = reorder(country, -demoscore))) +
  geom_point(color = "purple") +
  scale_x_continuous(breaks = 0:10, limits = c(0, 10)) +
  theme(axis.text.y = element_text(size = 5)) +
  labs(x = "Democracy score", y = "",
       title = "[9.2.f] Democracy score of 87 countries")

# Predict trust with democracy score of country (4th-order polynomial)
trust_model <- lm(trustSS ~ poly(demoscore, 4, raw = TRUE), data = wvs)

# Predictions at democracy scores 1 to 10, with standard errors clustered by country
trust_preds <- predictions(trust_model, newdata = datagrid(demoscore = 1:10),
                           vcov = ~country)
trust_preds

# 9.2.g - y-axis is full range in individual data
ggplot(trust_preds, aes(x = demoscore, y = estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = .2) +
  geom_line() +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(breaks = seq(0, 24, 4)) +
  coord_cartesian(ylim = c(0, 24)) +
  labs(x = "Democracy score of country", y = "Trust in others",
       title = "[9.2.g] Trust in others based on democraticness of country",
       subtitle = "y-axis covers full range in individual data")

# 9.2.h - y-axis is range of country means
ggplot(trust_preds, aes(x = demoscore, y = estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = .2) +
  geom_line() +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(breaks = 7:15) +
  coord_cartesian(ylim = c(7, 15))     # zooms in without dropping data +
  labs(x = "Democracy score of country", y = "Trust in others",
       title = "[9.2.h] Trust in others based on democraticness of country",
       subtitle = "y-axis covers range of country means")

# 9.2.i - y-axis is 5th to 95th percentile in individual level data
ggplot(trust_preds, aes(x = demoscore, y = estimate)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = .2) +
  geom_line() +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(breaks = 5:16) +
  coord_cartesian(ylim = c(5, 16)) +
  labs(x = "Democracy score of country", y = "Trust in others",
       title = "[9.2.i] Trust in others based on democraticness of country",
       subtitle = "y-axis covers 5th to 95th percentile of individual data")


#### 9.5 General Advice: Color ####

# Mize 2025 SPQ data on stereotypes; means by experimental condition
cgr <- read_dta("https://tdmize.github.io/data/data/cgr.dta")
cgr_means <- cgr %>%
  filter(ordcond == 2) %>%
  mutate(cond = as_factor(cond)) %>%
  droplevels() %>%
  group_by(cond) %>%
  summarise(compSS = mean(compSS, na.rm = TRUE), warmSS = mean(warmSS, na.rm = TRUE))
cgr_means

# 9.5.a - discrete color for each marker
ggplot(cgr_means, aes(x = compSS, y = warmSS, color = cond)) +
  geom_point(size = 3) +
  scale_color_hue() +
  scale_x_continuous(breaks = 3:7, limits = c(3, 7)) +
  scale_y_continuous(breaks = 3:7, limits = c(3, 7)) +
  labs(x = "Competence", y = "Warmth", color = "",
       title = "[9.5.a] Warmth and competence stereotypes of gender X racial-ethnic groups")

# 9.5.b - directly labelled markers
ggplot(cgr_means, aes(x = compSS, y = warmSS)) +
  geom_point(color = cleanplots_colors("red")) +
  geom_text(aes(label = cond), size = 3, hjust = -0.1) +
  scale_x_continuous(breaks = 3:7, limits = c(3, 7)) +
  scale_y_continuous(breaks = 3:7, limits = c(3, 7)) +
  labs(x = "Competence", y = "Warmth",
       title = "[9.5.b] Warmth and competence stereotypes of gender X racial-ethnic groups")

# 9.5.c - show the ColorBrewer palettes available in R
RColorBrewer::display.brewer.all()

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(!is.na(degree)) %>%
  mutate(degree = as_factor(degree)) %>%
  droplevels()

# Custom (Purdue) colors via RGB values
purdue <- c(rgb(207, 185, 145, maxColorValue = 255),   # Boilermaker Gold
            rgb(  0,   0,   0, maxColorValue = 255),   # Black
            rgb(221, 185,  69, maxColorValue = 255),   # Field
            rgb( 85,  89,  96, maxColorValue = 255),   # Steel
            rgb(235, 217, 159, maxColorValue = 255))   # Dust

# 9.5.e - specify custom (Purdue) colors via RGB values
ggplot(gss, aes(x = degree, fill = degree)) +
  geom_bar(aes(y = after_stat(count / sum(count) * 100))) +
  scale_fill_manual(values = purdue) +
  labs(x = "", y = "Percent", fill = "",
       title = "[9.5.e] Using custom RGB values for colors (Purdue colors)")

# 9.5.d - show an ordinal color scheme (scales::show_col( ) draws the colors)
scales::show_col(RColorBrewer::brewer.pal(9, "Purples"))

# 9.5.f - save the colors in an object for use
purples <- RColorBrewer::brewer.pal(9, "Purples")
purples

# use the saved colors: the 2nd, 4th, 6th, 8th, and 9th purples
ggplot(gss, aes(x = degree, fill = degree)) +
  geom_bar(aes(y = after_stat(count / sum(count) * 100))) +
  scale_fill_manual(values = purples[c(2, 4, 6, 8, 9)]) +
  labs(x = "", y = "Percent", fill = "",
       title = "[9.5.f] Using saved colors for an ordinal color scheme")

# 9.5.g - bar chart with colors patterned on the fee change
fees <- read_dta("https://tdmize.github.io/data/data/feechanges.dta") %>%
  mutate(id = as_factor(id))

# oob = scales::squish gives values beyond -75 or 75 the end colors
ggplot(fees, aes(x = FEE_CHANGE, y = id, fill = FEE_CHANGE)) +
  geom_col(width = .9) +
  scale_fill_gradient(low = "red", high = "blue", limits = c(-75, 75),
                      oob = scales::squish, guide = "none") +
  scale_x_continuous(breaks = seq(-75, 125, 25)) +
  theme(axis.text.y = element_text(size = 7)) +
  labs(x = "[9.5.g] Change in student fees (%)", y = "")

# Stata's example dataset nhanes2 (what webuse loads)
nhanes <- read_dta("https://www.stata-press.com/data/r18/nhanes2.dta")

# 9.5.h - BMI categories made with cut( )
nhanes <- nhanes %>%
  mutate(bmi_cat = cut(bmi, breaks = c(-Inf, 18.4, 24.9, 29.9, 34.9, 39.9, Inf),
                       labels = c("Under 18.5", "18.5 to 24.9", "25 to 29.9",
                                  "30 to 34.9", "35 to 39.9", "40 and over")))

ggplot(nhanes, aes(x = weight, y = height, color = bmi_cat)) +
  geom_point(size = .8) +
  scale_color_viridis_d() +
  labs(x = "Weight (kg)", y = "Height (cm)", color = "BMI",
       title = "[9.5.h] BMI categories shown by weight and height") +
  theme(legend.title = element_text())

# 9.5.i - Use a 3rd variable for coloring (not very effective)
nhanes <- nhanes %>%
  mutate(age_cat = cut(age, breaks = c(-Inf, 30, 40, 50, 60, Inf), right = FALSE,
                       labels = c("Under 30", "30 to 39", "40 to 49",
                                  "50 to 59", "60 and over")))

ggplot(nhanes, aes(x = weight, y = height, color = age_cat)) +
  geom_point(size = .8) +
  scale_color_manual(values = c("yellow", "orange", "orangered", "red", "darkred")) +
  labs(x = "Weight (kg)", y = "Height (cm)", color = "Age",
       title = "[9.5.i] BMI categories shown by weight and height",
       subtitle = "Colors show different age groups") +
  theme(legend.title = element_text())


#### 9.6 General Advice: Fonts ####
# The fonts below need the ragg graphics device (in RStudio: Tools > Global Options > General > Graphics > Backend: AGG)

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2000, employed == 1) %>%
  mutate(woman = as_factor(woman), college = as_factor(college), race = as_factor(race)) %>%
  droplevels()

# Interaction & Curvilinear effect of IV
wage_model <- lm(wages ~ poly(age, 2, raw = TRUE) * woman + college + race, data = gss)
summary(wage_model)

# The graph of predictions that the font examples below share
wage_plot <- plot_predictions(wage_model, by = c("age", "woman"),
                              newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                                 grid_type = "counterfactual")) +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  labs(x = "Age in Years", y = "Hourly Wages", color = "", fill = "")

# 9.6.a
wage_plot +
  theme(text = element_text(family = "Comic Sans MS")) +
  labs(title = "[9.6.a] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Font: Comic Sans")

# 9.6.b
wage_plot +
  theme(text = element_text(family = "Edwardian Script ITC")) +
  labs(title = "[9.6.b] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Font: Edwardian Script")

# 9.6.c
wage_plot +
  theme(text = element_text(family = "Arial")) +
  labs(title = "[9.6.c] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Font: Arial")

# 9.6.d
wage_plot +
  theme(text = element_text(family = "Segoe UI")) +
  labs(title = "[9.6.d] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Font: Segoe UI")

# 9.6.e
wage_plot +
  theme(text = element_text(family = "Times New Roman")) +
  labs(title = "[9.6.e] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Font: Times New Roman")

# 9.6.f
wage_plot +
  theme(text = element_text(family = "Trebuchet MS")) +
  labs(title = "[9.6.f] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Font: Trebuchet MS")

# 9.6.g
wage_plot +
  theme(text = element_text(family = "Cambria")) +
  labs(title = "[9.6.g] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Font: Cambria")


#### 9.7 General Advice: Talks vs Articles ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2000, employed == 1) %>%
  mutate(woman = as_factor(woman), college = as_factor(college), race = as_factor(race)) %>%
  droplevels()

wage_model <- lm(wages ~ poly(age, 2, raw = TRUE) * woman + college + race, data = gss)

wage_plot <- plot_predictions(wage_model, by = c("age", "woman"),
                              newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                                 grid_type = "counterfactual")) +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  labs(x = "Age in Years", y = "Hourly Wages", color = "", fill = "")

# 9.6.h - default text size (12 for cleanplots)
wage_plot +
  labs(title = "[9.6.h] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Default text size")

# 9.6.i - all text 20% larger
wage_plot +
  theme(text = element_text(size = 12 * 1.2)) +
  labs(title = "[9.6.i] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Increase text size by 20%")


#### 9.9 Graphics Schemes and Themes ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2000, employed == 1) %>%
  mutate(woman = as_factor(woman), college = as_factor(college), race = as_factor(race)) %>%
  droplevels()

# Interaction & Curvilinear effect of IV
wage_model <- lm(wages ~ poly(age, 2, raw = TRUE) * woman + college + race, data = gss)

# The graph of predictions that the theme examples below share
wage_plot <- plot_predictions(wage_model, by = c("age", "woman"),
                              newdata = datagrid(age = seq(18, 90, 2), woman = unique,
                                                 grid_type = "counterfactual")) +
  scale_x_continuous(breaks = seq(20, 90, 10)) +
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  labs(x = "Age in Years", y = "Hourly Wages", color = "", fill = "")

# 9.9.a - ggplot2's default theme and default colors
wage_plot +
  theme_grey() +
  scale_color_hue() + scale_fill_hue() +
  labs(title = "[9.9.a] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: theme_grey (ggplot2 default) with ggplot2's default colors")

# 9.9.b
wage_plot +
  theme_bw() +
  labs(title = "[9.9.b] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: theme_bw")

# 9.9.c
wage_plot +
  theme_classic() +
  labs(title = "[9.9.c] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: theme_classic")

# 9.9.d - cleanplots (set for all graphs by cleanplots_defaults( ) above)
wage_plot +
  labs(title = "[9.9.d] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: cleanplots")

# 9.9.a_a
wage_plot +
  theme_minimal() +
  labs(title = "[9.9.a_a] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: theme_minimal")

# 9.9.e
wage_plot +
  theme_light() +
  labs(title = "[9.9.e] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: theme_light")

# 9.9.f
wage_plot +
  theme_linedraw() +
  labs(title = "[9.9.f] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: theme_linedraw")

# 9.9.g
wage_plot +
  theme_dark() +
  labs(title = "[9.9.g] Predicted Hourly Wages Based on Age of Worker",
       subtitle = "Theme: theme_dark")

# The first 10 colors of ggplot2's default palette and of cleanplots
swatches <- data.frame(
  palette = factor(rep(c("ggplot2 default", "cleanplots"), each = 10),
                   levels = c("cleanplots", "ggplot2 default")),
  number  = rep(1:10, 2),
  color   = c(scales::hue_pal()(10), unname(cleanplots_colors())))

ggplot(swatches, aes(x = number, y = palette, fill = color)) +
  geom_tile(color = "black", width = .9, height = .8) +
  scale_fill_identity() +
  scale_x_continuous(breaks = 1:10) +
  theme(panel.grid = element_blank()) +
  labs(x = "", y = "")
