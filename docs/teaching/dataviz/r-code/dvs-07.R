## Data Visualization: 07 - Plots of Bivariate Relationships
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/07/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(marginaleffects)    # predictions and marginal effects
library(splines)            # smooth curves (splines) in regression models
library(psych)              # tetrachoric and polychoric correlations
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 7.1 Scatterplots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year == 2016, employed == 1, edyrs >= 5)

# 7.1.a - Scatterplots of two vars
ggplot(gss, aes(x = age, y = wages)) +
  geom_point(size = .8) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Age", y = "Hourly Wages",
       title = "[7.1.a] Scatterplot of Hourly Wages and Age of Worker")

# 7.1.c - jitter the points so they don't overlap / show # of obs
ggplot(gss, aes(x = age, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Age", y = "Hourly Wages",
       title = "[7.1.c] Scatterplot of Hourly Wages and Age of Worker",
       subtitle = 'Points are "jittered" to avoid overlapping')

# 7.1.b
ggplot(gss, aes(x = edyrs, y = wages)) +
  geom_point(size = .8) +
  scale_x_continuous(breaks = seq(6, 20, 2)) +
  labs(x = "Years of Education", y = "Hourly Wages",
       title = "[7.1.b] Scatterplot of Hourly Wages and Educational Attainment in Years")

# 7.1.d
ggplot(gss, aes(x = edyrs, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  scale_x_continuous(breaks = seq(6, 20, 2)) +
  labs(x = "Years of Education", y = "Hourly Wages",
       title = "[7.1.d] Scatterplot of Hourly Wages and Educational Attainment in Years",
       subtitle = 'Points are "jittered" to avoid overlapping')

# Stereotypes data: competence (C) and warmth (W) items
scs <- read_dta("https://tdmize.github.io/data/data/scs2.dta")
items <- select(scs, Ccomp, Cconf, Cindep, Ccompetit, Cintel,
                Wtoler, Wwarm, Wgnature, Wsincere)
summary(items)

# 7.1.e - default plot with jitter
pairs(jitter(as.matrix(items), amount = .3),
      main = "[7.1.e] Scatterplot matrix for competence and warmth items")

# 7.1.f - omit the redundant graphs above the diagonal
pairs(jitter(as.matrix(items), amount = .3), upper.panel = NULL,
      main = "[7.1.f] Scatterplot matrix for competence and warmth items")

# 7.1.g - change symbols to points to make easier to read
pairs(jitter(as.matrix(items), amount = .3), upper.panel = NULL, pch = ".",
      main = "[7.1.g] Scatterplot matrix for competence and warmth items")

# Educational degree as a factor with labels for the legend
gss <- gss %>%
  filter(!is.na(degree)) %>%
  mutate(degree = factor(degree, levels = 0:4,
                         labels = c("< High School", "HS Degree", "Some College",
                                    "College Degree", "Grad Degree")))

# 7.1.h - a different color and marker for each group
ggplot(gss, aes(x = occprest, y = wages, color = degree, shape = degree)) +
  geom_jitter(width = .4, height = 0) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Occupational Prestige", y = "Hourly Wages", color = "", shape = "",
       title = "[7.1.h] Scatterplot of Wages and Occupational Prestige -- By Highest Ed. Degree")

# 7.1.i - Scatterplots separately by a grouping var
ggplot(gss, aes(x = occprest, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  facet_wrap(~ degree) +
  labs(x = "Occupational Prestige", y = "Hourly Wages",
       title = "[7.1.i] Scatterplot of Wages and Occupational Prestige -- By Highest Ed. Degree")


#### 7.2 Adding Fitted Lines to Scatterplots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year == 2016, employed == 1, edyrs >= 5)

# 7.2.a - Linear regression line overlaid on scatterplot
ggplot(gss, aes(x = age, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  geom_smooth(method = "lm", se = FALSE, color = cleanplots_colors("ltblue")) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Age", y = "Hourly wages",
       title = "[7.2.a] Scatterplot of Hourly Wages and Age",
       subtitle = "Including Linear Fitted Line")

# 7.2.b - Quadratic regression line (x and x^2) overlaid on scatterplot
ggplot(gss, aes(x = age, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE,
              color = cleanplots_colors("ltblue")) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Age", y = "Hourly wages",
       title = "[7.2.b] Scatterplot of Hourly Wages and Age",
       subtitle = "Including Quadratic Fitted Line")

regjob <- read_dta("https://tdmize.github.io/data/data/regjob3.dta")

# bandwidth 0.8
ggplot(regjob, aes(x = phd, y = job)) +
  geom_point() +
  geom_smooth(method = "loess", span = .8, se = FALSE,
              color = cleanplots_colors("ltblue")) +
  labs(x = "PhD prestige on 1 to 5 scale", y = "Prestige of 1st job on 1 to 5 scale",
       title = "Loess smoother", subtitle = "span = 0.8")

# bandwidth 0.2
ggplot(regjob, aes(x = phd, y = job)) +
  geom_point() +
  geom_smooth(method = "loess", span = .2, se = FALSE,
              color = cleanplots_colors("ltblue")) +
  labs(x = "PhD prestige on 1 to 5 scale", y = "Prestige of 1st job on 1 to 5 scale",
       title = "Loess smoother", subtitle = "span = 0.2")

# bandwidth 0.4
ggplot(regjob, aes(x = phd, y = job)) +
  geom_point() +
  geom_smooth(method = "loess", span = .4, se = FALSE,
              color = cleanplots_colors("ltblue")) +
  labs(x = "PhD prestige on 1 to 5 scale", y = "Prestige of 1st job on 1 to 5 scale",
       title = "Loess smoother", subtitle = "span = 0.4")

# 7.2.c
ggplot(gss, aes(x = age, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  geom_smooth(method = "loess", span = .4, se = FALSE,
              color = cleanplots_colors("ltblue")) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Age", y = "Hourly wages",
       title = "[7.2.c] Scatterplot of Hourly Wages and Age",
       subtitle = "Including Loess Smoothed Line")

# 7.2.e - add CIs (geom_smooth's default)
ggplot(gss, aes(x = age, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  geom_smooth(method = "loess", span = .4, color = cleanplots_colors("ltblue")) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Age", y = "Hourly wages",
       title = "[7.2.e] Scatterplot of Hourly Wages and Age",
       subtitle = "Including Loess Smoothed Line")

# Degree as a factor with its labels
gss <- gss %>%
  mutate(degree = as_factor(degree)) %>%
  droplevels() %>%
  filter(!is.na(degree))

# 7.2.f - Small multiples ex
ggplot(gss, aes(x = age, y = wages)) +
  geom_jitter(size = .6, width = .4, height = 0) +
  geom_smooth(method = "loess", span = .4, se = FALSE,
              color = cleanplots_colors("ltblue")) +
  facet_wrap(~ degree) +
  scale_x_continuous(breaks = seq(20, 80, 10)) +
  labs(x = "Age", y = "Hourly wages",
       title = "[7.2.f] Scatterplot of Hourly Wages and Age, by Education",
       subtitle = "Including Loess Smoothed Line")


#### 7.3 Incorporating Control Variables with Lowess ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year == 2016, employed == 1, edyrs >= 5)

# 7.3.a - default loess plot (no controls)
ggplot(gss, aes(x = edyrs, y = wages)) +
  geom_jitter(size = .8, width = .4, height = 0) +
  geom_smooth(method = "loess", span = .5, se = FALSE,
              color = cleanplots_colors("ltblue")) +
  labs(x = "Years of Education", y = "Hourly Wages",
       title = "[7.3.a] Scatterplot Wages and Years of Education (With Loess Smoothed Line)")

# Smooth curve for education (ns( ) with 4 df) plus the control variables
wage_model <- lm(wages ~ ns(edyrs, df = 4) + age + numchild + woman, data = gss)

# 7.3.c - predictions across education, averaged over the control variables
plot_predictions(wage_model, by = "edyrs",
                 newdata = datagrid(edyrs = 5:20, grid_type = "counterfactual")) +
  geom_jitter(data = gss, aes(x = edyrs, y = wages), inherit.aes = FALSE,
              size = .8, shape = 1, width = .4, height = 0, alpha = .3) +
  labs(x = "Years of Education", y = "Hourly Wages",
       title = "[7.3.c] Smoothed Fit for Wages and Years of Education",
       subtitle = "Controlling for Age, Gender, and # of Children")


#### 7.4 Combining Features: Advanced Scatterplot ####

covid <- read_dta("https://tdmize.github.io/data/data/covid_US_counties.dta")
summary(select(covid, popu_2020, trump_2020, two_doses, covid_deaths))

cor(select(covid, covid_deaths, trump_2020, two_doses), use = "complete.obs")

# 7.4.a
ggplot(covid, aes(x = two_doses, y = covid_deaths)) +
  geom_point(shape = 1, color = cleanplots_colors("red")) +
  scale_x_continuous(breaks = seq(30, 80, 10)) +
  labs(x = "% of county with two vaccine doses by May 2021",
       y = "COVID deaths per 100k since May 2021",
       title = "[7.4.a] County-level relationship between % fully vaccinated and COVID deaths (r = -0.42)")

# 7.4.b - Add line of best fit
ggplot(covid, aes(x = two_doses, y = covid_deaths)) +
  geom_point(shape = 1, color = cleanplots_colors("red")) +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE,
              color = cleanplots_colors("ltblue"), linewidth = 1.5) +
  scale_x_continuous(breaks = seq(30, 80, 10)) +
  labs(x = "% of county with two vaccine doses by May 2021",
       y = "COVID deaths per 100k since May 2021",
       title = "[7.4.b] County-level relationship between % fully vaccinated and COVID deaths (r = -0.42)")

# 7.4.c - Size markers by population of county
ggplot(covid, aes(x = two_doses, y = covid_deaths)) +
  geom_point(aes(size = popu_2020), shape = 1, color = cleanplots_colors("red")) +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE,
              color = cleanplots_colors("ltblue"), linewidth = 1.5) +
  scale_size_area(max_size = 15, guide = "none") +
  scale_x_continuous(breaks = seq(30, 80, 10)) +
  labs(x = "% of county with two vaccine doses by May 2021",
       y = "COVID deaths per 100k since May 2021",
       title = "[7.4.c] County-level relationship between % fully vaccinated and COVID deaths (r = -0.42)",
       subtitle = "Size of marker represents population size of county")

# 7.4.d - change IV to be % Trump vote in 2020
ggplot(covid, aes(x = trump_2020, y = covid_deaths)) +
  geom_point(aes(size = popu_2020), shape = 1, color = cleanplots_colors("red")) +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE,
              color = cleanplots_colors("ltblue"), linewidth = 1.5) +
  scale_size_area(max_size = 15, guide = "none") +
  scale_x_continuous(breaks = seq(0, 100, 10)) +
  labs(x = "2020 Trump vote %", y = "COVID deaths per 100k since May 2021",
       title = "[7.4.d] County-level relationship between presidential vote and COVID deaths (r = 0.42)",
       subtitle = "Size of marker represents population size of county")

# Group counties by their Trump vote share
covid <- covid %>%
  mutate(lean = case_when(trump_2020 <= 45 ~ "Democratic",
                          trump_2020 <  55 ~ "Toss-up",
                          trump_2020 >= 55 ~ "Republican"))

# 7.4.e - Change marker colors based on value of pres vote
ggplot(covid, aes(x = trump_2020, y = covid_deaths)) +
  geom_point(aes(size = popu_2020, color = lean), shape = 1) +
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE,
              color = "black", linetype = "dashed") +
  scale_color_manual(values = c(Democratic = "blue", `Toss-up` = "gray50",
                                Republican = "red"), guide = "none") +
  scale_size_area(max_size = 15, guide = "none") +
  scale_x_continuous(breaks = seq(0, 100, 10)) +
  labs(x = "2020 Trump vote %", y = "COVID deaths per 100k since May 2021",
       title = "[7.4.e] County-level relationship between presidential vote and COVID deaths (r = 0.42)",
       subtitle = "Size of marker represents population size of county")


#### 7.5 Heat Plots ####

# Stata's example dataset nhanes2 (what webuse loads)
nhanes <- read_dta("https://www.stata-press.com/data/r18/nhanes2.dta")
summary(select(nhanes, weight, height))

# 7.5.a
ggplot(nhanes, aes(x = height, y = weight)) +
  geom_jitter(width = .5, height = .5) +
  labs(x = "Height (cm)", y = "Weight (kg)",
       title = "[7.5.a] Scatterplot of weight and height of adults")

# 7.5.b - Heat plot instead of scatterplot
ggplot(nhanes, aes(x = height, y = weight)) +
  geom_bin_2d() +
  scale_fill_viridis_c() +
  labs(x = "Height (cm)", y = "Weight (kg)", fill = "",
       title = "[7.5.b] Heatplot of weight and height of adults")

# 7.5.c - Use hexagons instead of squares
ggplot(nhanes, aes(x = height, y = weight)) +
  geom_hex() +
  scale_fill_viridis_c() +
  labs(x = "Height (cm)", y = "Weight (kg)", fill = "",
       title = "[7.5.c] Heatplot of weight and height of adults")

# 7.5.d - Use a different color scheme (reversed plasma)
ggplot(nhanes, aes(x = height, y = weight)) +
  geom_hex() +
  scale_fill_viridis_c(option = "plasma", direction = -1) +
  labs(x = "Height (cm)", y = "Weight (kg)", fill = "",
       title = "[7.5.d] Heatplot of weight and height of adults")

# 7.5.e - Group the colors into a set of bins (the _b in viridis_b)
ggplot(nhanes, aes(x = height, y = weight)) +
  geom_hex() +
  scale_fill_viridis_b(option = "plasma", direction = -1, n.breaks = 10) +
  labs(x = "Height (cm)", y = "Weight (kg)", fill = "",
       title = "[7.5.e] Heatplot of weight and height of adults")

# 7.5.g - Use color to display third variable proportion (gender)
# The mean of female (0/1) in each hexagon is the proportion female
ggplot(nhanes, aes(x = height, y = weight, z = female)) +
  stat_summary_hex(fun = mean) +
  scale_fill_distiller(palette = "PiYG", direction = 1, limits = c(0, 1)) +
  labs(x = "Height (cm)", y = "Weight (kg)", fill = "",
       title = "[7.5.g] Heatplot of weight and height of adults",
       subtitle = "Color displays proportion of females")


#### 7.6 Correlation Matrices as Heat Plots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
ah4 <- read_dta("https://tdmize.github.io/data/data/cda_ah4.dta") %>%
  zap_missing()
labor <- select(ah4, wages, income, hhincome, occprest, hrswork, vidtv)
summary(labor)

# Estimate Pearson correlations and store matrix
corrs <- cor(labor, use = "complete.obs")
corrs

# Long data: one row for each pair of variables (row, col) and their correlation (r)
corrs_long <- as.data.frame(as.table(corrs))
names(corrs_long) <- c("row", "col", "r")

# 7.6.a - default plot
# limits = rev puts the first variable at the top
ggplot(corrs_long, aes(x = col, y = row, fill = r)) +
  geom_tile() +
  scale_fill_viridis_c() +
  scale_y_discrete(limits = rev) +
  labs(x = "", y = "", fill = "",
       title = "[7.6.a] Correlation matrix of labor market variables")

# Keep only the lower triangle, without the 1s on the diagonal
lower_long <- function(m) {
  m[upper.tri(m, diag = TRUE)] <- NA
  long <- as.data.frame(as.table(m))
  names(long) <- c("row", "col", "r")
  filter(long, !is.na(r))
}
corrs_lower <- lower_long(corrs)

# 7.6.b
ggplot(corrs_lower, aes(x = col, y = row, fill = r)) +
  geom_tile() +
  scale_fill_viridis_c() +
  scale_y_discrete(limits = rev) +
  labs(x = "", y = "", fill = "",
       title = "[7.6.b] Correlation matrix of labor market variables")

# 7.6.c - Add values to plot instead of in legend
ggplot(corrs_lower, aes(x = col, y = row, fill = r)) +
  geom_tile() +
  geom_text(aes(label = r)) +
  scale_fill_viridis_c(guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(x = "", y = "",
       title = "[7.6.c] Correlation matrix of labor market variables")

# 7.6.d - Format the values with two decimal places
ggplot(corrs_lower, aes(x = col, y = row, fill = r)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", r))) +
  scale_fill_viridis_c(guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(x = "", y = "",
       title = "[7.6.d] Correlation matrix of labor market variables")

# 7.6.e - Use a different ascending color scheme
ggplot(corrs_lower, aes(x = col, y = row, fill = r)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", r))) +
  scale_fill_distiller(palette = "BuPu", direction = 1, guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(x = "", y = "",
       title = "[7.6.e] Correlation matrix of labor market variables")

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss18 <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year == 2018)
speech <- select(gss18, starts_with("spk"))
summary(speech)

# Pearson correlations, then tetrachoric correlations as the variables are binary
cor(speech, use = "complete.obs")
tcorrs <- tetrachoric(speech)$rho
tcorrs

# 7.6.f - plot using all accumulated options from above
ggplot(lower_long(tcorrs), aes(x = col, y = row, fill = r)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", r))) +
  scale_fill_distiller(palette = "BuPu", direction = 1, guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(x = "", y = "",
       title = "[7.6.f] Tetrachoric correlation matrix of support for free speech (2018 GSS)")

mixed <- select(gss18, income, age, starts_with("spk"), starts_with("help"))
summary(mixed)

# Correlations appropriate for each pair: c = continuous, p = ordinal, d = binary
pcorrs <- mixedCor(mixed, c = c("income", "age"),
                   p = c("helppoor", "helpnot", "helpsick", "helpblk"),
                   d = c(names(speech), "helpful"))$rho
round(pcorrs, 2)

# 7.6.g - plot using all accumulated options from above
ggplot(lower_long(pcorrs), aes(x = col, y = row, fill = r)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
  scale_fill_distiller(palette = "BuPu", direction = 1, guide = "none") +
  scale_y_discrete(limits = rev) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "", y = "",
       title = "[7.6.g] Correlation matrix of variables with different measurement levels (2018 GSS)")


#### 7.7 Bar/Dot Plots for Bivariate Relationships ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2010, employed == 1, !is.na(degree), !is.na(income)) %>%
  mutate(income = income / 1000,
         degree = factor(degree, levels = 0:4,
                         labels = c("< High School", "High School", "Assoc/JuCo",
                                    "BA/BS", "Grad")),
         woman  = as_factor(woman))

# Estimate means and 95% CIs across groups
means <- gss %>%
  group_by(degree) %>%
  summarise(mean = mean(income), se = sd(income) / sqrt(n()), n = n()) %>%
  mutate(lower = mean - qt(.975, n - 1) * se,
         upper = mean + qt(.975, n - 1) * se)
means

# 7.7.b - bar chart with 95% CIs
ggplot(means, aes(x = degree, y = mean)) +
  geom_col(width = .3) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = .1, color = "gray60") +
  scale_y_continuous(breaks = seq(0, 80, 10)) +
  labs(x = "", y = "Income in $1,000s",
       title = "[7.7.b] Average incomes by educational attainment")

# 7.7.d - dot plot with 95% CIs
ggplot(means, aes(x = mean, y = degree)) +
  geom_pointrange(aes(xmin = lower, xmax = upper)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 80, 10)) +
  expand_limits(x = 0) +
  labs(x = "Income in $1,000s", y = "Educational Attainment",
       title = "[7.7.d] Average incomes by educational attainment")

# Means and 95% CIs separately for men and women
means_gender <- gss %>%
  filter(!is.na(woman)) %>%
  group_by(woman, degree) %>%
  summarise(mean = mean(income), se = sd(income) / sqrt(n()), n = n(),
            .groups = "drop") %>%
  mutate(lower = mean - qt(.975, n - 1) * se,
         upper = mean + qt(.975, n - 1) * se)
means_gender

# 7.7.e - bar chart version
ggplot(means_gender, aes(x = degree, y = mean, fill = woman)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = .1, color = "gray60",
                position = position_dodge(width = .6)) +
  scale_y_continuous(breaks = seq(0, 80, 10)) +
  labs(x = "", y = "Income in $1,000s", fill = "",
       title = "[7.7.e] Average incomes by educational attainment")

# 7.7.f - dot plot version; reversing the legend lists the groups in the order of the dots
ggplot(means_gender, aes(x = mean, y = degree, color = woman)) +
  geom_pointrange(aes(xmin = lower, xmax = upper),
                  position = position_dodge(width = .5)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 80, 10)) +
  expand_limits(x = 0) +
  guides(color = guide_legend(reverse = TRUE)) +
  labs(x = "Income in $1,000s", y = "Educational Attainment", color = "",
       title = "[7.7.f] Average incomes by educational attainment")


#### 7.8 Population/Age Pyramids ####

# Stata's example dataset pop2000 (what sysuse loads)
pop <- read_dta("https://www.stata-press.com/data/r18/pop2000.dta") %>%
  mutate(agegrp = as_factor(agegrp))

# Long data with counts by age group and sex; % of each sex in each age group
pop_long <- pop %>%
  select(agegrp, Male = maletotal, Female = femtotal) %>%
  tidyr::pivot_longer(c(Male, Female), names_to = "sex", values_to = "population") %>%
  mutate(sex = factor(sex, levels = c("Male", "Female"))) %>%
  group_by(sex) %>%
  mutate(pct = population / sum(population) * 100) %>%
  ungroup()
head(pop_long, 10)

# 7.8.a - basic population pyramid: male percents made negative so they point left
ggplot(pop_long, aes(x = ifelse(sex == "Male", -pct, pct), y = agegrp, fill = sex)) +
  geom_col(width = .8) +
  geom_text(aes(label = sprintf("%.1f", pct),
                hjust = ifelse(sex == "Male", 1.2, -0.2)), size = 3) +
  scale_x_continuous(labels = abs, limits = c(-10, 10)) +
  labs(x = "% of Population", y = "Age groups", fill = "",
       title = "[7.8.a] Population Pyramid for U.S. Population in 2000")
