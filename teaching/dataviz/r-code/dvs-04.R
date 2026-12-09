## Data Visualization: 04 - Stata Tools
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/04/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 4.1 Resources for Graphics ####

# Add Health Wave 4 Data
ah4 <- read_dta("https://tdmize.github.io/data/data/cda_ah4.dta") %>%
  mutate(woman = factor(woman, levels = c(0, 1), labels = c("Men", "Women")))

# 4.1.a
ggplot(ah4, aes(x = height, color = woman)) +
  geom_density(key_glyph = "path") +
  labs(x = "Height in inches", y = "Density", color = "",
       title = "[4.1.a] Distribution of height -- by gender")

# 4.1.b - Illustrate two-line title
ggplot(ah4, aes(x = height, color = woman)) +
  geom_density(key_glyph = "path") +
  labs(x = "Height in inches", y = "Density", color = "",
       title = "[4.1.b] Distribution of height\nby gender")

# 4.1.c - Show axis label customization
ggplot(ah4, aes(x = height, color = woman)) +
  geom_density(key_glyph = "path") +
  scale_x_continuous(breaks = seq(50, 80, 5)) +
  labs(x = "Height in inches", y = "Density", color = "",
       title = "[4.1.c] Distribution of height -- by gender")

print_labels(ah4$health)    # values and their labels
table(ah4$health)

# 4.1.d - labeling values of a categorical variable on an axis
ggplot(ah4, aes(x = health)) +
  geom_histogram(binwidth = 1, fill = NA, color = "gray20") +
  scale_x_continuous(breaks = 1:5,
                     labels = c("Poor", "Fair", "Good", "Very Good", "Excellent")) +
  labs(x = "Health SelfAssessment", y = "Frequency",
       title = "[4.1.d] Distribution of self-rated health")

# 4.1.e - labeling only some values of a continuous measure
ggplot(ah4, aes(x = mascSS, color = woman)) +
  geom_histogram(aes(y = after_stat(density * width * 100)), binwidth = 2.5,
                 fill = NA, position = "identity") +
  scale_x_continuous(breaks = seq(0, 100, 10),
                     labels = c(0, "Feminine", 20, 30, 40, "Androgynous",
                                60, 70, 80, "Masculine", 100)) +
  labs(x = "Masculinity Scale", y = "Percent", color = "",
       title = "[4.1.e] Distribution of masculinity scale -- by gender identity")

# 4.1.f - labeling only some values of a continuous measure; multiple lines
ggplot(ah4, aes(x = mascSS, color = woman)) +
  geom_histogram(aes(y = after_stat(density * width * 100)), binwidth = 2.5,
                 fill = NA, position = "identity") +
  scale_x_continuous(breaks = seq(0, 100, 10),
                     labels = c(0, "10\nEmphasized\nFemininity", 20, 30, 40,
                                "50\nAndrogynous", 60, 70, 80,
                                "90\nHegemonic\nMasculinity", 100)) +
  labs(x = "Masculinity Scale", y = "Percent", color = "",
       title = "[4.1.f] Distribution of masculinity scale -- by gender identity")

# 4.1.g - ggplot2 uses the same # of decimal places on every label by default
ggplot(ah4, aes(x = extraverSS)) +
  geom_density() +
  scale_y_continuous(breaks = seq(0, .6, .05), limits = c(0, .6)) +
  labs(x = "Extraversion scale", y = "Density",
       title = "[4.1.g] Distribution of extraversion ratings")

# 4.1.h - choose the # of decimal places yourself
ggplot(ah4, aes(x = extraverSS)) +
  geom_density() +
  scale_y_continuous(breaks = seq(0, .6, .05), limits = c(0, .6),
                     labels = scales::label_number(accuracy = 0.01)) +
  labs(x = "Extraversion scale", y = "Density",
       title = "[4.1.h] Distribution of extraversion ratings")

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  mutate(woman = as_factor(woman), degree = as_factor(degree)) %>%
  droplevels() %>%                       # drop unused categories
  filter(!is.na(degree), !is.na(wages))

table(gss$woman)

# 4.1.i - default legend
# reverse = TRUE lists the first category on top, matching the legend
ggplot(gss, aes(x = wages, y = degree, fill = woman)) +
  geom_boxplot(position = position_dodge2(reverse = TRUE)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "", fill = "",
       title = "[4.1.i] Hourly Wages Based on Educational Attainment & Gender",
       subtitle = "Default legend")

# 4.1.j - add a title to the legend
ggplot(gss, aes(x = wages, y = degree, fill = woman)) +
  geom_boxplot(position = position_dodge2(reverse = TRUE)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  theme(legend.title = element_text()) +
  labs(x = "Hourly Wages", y = "", fill = "Gender",
       title = "[4.1.j] Hourly Wages Based on Educational Attainment & Gender",
       subtitle = "Add a legend title")

# 4.1.k - Move the legend to bottom of graph
ggplot(gss, aes(x = wages, y = degree, fill = woman)) +
  geom_boxplot(position = position_dodge2(reverse = TRUE)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  theme(legend.position = "bottom") +
  labs(x = "Hourly Wages", y = "", fill = "",
       title = "[4.1.k] Hourly Wages Based on Educational Attainment & Gender",
       subtitle = "Move legend to bottom of graph")

# 4.1.m - Change the legend labels
ggplot(gss, aes(x = wages, y = degree, fill = woman)) +
  geom_boxplot(position = position_dodge2(reverse = TRUE)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  scale_fill_discrete(labels = c("Men = 0", "Women = 1")) +
  labs(x = "Hourly Wages", y = "", fill = "",
       title = "[4.1.m] Hourly Wages Based on Educational Attainment & Gender",
       subtitle = "Change legend labels")
