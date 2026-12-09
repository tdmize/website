## Data Visualization: 02 - Plots of Univariate Distributions
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/02/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 2.1 Histograms ####

# General Social Survey Data
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta")

# 2.1.a - number of observations in each bin (the default)
ggplot(gss, aes(x = wages)) +
  geom_histogram(fill = NA, color = "gray20") +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "Frequency",
       title = "[2.1.a] Histogram of Distribution of Hourly Wages",
       subtitle = "y-axis shows number of observations in bin")

# 2.1.b - percent of the total sample in each bin
ggplot(gss, aes(x = wages)) +
  geom_histogram(aes(y = after_stat(count / sum(count) * 100)),
                 fill = NA, color = "gray20") +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "Percent",
       title = "[2.1.b] Histogram of Distribution of Hourly Wages",
       subtitle = "y-axis shows percent of total observations in bin")

# College degree as a factor, with college graduates listed first
gss <- gss %>%
  mutate(college = factor(college, levels = c(1, 0),
                          labels = c("College Degree", "No College")))

# 2.1.c - Frequencies, which reflect difference in size of groups
ggplot(filter(gss, !is.na(college)), aes(x = wages, color = college)) +
  geom_histogram(fill = NA, position = "identity") +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "Frequency", color = "",
       title = "[2.1.c] Histograms of Hourly Wages Based on Educational Attainment",
       subtitle = "Frequencies reflect differences in size of groups")

# 2.1.d - Percents, which show distributional differences more clearly
ggplot(filter(gss, !is.na(college)), aes(x = wages, color = college)) +
  geom_histogram(aes(y = after_stat(density * width * 100)), binwidth = 1.5,
                 fill = NA, position = "identity") +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  scale_y_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "Hourly Wages", y = "Percent Within Group", color = "",
       title = "[2.1.d] Histograms of Hourly Wages Based on Educational Attainment",
       subtitle = "Percent within group reflects distributional differences")


#### 2.2 Kernel Density Plots ####

# General Social Survey Data
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta")

# 2.2.c - Overlay a kernel density plot on a histogram to illustrate what it does
# NOTE: Just pedagogical, not a graph you would usually make
ggplot(gss, aes(x = wages)) +
  geom_histogram(aes(y = after_stat(density)), fill = NA, color = "gray20") +
  geom_density(color = cleanplots_colors("red")) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages ($)", y = "Density",
       title = "[2.2.c] Distribution of Hourly Wages",
       subtitle = "Comparison of histogram and kernel density plot")

# College degree as a factor, with college graduates listed first
gss <- gss %>%
  mutate(college = factor(college, levels = c(1, 0),
                          labels = c("College Degree", "No College")))

# 2.2.a - Kernel density plot for each group
ggplot(filter(gss, !is.na(college)), aes(x = wages, color = college)) +
  geom_density(key_glyph = "path") +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "Density", color = "",
       title = "[2.2.a] Kernel-Density Plots of Hourly Wages Based on Educational Attainment",
       subtitle = "Densities are group specific")

# Educational degree as a factor with labels for the legend
gss <- gss %>%
  mutate(degree = factor(degree, levels = 0:4,
                         labels = c("< High School", "HS Degree", "Some College",
                                    "College Degree", "Grad Degree")))

# 2.2.b - Kernel density plot with 5-level grouping var
# Use both colors and line patterns so the five groups are easy to tell apart
ggplot(filter(gss, !is.na(degree)), aes(x = wages, color = degree, linetype = degree)) +
  geom_density(key_glyph = "path") +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "Density", color = "", linetype = "",
       title = "[2.2.b] Kernel-Density Plots of Hourly Wages Based on Educational Attainment",
       subtitle = "Densities are group specific")


#### 2.3 Box (and Whisker) Plots ####

# General Social Survey Data
# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>% zap_missing()

# 2.3.a
ggplot(gss, aes(x = "", y = wages)) +
  geom_boxplot(width = .4) +
  labs(x = "", y = "Hourly Wages", title = "[2.3.a] Box plot for hourly wages")

# Educational degree and gender as factors with labels
gss <- gss %>%
  mutate(degree = as_factor(degree), woman = as_factor(woman)) %>%
  droplevels() %>%                       # drop unused categories
  filter(!is.na(degree), !is.na(wages))

# 2.3.b - add a grouping variable on the x-axis
ggplot(gss, aes(x = degree, y = wages)) +
  geom_boxplot(fill = "gray60", outlier.color = "gray75") +
  scale_y_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "", y = "Hourly Wages",
       title = "[2.3.b] Hourly Wages Based on Educational Attainment")

# 2.3.c - wages on the x-axis for horizontal boxes
# limits = rev lists the first category at the top
ggplot(gss, aes(x = wages, y = degree)) +
  geom_boxplot(fill = "gray60", outlier.color = "gray75") +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "",
       title = "[2.3.c] Hourly Wages Based on Educational Attainment")

# 2.3.d - separate panels for men and women
ggplot(gss, aes(x = wages, y = degree)) +
  geom_boxplot(fill = "gray60", outlier.color = "gray75") +
  facet_wrap(~ woman, ncol = 1) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "",
       title = "[2.3.d] Hourly Wages Based on Educational Attainment & Gender")

# 2.3.e - separate panels for each degree
ggplot(gss, aes(x = wages, y = woman)) +
  geom_boxplot(fill = "gray60", outlier.color = "gray75") +
  facet_wrap(~ degree, ncol = 1, strip.position = "left") +
  theme(strip.text.y.left = element_text(angle = 0)) +   # horizontal panel labels
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "",
       title = "[2.3.e] Hourly Wages Based on Educational Attainment & Gender")

# 2.3.f - fill = colors the boxes by degree
# reverse = TRUE lists the first category on top, matching the legend
ggplot(gss, aes(x = wages, y = woman, fill = degree)) +
  geom_boxplot(position = position_dodge2(reverse = TRUE)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "", fill = "",
       title = "[2.3.f] Hourly Wages Based on Educational Attainment & Gender")

# 2.3.g - fill = colors the boxes by gender
ggplot(gss, aes(x = wages, y = degree, fill = woman)) +
  geom_boxplot(position = position_dodge2(reverse = TRUE)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 70, 10)) +
  labs(x = "Hourly Wages", y = "", fill = "",
       title = "[2.3.g] Hourly Wages Based on Educational Attainment & Gender")


#### 2.4 Violin Plots ####

# Load data | stereotypes of different groups
scs <- read_dta("https://tdmize.github.io/data/data/scs2.dta") %>%
  mutate(sexocond = as_factor(sexocond), gencond = as_factor(gencond))

summary(scs$masc)
table(scs$sexocond, scs$gencond)

# 2.4.a - Basic plot
ggplot(scs, aes(x = "", y = masc)) +
  geom_violin(fill = cleanplots_colors("ltblue")) +
  geom_boxplot(width = .08, outlier.shape = NA) +
  labs(x = "", y = "Masculine",
       title = "[2.4.a] Violin plot to show distribution of masculinity stereotypes")

# 2.4.b - Flip the plot horizontal (masc on the x-axis)
ggplot(scs, aes(x = masc, y = "")) +
  geom_violin(fill = cleanplots_colors("ltblue")) +
  geom_boxplot(width = .08, outlier.shape = NA) +
  labs(x = "Masculine", y = "",
       title = "[2.4.b] Violin plot to show distribution of masculinity stereotypes")

# 2.4.c - Plot across sexual orientation groups
ggplot(scs, aes(x = masc, y = sexocond)) +
  geom_violin(fill = cleanplots_colors("ltblue")) +
  geom_boxplot(width = .08, outlier.shape = NA) +
  labs(x = "Masculine", y = "",
       title = "[2.4.c] Violin plot to show distribution of masculinity stereotypes",
       subtitle = "Across sexual orientation groups")

# 2.4.e - Show 45 degree y-axis angled labels
ggplot(scs, aes(x = masc, y = sexocond)) +
  geom_violin(fill = cleanplots_colors("ltblue")) +
  geom_boxplot(width = .08, outlier.shape = NA) +
  theme(axis.text.y = element_text(angle = 45)) +
  labs(x = "Masculine", y = "",
       title = "[2.4.e] Violin plot to show distribution of masculinity stereotypes",
       subtitle = "Across sexual orientation groups")

# 2.4.f - Two different grouping variables: panels for gender
ggplot(scs, aes(x = sexocond, y = masc)) +
  geom_violin(fill = cleanplots_colors("ltblue")) +
  geom_boxplot(width = .08, outlier.shape = NA) +
  facet_wrap(~ gencond) +
  labs(x = "", y = "Masculine",
       title = "[2.4.f] Violin plot to show distribution of masculinity stereotypes",
       subtitle = "Across sexual orientation and gender")

# 2.4.g - flip the order of the grouping variables: panels for sexual orientation
ggplot(scs, aes(x = gencond, y = masc)) +
  geom_violin(fill = cleanplots_colors("ltblue")) +
  geom_boxplot(width = .08, outlier.shape = NA) +
  facet_wrap(~ sexocond) +
  labs(x = "", y = "Masculine",
       title = "[2.4.g] Violin plot to show distribution of masculinity stereotypes",
       subtitle = "Across sexual orientation and gender")
