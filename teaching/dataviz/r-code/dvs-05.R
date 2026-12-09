## Data Visualization: 05 - Of Pies, Bars, Dots, and Radars
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/05/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 5.1 Pie Charts ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss16 <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year == 2016, !is.na(partyid7)) %>%
  mutate(partyid7 = as_factor(partyid7)) %>%
  droplevels()

# 5.1.a - Pie chart with default colors
# theme_void( ) removes the axes and grid lines, which a pie chart does not need
ggplot(gss16, aes(x = "", fill = partyid7)) +
  geom_bar(width = 1) +
  coord_polar(theta = "y") +
  theme_void() +
  labs(fill = "",
       title = "[5.1.a] Proportion Identifying with Each Political Affiliation: 2016 GSS")

# Colors with a logical order: blues for Democrats, gray, reds for Republicans
party_colors <- c("navy", "royalblue", "lightskyblue", "gray60",
                  "lightpink", "red", "darkred")

# 5.1.b - With logical colors
ggplot(gss16, aes(x = "", fill = partyid7)) +
  geom_bar(width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = party_colors) +
  theme_void() +
  labs(fill = "",
       title = "[5.1.b] Proportion Identifying with Each Political Affiliation: 2016 GSS")


#### 5.2 Stacked Bar Charts ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2010) %>%
  mutate(samesexop = as_factor(samesexop), degree = as_factor(degree),
         year = factor(year)) %>%
  droplevels()

# 5.2.a - position = "fill" gives the % within each year
# reverse = TRUE stacks the first category on the left
ggplot(filter(gss, !is.na(samesexop)), aes(y = year, fill = samesexop)) +
  geom_bar(position = position_fill(reverse = TRUE), width = .6) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "% holding that opinion", y = "", fill = "",
       title = "[5.2.a] Changing Attitudes About Same-Gender Relationships: 2010-2021 GSS")

# 5.2.b Change to an ordinal color scheme
ggplot(filter(gss, !is.na(samesexop)), aes(y = year, fill = samesexop)) +
  geom_bar(position = position_fill(reverse = TRUE), width = .6) +
  scale_fill_manual(values = c("black", "gray30", "gray60", "gray80")) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = scales::label_percent()) +
  labs(x = "% holding that opinion", y = "", fill = "",
       title = "[5.2.b] Changing Attitudes About Same-Gender Relationships: 2010-2021 GSS")

# Proportion supporting free speech for each topic within each degree,
# reshaped to long form (one row per degree and topic) for ggplot2
speech <- gss %>%
  filter(!is.na(degree)) %>%
  group_by(degree) %>%
  summarise(across(c(spkhomo, spkcom, spkrac, spkath, spkmil, spkmslm),
                   ~ mean(.x, na.rm = TRUE))) %>%
  tidyr::pivot_longer(-degree, names_to = "topic", values_to = "prop") %>%
  mutate(topic = factor(topic,
                        levels = c("spkhomo", "spkcom", "spkrac", "spkath", "spkmil", "spkmslm"),
                        labels = c("LGB", "Communist", "Racist", "Atheist", "Militarist", "Muslim")))

# 5.2.c - Illustration stacks don't work unless it shows parts of a whole
ggplot(speech, aes(x = prop, y = degree, fill = topic)) +
  geom_col(position = position_stack(reverse = TRUE), width = .6) +
  scale_y_discrete(limits = rev) +
  theme(legend.title = element_text()) +
  labs(x = "Cumulative support for free speech topics", y = "", fill = "Free Speech Issue",
       title = "[5.2.c] Proportion supporting free speech right across topics, by education")

# 5.2.d - Same graph as above, but with multiple bars with same baseline
ggplot(speech, aes(x = prop, y = degree, fill = topic)) +
  geom_col(position = position_dodge2(reverse = TRUE), width = .8) +
  scale_y_discrete(limits = rev) +
  theme(legend.title = element_text()) +
  labs(x = "Pr(Support free speech)", y = "", fill = "Free Speech Issue",
       title = "[5.2.d] Proportion supporting free speech right across topics, by education")


#### 5.3 Bar Charts ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2010, !is.na(partyid7)) %>%
  mutate(partyid7 = as_factor(partyid7)) %>%
  droplevels()

# Percent of the sample in each category
party <- gss %>%
  count(partyid7) %>%
  mutate(pct = n / sum(n) * 100)

# Colors with a logical order: blues for Democrats, gray, reds for Republicans
party_colors <- c("navy", "royalblue", "lightskyblue", "gray60",
                  "lightpink", "red", "darkred")

# 5.3.a - Bar chart sorted by categories of grouping var
ggplot(party, aes(x = pct, y = partyid7, fill = partyid7)) +
  geom_col(width = .6) +
  scale_fill_manual(values = party_colors) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, 20, 5)) +
  theme(axis.text.y = element_blank()) +
  labs(x = "Percent of Sample", y = "", fill = "",
       title = "[5.3.a] Proportion Identifying with Each Political Affiliation: 2010-2021 GSS")

# 5.3.b - Bar chart sorted by size of bars - legend
# reorder( ) sorts the categories by pct; the minus sign puts the shortest on top
ggplot(party, aes(x = pct, y = reorder(partyid7, -pct), fill = partyid7)) +
  geom_col(width = .6) +
  scale_fill_manual(values = party_colors) +
  scale_x_continuous(breaks = seq(0, 20, 5)) +
  theme(axis.text.y = element_blank()) +
  labs(x = "Percent of Sample", y = "", fill = "",
       title = "[5.3.b] Proportion Identifying with Each Political Affiliation: 2010-2021 GSS")

# 5.3.c - Bar chart sorted by size of bars - bars labeled
ggplot(party, aes(x = pct, y = reorder(partyid7, -pct), fill = partyid7)) +
  geom_col(width = .6) +
  geom_text(aes(label = partyid7), hjust = -0.1) +
  scale_fill_manual(values = party_colors) +
  scale_x_continuous(breaks = seq(0, 20, 5), limits = c(0, 23)) +
  theme(axis.text.y = element_blank(), legend.position = "none") +
  labs(x = "Percent of Sample", y = "",
       title = "[5.3.c] Proportion Identifying with Each Political Affiliation: 2010-2021 GSS")


#### 5.4 Incorporating Measures of Uncertainty ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2010, employed == 1, !is.na(degree)) %>%
  mutate(degree = as_factor(degree), woman = as_factor(woman)) %>%
  droplevels()

# Proportion in each category with its 95% confidence interval
props <- gss %>%
  count(degree) %>%
  mutate(prop  = n / sum(n),
         se    = sqrt(prop * (1 - prop) / sum(n)),
         lower = prop - 1.96 * se,
         upper = prop + 1.96 * se)

# 5.4.b - 95% CIs - bar chart over one grouping var
ggplot(props, aes(x = degree, y = prop)) +
  geom_col(width = .3) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = .1, color = "gray60") +
  scale_y_continuous(breaks = seq(0, .6, .1), limits = c(0, .6)) +
  labs(x = "Educational Attainment", y = "Proportion",
       title = "[5.4.b] Proportion of US adults with each level of educational attainment")

# 5.4.c - calculate the proportions separately for each gender
props_gender <- gss %>%
  filter(!is.na(woman)) %>%
  count(woman, degree) %>%
  group_by(woman) %>%
  mutate(prop  = n / sum(n),
         se    = sqrt(prop * (1 - prop) / sum(n)),
         lower = prop - 1.96 * se,
         upper = prop + 1.96 * se)

ggplot(props_gender, aes(x = degree, y = prop, fill = woman)) +
  geom_col(width = .6, position = position_dodge(width = .6)) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = .1, color = "gray60",
                position = position_dodge(width = .6)) +
  scale_y_continuous(breaks = seq(0, .6, .1), limits = c(0, .6)) +
  labs(x = "Educational Attainment", y = "Proportion", fill = "",
       title = "[5.4.c] Proportion of US adults with each level of educational attainment")


#### 5.5 Dot Plots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing() %>%
  filter(year >= 2010, employed == 1, !is.na(partyid7)) %>%
  mutate(partyid7 = as_factor(partyid7), woman = as_factor(woman)) %>%
  droplevels()

# Proportion in each category with its 95% confidence interval
props <- gss %>%
  count(partyid7) %>%
  mutate(prop  = n / sum(n),
         se    = sqrt(prop * (1 - prop) / sum(n)),
         lower = prop - 1.96 * se,
         upper = prop + 1.96 * se)

# 5.5.a - Dot plot - sorted
# reorder( ) sorts the categories by prop; the minus sign puts the smallest on top
ggplot(props, aes(x = prop * 100, y = reorder(partyid7, -prop))) +
  geom_point(size = 3) +
  labs(x = "Percent of Sample", y = "",
       title = "[5.5.a] Proportion Identifying with Each Political Affiliation (U.S. Adults)")

# 5.5.c - dot plot with 95% CIs
ggplot(props, aes(x = prop, y = partyid7)) +
  geom_pointrange(aes(xmin = lower, xmax = upper)) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(breaks = seq(0, .25, .05), limits = c(0, .25)) +
  labs(x = "Proportion", y = "",
       title = "[5.5.c] Proportion Identifying with Each Political Affiliation (U.S. Adults)")

# 5.5.d - calculate the proportions separately for each gender
props_gender <- gss %>%
  filter(!is.na(woman)) %>%
  count(woman, partyid7) %>%
  group_by(woman) %>%
  mutate(prop  = n / sum(n),
         se    = sqrt(prop * (1 - prop) / sum(n)),
         lower = prop - 1.96 * se,
         upper = prop + 1.96 * se)

# position_dodge( ) places the men's and women's dots side by side;
# reversing the legend lists the groups in the same order as the dots
ggplot(props_gender, aes(x = prop, y = partyid7, color = woman)) +
  geom_pointrange(aes(xmin = lower, xmax = upper),
                  position = position_dodge(width = .5)) +
  scale_y_discrete(limits = rev) +
  guides(color = guide_legend(reverse = TRUE)) +
  scale_x_continuous(breaks = seq(0, .25, .05), limits = c(0, .25)) +
  labs(x = "Proportion", y = "", color = "",
       title = "[5.5.d] Proportion Identifying with Each Political Affiliation (U.S. Adults)")


#### 5.6 Radar/Spider Plots ####

# Aggregated data example -- World Values Survey 6 of 60 countries
wvs <- read_dta("https://tdmize.github.io/data/data/cda_wvs6.dta") %>%
  filter(!is.na(premar_sexJ), !is.na(gaylesbianJ), !is.na(divorceJ)) %>%
  mutate(country = as_factor(country))

wvs %>%
  filter(europe == 1) %>%
  select(premar_sexJ, gaylesbianJ, divorceJ) %>%
  summary()

# Dataset of the median of each item in each country (like Stata's collapse)
wvs_med <- wvs %>%
  group_by(country) %>%
  summarise(across(c(premar_sexJ, gaylesbianJ, divorceJ, europe), median))

# European countries only; droplevels( ) drops the other countries' names
eu <- wvs_med %>%
  filter(europe == 1) %>%
  droplevels()
eu

# ggplot2 has no radar plot. This short function changes coord_polar( ) so that
# the points are joined by straight lines rather than curves
coord_radar <- function() {
  ggproto("CoordRadar", CoordPolar, theta = "x", r = "y", start = 0,
          direction = 1, clip = "off", is_linear = function(coord) TRUE)
}

# 5.6.a - basic plot with one variable
ggplot(eu, aes(x = country, y = divorceJ, group = 1)) +
  geom_polygon(fill = NA, color = cleanplots_colors("red")) +
  coord_radar() +
  scale_y_continuous(limits = c(0, 10), breaks = 1:10) +
  theme(axis.line = element_blank()) +
  labs(x = "", y = "",
       title = "[5.6.a] Views of divorce as justifiable across countries (Europe)",
       subtitle = "1 = Never justifiable to 10 = Always justifiable")

# 5.6.b - 3 variables at a time; a different line pattern for each
ggplot(eu, aes(x = country, group = 1)) +
  geom_polygon(aes(y = premar_sexJ, color = "Premarital sex",
                   linetype = "Premarital sex"), fill = NA) +
  geom_polygon(aes(y = gaylesbianJ, color = "LGB relationships",
                   linetype = "LGB relationships"), fill = NA) +
  geom_polygon(aes(y = divorceJ, color = "Divorce",
                   linetype = "Divorce"), fill = NA) +
  coord_radar() +
  scale_y_continuous(limits = c(0, 10), breaks = 1:10) +
  theme(axis.line = element_blank()) +
  labs(x = "", y = "", color = "", linetype = "",
       title = "[5.6.b] Views of various issues as justifiable across countries (Europe)",
       subtitle = "1 = Never justifiable to 10 = Always justifiable")

# Long form: one row for each country and item
wvs_long <- wvs_med %>%
  tidyr::pivot_longer(c(divorceJ, gaylesbianJ, premar_sexJ),
                      names_to = "item_name", values_to = "item_val") %>%
  mutate(item_name = factor(item_name,
                            levels = c("divorceJ", "gaylesbianJ", "premar_sexJ"),
                            labels = c("Divorce", "LGB Relations", "Premarital Sex")))
head(wvs_long, 20)

eu_long <- wvs_long %>%
  filter(europe == 1) %>%
  droplevels()

# 5.6.c - Radar plot of divorce opinions - European countries only
ggplot(filter(eu_long, item_name == "Divorce"),
       aes(x = country, y = item_val, group = 1)) +
  geom_polygon(fill = cleanplots_colors("ltblue"), alpha = .5,
               color = cleanplots_colors("ltblue")) +
  coord_radar() +
  theme(axis.line = element_blank()) +
  labs(x = "", y = "",
       title = "[5.6.c] Views of divorce as justifiable (Europe)",
       subtitle = "1 = Never justifiable to 10 = Always justifiable")

# 5.6.d - Clean up axis label by specifying the range and ticks
ggplot(filter(eu_long, item_name == "Divorce"),
       aes(x = country, y = item_val, group = 1)) +
  geom_polygon(fill = cleanplots_colors("ltblue"), alpha = .5,
               color = cleanplots_colors("ltblue")) +
  coord_radar() +
  scale_y_continuous(limits = c(1, 10), breaks = 1:10) +
  theme(axis.line = element_blank()) +
  labs(x = "", y = "",
       title = "[5.6.d] Views of divorce as justifiable (Europe)",
       subtitle = "1 = Never justifiable to 10 = Always justifiable")

# 5.6.e - Add more quantitative variables as additional shapes
ggplot(eu_long, aes(x = country, y = item_val, group = item_name,
                    color = item_name, fill = item_name)) +
  geom_polygon(alpha = .2) +
  coord_radar() +
  scale_y_continuous(limits = c(1, 10), breaks = 1:10) +
  theme(axis.line = element_blank()) +
  labs(x = "", y = "", color = "", fill = "",
       title = "[5.6.e] Views of different issues as justifiable (Europe)",
       subtitle = "1 = Never justifiable to 10 = Always justifiable")

# 5.6.f - color-blind friendly Okabe-Ito colors (built into R)
okabe <- unname(palette.colors(3, "Okabe-Ito"))

ggplot(eu_long, aes(x = country, y = item_val, group = item_name,
                    color = item_name, fill = item_name)) +
  geom_polygon(alpha = .2) +
  coord_radar() +
  scale_color_manual(values = okabe) +
  scale_fill_manual(values = okabe) +
  scale_y_continuous(limits = c(1, 10), breaks = 1:10) +
  theme(axis.line = element_blank()) +
  labs(x = "", y = "", color = "", fill = "",
       title = "[5.6.f] Views of different issues as justifiable (Europe)",
       subtitle = "1 = Never justifiable to 10 = Always justifiable")

# 5.6.h - Include all countries in the sample
ggplot(wvs_long, aes(x = country, y = item_val, group = item_name,
                     color = item_name, fill = item_name)) +
  geom_polygon(alpha = .2) +
  coord_radar() +
  scale_color_manual(values = okabe) +
  scale_fill_manual(values = okabe) +
  scale_y_continuous(limits = c(1, 10), breaks = 1:10) +
  theme(axis.line = element_blank()) +
  labs(x = "", y = "", color = "", fill = "",
       title = "[5.6.h] Views of different issues as justifiable",
       subtitle = "1 = Never justifiable to 10 = Always justifiable")
