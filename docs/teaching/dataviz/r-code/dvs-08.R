## Data Visualization: 08 - Plotting Change Over Time
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/08/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(patchwork)          # combine separate graphs into one
library(ggridges)           # ridgeline plots
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph


#### 8.1 Arrow Plots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(!is.na(degree)) %>%
  mutate(degree = as_factor(degree)) %>%
  droplevels()

# Summary statistics: proportion in 1974 and in 2016 for each degree
change <- gss %>%
  group_by(degree) %>%
  summarise(gayok74 = mean(gayokB[year == 1974], na.rm = TRUE),
            gayok16 = mean(gayokB[year == 2016], na.rm = TRUE))

# 8.1.a
ggplot(change, aes(y = degree)) +
  geom_segment(aes(x = gayok74, xend = gayok16, yend = degree),
               arrow = arrow(length = unit(.3, "cm"))) +
  geom_point(aes(x = gayok74), shape = 1, size = 3) +
  scale_x_continuous(breaks = seq(0, 1, .2), limits = c(0, 1)) +
  labs(x = 'Proportion Viewing Same-Sex Relationships as "Not Wrong at All"', y = "",
       title = "[8.1.a] Shift in Opinion of Same-Sex Relationships from 1974 - 2016",
       subtitle = "Broken Down by Level of Education")

# 8.1.b - Plot amount of change rather than actual values
change <- change %>%
  mutate(change74_16 = gayok16 - gayok74)

ggplot(change, aes(y = degree)) +
  geom_vline(xintercept = 0) +
  geom_segment(aes(x = 0, xend = change74_16, yend = degree),
               arrow = arrow(length = unit(.3, "cm"))) +
  scale_x_continuous(breaks = seq(-.5, .6, .1), limits = c(-.5, .6)) +
  labs(x = "Proportion Change In View of Same-Sex Relationships", y = "",
       title = "[8.1.b] Change in Support for Same-Sex Relationships from 1974 - 2016",
       subtitle = "Broken Down by Level of Education")


#### 8.2 Slope Graphs ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing()
table(as_factor(gss$helpsick))

# Percent saying government is responsible in 1984 and 2016, by political views
# round( ) gives nice round numbers to make the plot easier to read
slopes <- gss %>%
  filter(!is.na(helpsick), !is.na(polviews)) %>%
  mutate(polviews = as_factor(polviews)) %>%
  droplevels() %>%
  group_by(polviews) %>%
  summarise(hs1984 = round(mean(helpsickB[year == 1984], na.rm = TRUE), 2) * 100,
            hs2016 = round(mean(helpsickB[year == 2016], na.rm = TRUE), 2) * 100)
slopes

# 8.2.a - Gray arrows with labels to right of arrow
# The x-axis positions: 1 for 1984 and 2 for 2016
ggplot(slopes) +
  geom_segment(aes(x = 1, xend = 2, y = hs1984, yend = hs2016),
               arrow = arrow(length = unit(.3, "cm")), color = "gray50") +
  geom_text(aes(x = 1, y = hs1984, label = hs1984), hjust = 1.4) +
  geom_text(aes(x = 2, y = hs2016, label = hs2016), hjust = -0.4) +
  geom_text(aes(x = 2.15, y = hs2016, label = polviews), hjust = 0) +
  scale_x_continuous(breaks = c(1, 2), labels = c("1984", "2016"), limits = c(.8, 2.7)) +
  theme(axis.text.y = element_blank(), panel.grid = element_blank()) +
  labs(x = "", y = "% (Govt' Responsible)",
       title = "[8.2.a] Shift in Public Opinion of Government's Responsibility for Healthcare",
       subtitle = "Percent Saying Government is Responsible")

# Blues for liberals, gray for moderates, reds for conservatives
view_colors <- c("navy", "royalblue", "lightskyblue", "gray60",
                 "lightpink", "red", "darkred")

# 8.2.b - Color-coded arrows with legend
ggplot(slopes) +
  geom_segment(aes(x = 1, xend = 2, y = hs1984, yend = hs2016, color = polviews),
               arrow = arrow(length = unit(.3, "cm")), linewidth = 1) +
  geom_text(aes(x = 1, y = hs1984, label = hs1984), hjust = 1.4) +
  geom_text(aes(x = 2, y = hs2016, label = hs2016), hjust = -0.4) +
  scale_color_manual(values = view_colors) +
  scale_x_continuous(breaks = c(1, 2), labels = c("1984", "2016"), limits = c(.8, 2.2)) +
  theme(axis.text.y = element_blank(), panel.grid = element_blank()) +
  labs(x = "", y = "% (Govt' Responsible)", color = "",
       title = "[8.2.b] Shift in Public Opinion of Government's Responsibility for Healthcare",
       subtitle = "Percent Saying Government is Responsible")

# 8.2.c - Illustrate effect of changing aspect ratio on slope
# The 2016 end is now at x = 3 rather than 2
ggplot(slopes) +
  geom_segment(aes(x = 1, xend = 3, y = hs1984, yend = hs2016),
               arrow = arrow(length = unit(.3, "cm")), color = "gray50") +
  geom_text(aes(x = 1, y = hs1984, label = hs1984), hjust = 1.4) +
  geom_text(aes(x = 3, y = hs2016, label = hs2016), hjust = -0.4) +
  geom_text(aes(x = 3.15, y = hs2016, label = polviews), hjust = 0) +
  scale_x_continuous(breaks = c(1, 3), labels = c("1984", "2016"), limits = c(.8, 3.7)) +
  theme(axis.text.y = element_blank(), panel.grid = element_blank()) +
  labs(x = "", y = "% (Govt' Responsible)",
       title = "[8.2.c] Shift in Public Opinion of Government's Responsibility for Healthcare",
       subtitle = "Percent Saying Government is Responsible")


#### 8.3 Plotting Change Over Time with Scatterplots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/gss.dta") %>%
  zap_missing() %>%
  filter(year >= 1976)
summary(select(gss, starts_with("spk")))

# Proportion supporting free speech for each group in each year, in long form
speech <- gss %>%
  group_by(year) %>%
  summarise(across(c(spkcom, spkmil, spkhomo, spkrac, spkath), ~ mean(.x, na.rm = TRUE))) %>%
  tidyr::pivot_longer(-year, names_to = "group", values_to = "support") %>%
  mutate(group = factor(group, levels = c("spkcom", "spkmil", "spkhomo", "spkrac", "spkath"),
                        labels = c("Communist", "Militarist", "Gay Man", "Racist", "Antitheist")))
head(speech)

# 8.3.a - Different markers so is easily distinguished in color or b&w
ggplot(speech, aes(x = year, y = support, color = group, shape = group)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE) +
  scale_x_continuous(breaks = seq(1976, 2016, 5)) +
  scale_y_continuous(breaks = seq(.5, 1, .1), limits = c(.5, 1)) +
  theme(legend.position = "bottom") +
  labs(x = "", y = "% Support Free Speech", color = "", shape = "",
       title = "[8.3.a] Trends in Support for Free Speech for Each Group: 1976-2016")

# 8.3.b - Fade out points to emphasize lines
ggplot(speech, aes(x = year, y = support, color = group)) +
  geom_point(alpha = .3) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 1.5) +
  scale_x_continuous(breaks = seq(1976, 2016, 5)) +
  scale_y_continuous(breaks = seq(.5, .9, .1)) +
  theme(legend.position = "bottom") +
  labs(x = "", y = "% Support Free Speech", color = "",
       title = "[8.3.b] Trends in Support for Free Speech for Each Group: 1976-2016")

# 8.3.c - Fade out all but line of primary interest
ggplot(speech, aes(x = year, y = support, color = group)) +
  geom_point(alpha = .5) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 1.5) +
  scale_color_manual(values = c(Communist = "gray90", Militarist = "gray90",
                                `Gay Man` = "gray90", Racist = "gray30",
                                Antitheist = "gray90")) +
  scale_x_continuous(breaks = seq(1976, 2016, 5)) +
  scale_y_continuous(breaks = seq(.5, .9, .1)) +
  theme(legend.position = "bottom") +
  labs(x = "", y = "% Support Free Speech", color = "",
       title = "[8.3.c] Trends in Support for Free Speech for Each Group: 1976-2016")

# The same trend data separately for each political view
speech_views <- gss %>%
  filter(!is.na(polviews3)) %>%
  mutate(polviews3 = as_factor(polviews3)) %>%
  droplevels() %>%
  group_by(polviews3, year) %>%
  summarise(across(c(spkcom, spkmil, spkhomo, spkrac, spkath), ~ mean(.x, na.rm = TRUE)),
            .groups = "drop") %>%
  tidyr::pivot_longer(c(spkcom, spkmil, spkhomo, spkrac, spkath),
                      names_to = "group", values_to = "support") %>%
  mutate(group = factor(group, levels = c("spkcom", "spkmil", "spkhomo", "spkrac", "spkath"),
                        labels = c("Communist", "Militarist", "Gay Man", "Racist", "Antitheist")))

# A function that makes the trend graph for one political view
trend_graph <- function(view) {
  ggplot(filter(speech_views, polviews3 == view),
         aes(x = year, y = support, color = group)) +
    geom_smooth(method = "loess", se = FALSE, linewidth = 1.5) +
    scale_x_continuous(breaks = seq(1976, 2016, 10)) +
    scale_y_continuous(breaks = seq(.5, 1, .1), limits = c(.5, 1)) +
    theme(legend.position = "bottom") +
    labs(x = "", y = "", color = "", title = view)
}
lib <- trend_graph("Liberal")
mod <- trend_graph("Moderate")
con <- trend_graph("Conservative")

# 8.3.d - Combine into one graph with separate panels for political view
lib + mod + con +
  plot_annotation(title = "[8.3.d] Proportion Who Support Free Speech for Each Group")

# 8.3.e - guides = "collect" gives a single legend
lib + mod + con +
  plot_layout(guides = "collect") +
  plot_annotation(title = "[8.3.e] Proportion Who Support Free Speech for Each Group") &
  theme(legend.position = "bottom")


#### 8.4 Ridgeline Plots AKA Joy Plots ####

# Load data | covid cases in Europe from 2020 - 2023
covid <- read_dta("https://tdmize.github.io/data/data/covid_cases_europe.dta")
summary(select(covid, date, new_cases))
table(covid$country)

# Cases in each month, divided by each country's highest month
monthly <- covid %>%
  mutate(month = as.Date(cut(date, "month"))) %>%
  group_by(country, month) %>%
  summarise(cases = sum(new_cases, na.rm = TRUE), .groups = "drop_last") %>%
  mutate(height = cases / max(cases)) %>%
  ungroup()

# 8.4.a - default plot with filled in distributions
# scale = 1.5 lets each ridge overlap the one above it
ggplot(monthly, aes(x = month, y = country, height = height, fill = country)) +
  geom_ridgeline(scale = 1.5) +
  scale_fill_hue(guide = "none") +
  labs(x = "", y = "",
       title = "[8.4.a] Ridgeline plot of COVID-19 cases over time in different countries")

# 8.4.b - omit line at top of each distribution
ggplot(monthly, aes(x = month, y = country, height = height, fill = country)) +
  geom_ridgeline(scale = 1.5, color = NA) +
  scale_fill_hue(guide = "none") +
  labs(x = "", y = "",
       title = "[8.4.b] Ridgeline plot of COVID-19 cases over time in different countries")

# 8.4.c - Use a rainbow palette (turbo, one of the viridis palettes)
ggplot(monthly, aes(x = month, y = country, height = height, fill = country)) +
  geom_ridgeline(scale = 1.5, color = NA) +
  scale_fill_viridis_d(option = "turbo", guide = "none") +
  labs(x = "", y = "",
       title = "[8.4.c] Ridgeline plot of COVID-19 cases over time in different countries")

# 8.4.d - draw only lines instead of filling in distributions
ggplot(monthly, aes(x = month, y = country, height = height, color = country)) +
  geom_ridgeline(scale = 1.5, fill = NA) +
  scale_color_hue(guide = "none") +
  labs(x = "", y = "",
       title = "[8.4.d] Ridgeline plot of COVID-19 cases over time in different countries")

# 8.4.f - dark background; text and grid lines changed to work with it
ggplot(monthly, aes(x = month, y = country, height = height, fill = country)) +
  geom_ridgeline(scale = 1.5, color = NA) +
  scale_fill_viridis_d(option = "turbo", guide = "none") +
  theme(plot.background = element_rect(fill = "black"),
        panel.background = element_rect(fill = "black"),
        text = element_text(color = "white"),
        axis.text = element_text(color = "white"),
        panel.grid = element_line(color = "gray30")) +
  labs(x = "", y = "",
       title = "[8.4.f] Ridgeline plot of COVID-19 cases over time in different countries")

# 8.4.g - Just for fun -- one mimicking the Joy Division album cover
# Reversing the country order draws the top ridge first, so each ridge's black
# fill hides the ones behind it; limits = rev keeps the same top-to-bottom order
joy <- monthly %>%
  filter(month > as.Date("2021-05-01")) %>%
  mutate(country = factor(country, levels = rev(sort(unique(country)))))

ggplot(joy, aes(x = month, y = country, height = height)) +
  geom_ridgeline(scale = 4, fill = "black", color = "white", linewidth = .3) +
  scale_y_discrete(limits = rev) +
  theme_void() +
  theme(plot.background = element_rect(fill = "black"),
        plot.title = element_text(color = "white", face = "bold")) +
  labs(title = "[8.4.g] The Joy Division look")


#### 8.5 Area Plots ####

# zap_missing( ) turns Stata's extended missing values (.a, .b, ...) into NA
gss <- read_dta("https://tdmize.github.io/data/data/cda_gss.dta") %>%
  zap_missing()

# Proportion with and without a college degree in each year
shares <- gss %>%
  filter(!is.na(college)) %>%
  mutate(college = factor(college, levels = 0:1,
                          labels = c("No Degree", "College Degree"))) %>%
  count(year, college) %>%
  group_by(year) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

# 8.5.a - Show share of US population with a college degree over time
ggplot(shares, aes(x = year, y = prop, fill = college)) +
  geom_area(stat = "identity") +
  scale_x_continuous(breaks = seq(1972, 2022, 5)) +
  scale_y_continuous(breaks = seq(0, 1, .1)) +
  labs(x = "Year of Survey", y = "Proportion with college degree", fill = "",
       title = "[8.5.a] Change in proportion of U.S. population with college degree 1973 - 2021 (GSS)")

# 8.5.b - In R, plot the college degree area alone; no editing needed
ggplot(filter(shares, college == "College Degree"), aes(x = year, y = prop)) +
  geom_area(fill = cleanplots_colors("ltblue")) +
  scale_x_continuous(breaks = seq(1972, 2022, 5)) +
  scale_y_continuous(breaks = seq(0, 1, .1), limits = c(0, 1)) +
  labs(x = "Year of Survey", y = "Proportion with college degree",
       title = "[8.5.b] Change in proportion of U.S. population with college degree 1973 - 2021 (GSS)")

table(as_factor(gss$samesexop))

# Proportion in each opinion category in each year
opinions <- gss %>%
  filter(!is.na(samesexop), samesexop != 5) %>%
  mutate(samesexop = factor(samesexop, levels = 1:4,
                            labels = c("Always Wrong", "Almost Always Wrong",
                                       "Sometimes Wrong", "Not Wrong At All"))) %>%
  count(year, samesexop) %>%
  group_by(year) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

# 8.5.c Default
ggplot(opinions, aes(x = year, y = prop, fill = samesexop)) +
  geom_area(stat = "identity") +
  scale_x_continuous(breaks = seq(1973, 2018, 5)) +
  theme(legend.position = "bottom") +
  labs(x = "Year of Survey", y = "Proportion in each category", fill = "",
       title = "[8.5.c] Change in opinions of same-sex relationships 1973 - 2021 (GSS)")

# 8.5.d Switch to an ordinal color scale
ggplot(opinions, aes(x = year, y = prop, fill = samesexop)) +
  geom_area(stat = "identity") +
  scale_fill_viridis_d(direction = -1) +
  scale_x_continuous(breaks = seq(1973, 2018, 5)) +
  theme(legend.position = "bottom") +
  labs(x = "Year of Survey", y = "Proportion in each category", fill = "",
       title = "[8.5.d] Change in opinions of same-sex relationships 1973 - 2021 (GSS)")
