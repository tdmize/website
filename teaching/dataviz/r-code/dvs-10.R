## Data Visualization: 10 - Maps
## R code for all of the examples at https://www.trentonmize.com/teaching/dataviz/10/
## Trenton Mize

library(haven)              # load Stata datasets
library(ggplot2)            # main graphics package
library(dplyr)              # data manipulation tools
library(patchwork)          # combine graphs
library(sf)                 # map data
library(tigris)             # US maps from the Census Bureau
library(rnaturalearth)      # world maps
library(biscale)            # bivariate maps
library(cleanplots)         # Mize's graphics scheme

## Use cleanplots colors, markers, lines, and theme for all graphs ##
cleanplots_defaults()
theme_update(plot.title.position = "plot")   # titles start at left edge of graph
options(tigris_use_cache = TRUE)   # save the downloaded maps to reuse


#### 10.1 Map Projections ####

## US Map ##
# States (cb = TRUE gives simplified boundaries made for maps)
us_states <- states(cb = TRUE, resolution = "20m", progress_bar = FALSE)

lower48 <- us_states %>%
  filter(!STUSPS %in% c("AK", "HI", "PR"))

# 10.1.a - no projection: longitude and latitude used directly as x and y
ggplot(lower48) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=eqc") +
  theme_void() +
  labs(title = "[10.1.a] US Map with No Projection - xy Coordinates")

# 10.1.b - Mercator projection
ggplot(lower48) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=merc") +
  theme_void() +
  labs(title = "[10.1.b] US Map with Mercator Projection")

# 10.1.c - Albers projection (EPSG:5070 is the standard Albers projection for the US)
ggplot(lower48) +
  geom_sf(fill = "white") +
  coord_sf(crs = 5070) +
  theme_void() +
  labs(title = "[10.1.c] US Map with Albers Projection")

# 10.1.d - Albers projection with AK and HI moved to the left of the lower 48
us_states %>%
  filter(STUSPS != "PR") %>%
  shift_geometry(position = "outside") %>%
  ggplot() +
  geom_sf(fill = "white") +
  theme_void() +
  labs(title = "[10.1.d] US Map with Albers Projection")

## Single State (Indiana) ##
indiana <- counties(state = "IN", cb = TRUE, progress_bar = FALSE)

# 10.1.e - save each Indiana map; they are shown side by side below
indiana_xy <- ggplot(indiana) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=eqc") +
  theme_void() +
  labs(title = "[10.1.e] No Projections: xy-coordinates")

# 10.1.f
indiana_albers <- ggplot(indiana) +
  geom_sf(fill = "white") +
  coord_sf(crs = 5070) +
  theme_void() +
  labs(title = "[10.1.f] Albers Projection")

# 10.1.g
indiana_mercator <- ggplot(indiana) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=merc") +
  theme_void() +
  labs(title = "[10.1.g] Mercator Projection")

# Show the three Indiana maps side by side (patchwork)
indiana_xy + indiana_albers + indiana_mercator

## World Map ##
world <- ne_countries(returnclass = "sf")

# 10.1.h
ggplot(world) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=eqc") +
  theme_void() +
  labs(title = "[10.1.h] No Projection - xy-coordinates; Including Antarctica")

# 10.1.i - drop Antarctica
world_noant <- world %>%
  filter(continent != "Antarctica")

ggplot(world_noant) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=eqc") +
  theme_void() +
  labs(title = "[10.1.i] No Projection - xy-coordinates; Excluding Antarctica")

# 10.1.j
ggplot(world_noant) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=merc") +
  theme_void() +
  labs(title = "[10.1.j] Mercator Projection")

# 10.1.k - Robinson projection
ggplot(world_noant) +
  geom_sf(fill = "white") +
  coord_sf(crs = "+proj=robin") +
  theme_void() +
  labs(title = "[10.1.k] Robinson Projection")

# 10.1.l - A refined world map: regions in color with white borders and grid lines
ggplot(world_noant) +
  geom_sf(aes(fill = region_wb), color = "white", linewidth = .1) +
  scale_fill_brewer(palette = "Set2") +
  coord_sf(crs = "+proj=robin") +
  theme_void() +
  theme(panel.grid.major = element_line(color = "gray85"),   # longitude and latitude lines
        legend.position = "bottom") +
  labs(fill = "", title = "[10.1.l] Robinson Projection - Customized")


#### 10.2-10.7 Choropleth Maps ####

# State level US data merged onto the map of the lower 48 states (Albers projection)
usstates <- read_dta("https://tdmize.github.io/data/data/usstates.dta")

states_map <- states(cb = TRUE, resolution = "20m", progress_bar = FALSE) %>%
  filter(!STUSPS %in% c("AK", "HI", "PR")) %>%
  st_transform(5070) %>%
  left_join(select(usstates, GEOID, lgbpolicy, clintonwon, pcttrump, propclint, shift_pct),
            by = "GEOID")

# 10.2.a - LGB Policy
ggplot(states_map) +
  geom_sf(aes(fill = as_factor(lgbpolicy))) +
  scale_fill_manual(values = c("white", "pink")) +
  theme_void() +
  labs(fill = "", title = "[10.2.a] LGB Employment Discrimination Policies by State")

# County level US data: GEOID is the 5 digit county code, e.g., "01001"
uscounty <- read_dta("https://tdmize.github.io/data/data/uscounty.dta") %>%
  mutate(GEOID = sprintf("%05d", county))

indiana_map <- counties(state = "IN", cb = TRUE, progress_bar = FALSE) %>%
  left_join(select(uscounty, GEOID, pct_college, popu2016), by = "GEOID") %>%
  mutate(college = cut(pct_college, breaks = c(0, 12.5, 20, 27.5, 35, 42.5, 100),
                       labels = c("0 - 12.5%", "12.5 - 20%", "20 - 27.5%",
                                  "27.5 - 35%", "35 - 42.5%", "42.5 +")),
         population = cut(popu2016 / 1000, breaks = c(0, 10, 25, 50, 100, 200, 1000),
                          labels = c("0 - 10k", "10 - 25k", "25 - 50k",
                                     "50 - 100k", "100 - 200k", "200k+")))

# 10.5.a - saved; shown with 10.5.b below
indiana_college <- ggplot(indiana_map) +
  geom_sf(aes(fill = college)) +
  scale_fill_grey(start = 1, end = 0) +             # white to black
  guides(fill = guide_legend(reverse = TRUE)) +     # highest group at top
  theme_void() +
  labs(fill = "", title = "[10.5.a] % Adults in County with\nCollege Degree - 2016")

# 10.5.b
indiana_pop <- ggplot(indiana_map) +
  geom_sf(aes(fill = population)) +
  scale_fill_grey(start = 1, end = 0) +
  guides(fill = guide_legend(reverse = TRUE)) +
  theme_void() +
  labs(fill = "", title = "[10.5.b] Population Size per\nCounty - 2016")

# Show the two maps side by side (patchwork)
indiana_college + indiana_pop

# World countries; income_grp holds the World Bank income groups
world <- ne_countries(returnclass = "sf") %>%
  filter(continent != "Antarctica")

# 10.6.a - 5 Income Groups (Mercator projection)
ggplot(world) +
  geom_sf(aes(fill = income_grp), linewidth = .1) +
  scale_fill_brewer(palette = "Greens", direction = -1) +   # darkest for highest income
  coord_sf(crs = "+proj=merc") +
  theme_void() +
  labs(fill = "", title = "[10.6.a]")

# 10.6.b - switch to xy coordinates with no projection
ggplot(world) +
  geom_sf(aes(fill = income_grp), linewidth = .1) +
  scale_fill_brewer(palette = "Greens", direction = -1) +
  coord_sf(crs = "+proj=eqc") +
  theme_void() +
  labs(fill = "", title = "[10.6.b] Using xy coordinates with no projection")

# 10.2.b - 2016 US Election - Mapping Who Won Each State (Binary)
ggplot(states_map) +
  geom_sf(aes(fill = factor(clintonwon, labels = c("Trump", "Clinton")))) +
  scale_fill_manual(values = c("red", "blue")) +
  theme_void() +
  labs(fill = "", title = "[10.2.b] 2016 US Presidential Election Results")

# 10.2.c - Red for % Republican: also exclude DC
states_map %>%
  filter(STUSPS != "DC") %>%
  ggplot() +
  geom_sf(aes(fill = pcttrump)) +
  scale_fill_steps(low = "mistyrose", high = "darkred", breaks = seq(.2, .7, .05),
                   limits = c(.2, .7), labels = scales::label_percent(accuracy = 1)) +
  theme_void() +
  theme(legend.key.height = unit(3, "lines")) +   # taller legend so labels fit
  labs(fill = "", title = "[10.2.c] Percent of Votes Cast for Trump - 2016 US Election")

# 10.2.e - Blue to Red for % Democrat -> Republican
states_map %>%
  filter(STUSPS != "DC") %>%
  ggplot() +
  geom_sf(aes(fill = propclint)) +
  scale_fill_steps2(low = "red", mid = "white", high = "blue", midpoint = .5,
                    breaks = c(.2, .3, .375, .425, .475, .525, .575, .625, .7, .8),
                    limits = c(.2, .8), labels = scales::label_percent(accuracy = .1)) +
  theme_void() +
  theme(legend.key.height = unit(3, "lines"), legend.title = element_text()) +
  labs(fill = "% Vote for Clinton",
       title = "[10.2.e] Percent of Votes Cast for Clinton - 2016 US Election")

# 10.2.f - Shift in Turnout 2012 to 2016
states_map %>%
  filter(STUSPS != "DC") %>%
  ggplot() +
  geom_sf(aes(fill = shift_pct)) +
  scale_fill_steps2(low = "goldenrod3", mid = "white", high = "purple", midpoint = 0,
                    breaks = seq(-.05, .05, .01), limits = c(-.05, .05),
                    labels = scales::label_percent(accuracy = 1)) +
  theme_void() +
  theme(legend.key.height = unit(3, "lines")) +
  labs(fill = "", title = "[10.2.f] Percent Change in Voter Turnout from 2012 to 2016 US Election")

# Counties of the lower 48 states (Albers projection), with 2016 county lines to match the data
counties_map <- counties(cb = TRUE, resolution = "20m", year = 2016, progress_bar = FALSE) %>%
  filter(!STATEFP %in% c("02", "15", "72")) %>%     # drop AK, HI, and PR
  st_transform(5070) %>%
  left_join(select(uscounty, GEOID, propclinton, total_votes_2016, shiftgop), by = "GEOID")

# 10.3.a - saved as county_pres to use again in 10.4.a
county_pres <- ggplot(counties_map) +
  geom_sf(aes(fill = propclinton), linewidth = .05) +
  scale_fill_steps2(low = "red", mid = "white", high = "blue", midpoint = .5,
                    breaks = c(0, .2, .35, .45, .55, .65, .8, 1),
                    limits = c(0, 1), labels = scales::label_percent(accuracy = 1)) +
  theme_void() +
  theme(legend.key.height = unit(2, "lines")) +
  labs(fill = "% Vote for Clinton",
       title = "[10.3.a] Percent of Votes Cast for Clinton/Trump - 2016 US Election")

county_pres

# 10.3.b - custom groups made with cut( )
counties_map %>%
  filter(!is.na(total_votes_2016)) %>%     # drop the few counties with no vote count
  mutate(votes = cut(total_votes_2016,
                     breaks = c(0, 25000, 50000, 100000, 150000, 200000,
                                300000, 500000, 1000000, 2000000, 3000000),
                     labels = c("0 - 25k", "25 - 50k", "50 - 100k", "100 - 150k",
                                "150 - 200k", "200 - 300k", "300 - 500k",
                                "500 - 1 mil", "1 - 2 mil", "2 - 3 mil"))) %>%
  ggplot() +
  geom_sf(aes(fill = votes), linewidth = .05) +
  scale_fill_grey(start = 1, end = .1) +
  guides(fill = guide_legend(reverse = TRUE)) +
  theme_void() +
  labs(fill = "Number of Votes",
       title = "[10.3.b] Total Number of Votes in Presidential Election - 2016")

# 10.3.c
ggplot(counties_map) +
  geom_sf(aes(fill = shiftgop), linewidth = .05) +
  scale_fill_steps2(low = "blue", mid = "white", high = "red", midpoint = 0,
                    breaks = seq(-.25, .25, .05), limits = c(-.25, .25),
                    labels = scales::label_percent(accuracy = 1)) +
  theme_void() +
  theme(legend.key.height = unit(3, "lines")) +
  labs(fill = "", title = "[10.3.c] Shift in Percent of Vote for GOP: 2012 to 2016")

# Overall results
votes <- data.frame(candidate = c("Clinton", "Trump"), percent = c(48.18, 46.09))

# 10.4.a
bar_pres <- ggplot(votes, aes(x = percent, y = candidate, fill = candidate)) +
  geom_col(width = .5) +
  geom_vline(xintercept = 50) +
  scale_fill_manual(values = c("blue", "red"), guide = "none") +
  scale_x_continuous(breaks = seq(0, 60, 10), limits = c(0, 60)) +
  labs(x = "", y = "", title = "[10.4.a] Percent of Vote")

# Stack the bar chart on top of the county map from 10.3.a (patchwork)
bar_pres / county_pres +
  plot_layout(heights = c(1, 4))

# 10.4.b - Dot plot of State level election results (DC dropped)
usstates %>%
  filter(NAME != "District of Columbia") %>%
  mutate(winner = factor(clintonwon, levels = c(1, 0),
                         labels = c("States Clinton Won", "States Trump Won"))) %>%
  ggplot(aes(x = propclint, y = reorder(NAME, -propclint), color = winner)) +
  geom_point(size = 2) +
  geom_vline(xintercept = .5) +
  scale_color_manual(values = c("blue", "red")) +
  scale_x_continuous(breaks = seq(.2, .8, .1)) +
  theme(axis.text.y = element_text(size = 7)) +
  labs(x = "[10.4.b] Percent of Two Party Vote for Clinton", y = "", color = "")


#### Other Useful Map Commands ####

# County level US data: GEOID is the 5 digit county code, e.g., "01001"
uscounty <- read_dta("https://tdmize.github.io/data/data/uscounty.dta") %>%
  mutate(GEOID = sprintf("%05d", county))

# Counties of the lower 48 states (Albers projection), with 2016 county lines to match the data
counties_map <- counties(cb = TRUE, resolution = "20m", year = 2016, progress_bar = FALSE) %>%
  filter(!STATEFP %in% c("02", "11", "15", "72")) %>%   # drop AK, DC, HI, and PR
  st_transform(5070) %>%
  inner_join(select(uscounty, GEOID, pctromney, pcttrump), by = "GEOID")

# Split each vote share into thirds (low, middle, high): 9 combinations
bivar <- bi_class(counties_map, x = pctromney, y = pcttrump, style = "quantile", dim = 3)

# 10.7.a - the map
bivar_map <- ggplot(bivar) +
  geom_sf(aes(fill = bi_class), color = "white", linewidth = .05, show.legend = FALSE) +
  bi_scale_fill(pal = "GrPink", dim = 3) +
  theme_void() +
  labs(title = "[10.7.a] Share of vote for Romney (2012) and Trump (2016)")

# The color key
bivar_key <- bi_legend(pal = "GrPink", dim = 3, size = 8,
                       xlab = "Higher % Romney", ylab = "Higher % Trump")

# Put the key in the lower left corner of the map (patchwork)
bivar_map + inset_element(bivar_key, left = 0, bottom = 0, right = .25, top = .35)
