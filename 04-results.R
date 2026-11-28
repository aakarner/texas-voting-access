# 04-results.R
## Summarize demographics for the one-drop and all-drop scenarios
#
# Purpose: Combine the transit and auto travel times with the demographic
# data to produce the paper's figures and summary statistics.
#
# Run 02-auto-analysis.R and 03-demographic-analysis.R in the same R session
# first. This script uses objects they create:
#   - cut_times()                     from 02-auto-analysis.R
#   - voters_bgs, voters_bgs_plot,
#     tx_counties                     from 03-demographic-analysis.R
# It also uses pivot_longer() (tidyr) and annotation_scale() /
# annotation_north_arrow() (ggspatial), which are loaded by 03.
#
# Travel time measure: for transit, the mean travel time across all 108
# departure slices (see 01-transit-analysis.R), with unreachable slices set to
# 180 minutes. For auto, the single travel time from the network analysis.
#
# Outputs (in output/):
#   - Fig1_HarrisTimes.png  Harris County travel time maps
#   - Fig2_TravisTimes.png  Travis County travel time maps
# The summary tables are printed to the console rather than saved.

library(dplyr)
library(sf)
library(ggplot2)

## Load data -------------------------------------------------------------------

# PT travel times from every bg to drop-off locations with only one in each county
load("output/ttm_all_summary.RData")

# PT travel times from Harris and Travis bgs to full complement of drop-off locations
load("output/ttm_ht_summary.RData")

# Auto travel times from every bg to drop-off locations with only one in each county
load("output/auto_times_all.RData")

# Auto travel times from Harris and Travis bgs to full complement of drop-off locations
load("output/auto_times_ht.RData")

# Build data in long format

# Pre-process Harris and Travis transit data so that we have a consistent set of block groups included
# Assign max travel time of 180 mins
# Some Harris/Travis block groups can reach a drop-off location by transit
# when all locations are open, but cannot reach the single remaining location
# in the one-box scenario (so they are absent from ttm_summary). Add these
# block groups to the one-box scenario with the maximum 180-minute time so
# that both scenarios cover the same block groups.
loses_transit <- anti_join(ttm_ht_summary, filter(ttm_summary, toId %in% c("48201", "48453")), by = "fromId") %>%
  mutate(final_mean = 180)

# Stack all mode x scenario combinations into one long table with columns
# origin (block group GEOID), time (minutes), mode, scenario, and time_cuts
# (binned travel time for mapping).
all_modes <-
  rbind(
    mutate(select(ttm_summary, origin = fromId, time = final_mean), mode = "transit", scenario = "one drop-off"),
    mutate(select(loses_transit, origin = fromId, time = final_mean), mode = "transit", scenario = "one drop-off"),
    mutate(select(ttm_ht_summary, origin = fromId, time = final_mean), mode = "transit", scenario = "all drop-offs"),
    mutate(select(auto_times, origin = o_geoid, time = Total_TravelTime), mode = "auto", scenario = "one drop-off"),
    mutate(select(auto_times_ht, origin = o_geoid, time = auto_time), mode = "auto", scenario = "all drop-offs")
  ) %>%
  mutate(time_cuts = cut_times(time))

# Drop-off locations to plot on each map facet. All locations are tagged
# "all drop-offs"; the location that remained open under the proclamation
# (row 11 in Harris, row 4 in Travis) is copied into a new row tagged
# "one drop-off" so that it also appears on the one-box facets.
drop_off_locations_harris <- 
  st_read("data/drop-off locations/drop_locations_Harris_FINAL.shp") %>%
  mutate(scenario = "all drop-offs")
drop_off_locations_harris[13, ] <- drop_off_locations_harris[11, ]
drop_off_locations_harris[13, "scenario"] <- "one drop-off"
  
drop_off_locations_travis <- 
  st_read("data/drop-off locations/drop_locations_Travis_FINAL.shp") %>%
  mutate(scenario = "all drop-offs")
drop_off_locations_travis[5, ] <- drop_off_locations_travis[4, ]
drop_off_locations_travis[5, "scenario"] <- "one drop-off"

# Attach travel times to block group polygons and demographics for mapping
all_modes_bgs <- 
  voters_bgs_plot %>%
  inner_join(all_modes, by = c("GEOID" = "origin"))
  
# Voters living within walking or walk + transit distance of the drop off location
# tx_summary_transit <- 
#   st_drop_geometry(voters_bgs_times) %>%
#   filter(!is.na(transit_time)) %>%
#   summarize(tot = sum(cvap_est_total),
#             tot_Black = sum(cvap_est_Black),
#             tot_White = sum(cvap_est_White),
#             tot_Latinx = sum(cvap_est_Latinx),
#             tot_Asian = sum(cvap_est_Asian),
#             tot_zvh = sum(zv_voters))
# 
# tx_summary_total <- 
#   st_drop_geometry(voters_bgs_times) %>%
#   summarize(tot = sum(cvap_est_total),
#             tot_Black = sum(cvap_est_Black),
#             tot_White = sum(cvap_est_White),
#             tot_Latinx = sum(cvap_est_Latinx),
#             tot_Asian = sum(cvap_est_Asian),
#             tot_zvh = sum(zv_voters))
# 
# county_summary <- 
#   voters_bgs_times %>%
#   filter(COUNTYFP %in% transit_counties) %>%
#   group_by(COUNTYFP) %>%
#   summarize(bg_transit_time = sum(transit_time * zv_voters, na.rm = TRUE) / sum(zv_voters, na.rm = TRUE),
#             bg_auto_time = sum(auto_time * cvap_est_total - zv_voters) / sum(cvap_est_total - zv_voters)) %>%
#   inner_join(select(st_drop_geometry(tx_counties), COUNTYFP, NAME))

## Plot results ----------------------------------------------------------------

# Each map is a 2 x 2 grid of facets (scenario in rows, mode in columns).
# These small tables tell ggspatial which facet gets the scale bar (bottom
# left of the one drop-off / auto facet) and which gets the north arrow (top
# right of the all drop-offs / transit facet), so each appears only once.
scale_params <- tibble::tibble(
  scenario = c("one drop-off"),
  mode = c("auto"),
  width_hint = 0.25,
  location = c("bl"),
  unit_category = c("imperial")
)

na_params <- tibble::tibble(
  scenario = c("all drop-offs"),
  mode = c("transit"),
  location = c("tr")
)

# Harris County results
# Block groups are colored by binned travel time and drop-off locations are
# drawn as blue points. Mapping `shape = 21` inside aes() together with
# scale_continuous_identity() draws point shape 21 (a filled circle) and adds
# a "drop-off location" entry to the legend. coord_sf() crops the view to the
# Harris County area (limits in longitude/latitude).
ggplot() + 
  geom_sf(data = filter(all_modes_bgs, COUNTYFP == "201"), aes(col = time_cuts, fill = time_cuts)) + 
  geom_sf(data = tx_counties, col = grey(0.7), fill = "transparent") + 
  geom_sf(data = drop_off_locations_harris, aes(shape = 21), col = "gray", fill = "blue", size = 1.5) + 
  facet_grid(scenario ~ mode, switch = "y") + 
  xlab(NULL) + ylab(NULL) + 
  annotation_scale(aes(location = location, unit_category = unit_category), data = scale_params) + 
  annotation_north_arrow(aes(location = location), data = na_params, style = north_arrow_minimal) + 
  # coord_sf(xlim = c(1846977.57, 2040794.09), ylim = c(6263897.91, 6384129.30), default_crs = NULL, expand = FALSE) +
  coord_sf(xlim = c(-96, -94.85), ylim = c(29.5, 30.2), expand = TRUE) +
  scale_fill_viridis_d(name = "travel time (min) to nearest\ndrop-off location", option = "inferno", direction = -1) + 
  scale_color_viridis_d("travel time (min) to nearest\ndrop-off location", option = "inferno", direction = -1) + 
  scale_continuous_identity(name = NULL, aesthetics = "shape",labels = "drop-off location", guide = "legend") + 
  theme_bw() + 
  theme(axis.ticks = element_blank(), axis.title = element_blank(), 
        panel.background = element_blank(), axis.text = element_blank(),
        panel.grid = element_blank(), panel.spacing = unit(0, 
          "lines"), plot.background = element_blank())

ggsave("output/Fig1_HarrisTimes.png", bg = "white", width = 8, height = 4)

# Travis County results
# Same layout as the Harris map, cropped to the Travis County area.
ggplot() + 
  geom_sf(data = filter(all_modes_bgs, COUNTYFP == "453"), aes(col = time_cuts, fill = time_cuts)) + 
  geom_sf(data = tx_counties, col = "black", fill = "transparent") + 
  geom_sf(data = drop_off_locations_travis, aes(shape = 21), col = "gray", fill = "blue") + 
  facet_grid(scenario ~ mode, switch = "y") + 
  xlab(NULL) + ylab(NULL) + 
  coord_sf(xlim = c(-98.2, -97.35), ylim = c(30.0, 30.65), expand = TRUE) +
  scale_fill_viridis_d(name = "travel time to nearest\ndrop-off location (min)", option = "inferno", direction = -1) + 
  scale_color_viridis_d("travel time to nearest\ndrop-off location (min)", option = "inferno", direction = -1) + 
  scale_continuous_identity(name = NULL, aesthetics = "shape",labels = "drop-off location", guide = "legend") + 
  theme_bw() + 
  theme(axis.ticks = element_blank(), axis.title = element_blank(), 
        panel.background = element_blank(), axis.text = element_blank(),
        panel.grid = element_blank(), panel.spacing = unit(0, 
          "lines"), plot.background = element_blank())

ggsave("output/Fig2_TravisTimes.png", bg = "white", width = 8, height = 4)

# Weighted summaries for all counties/all modes/all groups
# 3-digit FIPS codes of counties with transit service, and of Harris and
# Travis. (Both are kept for reference; neither is used in the active code.)
transit_counties <- c("005", "029", "041", "113", "121", "141", "167", "201",
                     "291", "303", "339", "347", "355", "375", "439", "441", "453")

ht <- c("201", "453")

# Need data in a wider format to weight households by auto ownership
# One row per block group per scenario, with auto_time and transit_time in
# separate columns. Transit times are joined to auto times by `origin`;
# block groups with no feasible transit trip get NA for transit_time. The
# final right_join attaches voter counts and keeps every block group in
# voters_bgs, even those with no travel times.
all_modes_wide <-
  rbind(
    left_join(
      mutate(select(auto_times, origin = o_geoid, auto_time = Total_TravelTime), scenario = "one drop-off"),
      mutate(rbind(
        select(ttm_summary, origin = fromId, transit_time = final_mean),
        select(loses_transit, origin = fromId, transit_time = final_mean)))),
    left_join(
      mutate(select(auto_times_ht, origin = o_geoid, auto_time = auto_time), scenario = "all drop-offs"),
      mutate(select(ttm_ht_summary, origin = fromId, transit_time = final_mean)))
  ) %>%
  right_join(voters_bgs, by = c("origin" = "geoid_bg"))

# Blended time  
# results_summary <- 
#   all_modes_wide %>%
# #   mutate(transit_county = ifelse(county %in% transit_counties, 1, 0)) %>%
#   group_by(county, scenario) %>%
#   summarize(time_transit = sum(transit_time * cvap_est_total * zvh_share, na.rm = TRUE) / sum(cvap_est_total * zvh_share),
#             time_auto = sum(auto_time * cvap_est_total * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_total * (1 - zvh_share)),
#             time_black = (sum(transit_time * cvap_est_Black * zvh_share, na.rm = TRUE) + sum(auto_time * cvap_est_Black * (1 - zvh_share), na.rm = TRUE)) / sum(cvap_est_Black),
#             time_white = (sum(transit_time * cvap_est_White * zvh_share, na.rm = TRUE) + sum(auto_time * cvap_est_White * (1 - zvh_share), na.rm = TRUE)) / sum(cvap_est_White),
#             time_latinx = (sum(transit_time * cvap_est_Latinx * zvh_share, na.rm = TRUE) + sum(auto_time * cvap_est_Latinx * (1 - zvh_share), na.rm = TRUE)) / sum(cvap_est_Latinx),
#             time_asian = (sum(transit_time * cvap_est_Asian * zvh_share, na.rm = TRUE) + sum(auto_time * cvap_est_Asian * (1 - zvh_share), na.rm = TRUE)) / sum(cvap_est_Asian)
#             ) %>%
#   pivot_longer(time_transit:time_asian)
# 

# Just transit
# Population-weighted mean travel times by county and scenario:
#   time_transit = transit time weighted by voters in zero-vehicle households
#                  (CVAP x zvh_share)
#   time_auto    = auto time weighted by voters in households with a vehicle
#                  (CVAP x (1 - zvh_share))
#   time_<group> = transit time weighted by zero-vehicle voters of each
#                  race/ethnicity group
# Block groups with no transit time (NA) drop out of the numerator via
# na.rm = TRUE but still count in the denominator.
# The factor labels follow the alphabetical order of the column names
# (time_asian, time_auto, time_black, time_latinx, time_transit, time_white).
results_summary <- 
  all_modes_wide %>%
#   mutate(transit_county = ifelse(county %in% transit_counties, 1, 0)) %>%
  group_by(county, scenario) %>%
  summarize(time_transit = sum(transit_time * cvap_est_total * zvh_share, na.rm = TRUE) / sum(cvap_est_total * zvh_share),
            time_auto = sum(auto_time * cvap_est_total * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_total * (1 - zvh_share)),
            time_black = sum(transit_time * cvap_est_Black * zvh_share, na.rm = TRUE) / sum(cvap_est_Black * zvh_share),
            time_white = sum(transit_time * cvap_est_White * zvh_share, na.rm = TRUE) / sum(cvap_est_White * zvh_share),
            time_latinx = sum(transit_time * cvap_est_Latinx * zvh_share, na.rm = TRUE) / sum(cvap_est_Latinx * zvh_share),
            time_asian = sum(transit_time * cvap_est_Asian * zvh_share, na.rm = TRUE) / sum(cvap_est_Asian * zvh_share)
            ) %>%
  pivot_longer(time_transit:time_asian) %>%
  mutate(name = factor(name, labels = c("Asian", "auto\n(voters with vehicles available)", "Black", "Latinx", "transit\n(voters with no vehicles available)", "White")))

# Harris County results
filter(results_summary, county == "201")

# How many zero-vehicle voters in Harris in locations where public transit is not available?
all_modes_wide %>%
  group_by(county, scenario) %>%
  filter(county == "201" & is.na(transit_time)) %>%
  summarize(total_zvs = sum(cvap_est_total * zvh_share))

# Total zero-vehicle voters in Harris, for comparison with the count above
all_modes_wide %>%
  group_by(county, scenario) %>%
  filter(county == "201") %>%
  summarize(total_zvs = sum(cvap_est_total * zvh_share))

# Threshold analysis - how many lose 60-minute access? 
# Zero-vehicle voters in Harris by whether their mean transit time is within
# 60 minutes (threshold = 1), over 60 minutes (0), or unavailable (NA).
all_modes_wide %>%
  mutate(threshold = ifelse(transit_time <= 60, 1, 0)) %>%
  group_by(county, scenario, threshold) %>%
  filter(county == "201") %>%
  summarize(total_thresh = sum(cvap_est_total * zvh_share))

# Mean across the state
# Statewide averages combine Harris/Travis under one scenario with the rest
# of the state. Outside Harris and Travis, both scenarios are the same (one
# drop-off location per county), so only Harris/Travis rows are filtered by
# scenario.
ht_results <- 
  all_modes_wide %>%
  filter(county == "201" | county == "453")
  
rest_of_state <-
  all_modes_wide %>%
  filter(county != "201" & county != "453")

# statewide_summary_all <- 
#   rbind(rest_of_state,
#         filter(ht_results, scenario == "all drop-offs")) %>%
# #   mutate(transit_county = ifelse(county %in% transit_counties, 1, 0)) %>%
#   summarize(time_transit = sum(transit_time * cvap_est_total * zvh_share, na.rm = TRUE) / sum(cvap_est_total * zvh_share),
#             time_auto = sum(auto_time * cvap_est_total * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_total * (1 - zvh_share)),
#             time_black_t = sum(transit_time * cvap_est_Black * zvh_share, na.rm = TRUE) / sum(cvap_est_Black * zvh_share),
#             time_black_a = sum(auto_time * cvap_est_Black * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Black * (1 - zvh_share)),
#             time_white_t = sum(transit_time * cvap_est_White * zvh_share, na.rm = TRUE) / sum(cvap_est_White * zvh_share),
#             time_white_a = sum(auto_time * cvap_est_White * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_White * (1 - zvh_share)),
#             time_latinx_t = sum(transit_time * cvap_est_Latinx * zvh_share, na.rm = TRUE) / sum(cvap_est_Latinx * zvh_share),
#             time_latinx_a = sum(auto_time * cvap_est_Latinx * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Latinx * (1 - zvh_share)),
#             time_asian_t = sum(transit_time * cvap_est_Asian * zvh_share, na.rm = TRUE) / sum(cvap_est_Asian * zvh_share),
#             time_asian_a = sum(auto_time * cvap_est_Asian * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Asian * (1 - zvh_share)),
#             n = n()
#             ) %>%
#   pivot_longer(time_transit:time_asian_a)

# Statewide summary with all drop-off locations open in Harris and Travis.
# Unlike results_summary, the race/ethnicity times here are AUTO times,
# weighted by voters in households with a vehicle.
statewide_summary_all <- 
  rbind(rest_of_state,
        filter(ht_results, scenario == "all drop-offs")) %>%
#   mutate(transit_county = ifelse(county %in% transit_counties, 1, 0)) %>%
  summarize(time_transit = sum(transit_time * cvap_est_total * zvh_share, na.rm = TRUE) / sum(cvap_est_total * zvh_share),
            time_auto = sum(auto_time * cvap_est_total * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_total * (1 - zvh_share)),
            time_black = sum(auto_time * cvap_est_Black * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Black * (1 - zvh_share)),
            time_white = sum(auto_time * cvap_est_White * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_White * (1 - zvh_share)),
            time_latinx = sum(auto_time * cvap_est_Latinx * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Latinx * (1 - zvh_share)),
            time_asian = sum(auto_time * cvap_est_Asian * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Asian * (1 - zvh_share)),
            n = n()
            ) %>%
  pivot_longer(time_transit:time_asian)

# statewide_summary_one <- 
#   rbind(rest_of_state,
#         filter(ht_results, scenario == "one drop-off")) %>%
# #   mutate(transit_county = ifelse(county %in% transit_counties, 1, 0)) %>%
#   summarize(time_transit = sum(transit_time * cvap_est_total * zvh_share, na.rm = TRUE) / sum(cvap_est_total * zvh_share),
#             time_auto = sum(auto_time * cvap_est_total * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_total * (1 - zvh_share)),
#             time_black_t = sum(transit_time * cvap_est_Black * zvh_share, na.rm = TRUE) / sum(cvap_est_Black * zvh_share),
#             time_black_a = sum(auto_time * cvap_est_Black * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Black * (1 - zvh_share)),
#             time_white_t = sum(transit_time * cvap_est_White * zvh_share, na.rm = TRUE) / sum(cvap_est_White * zvh_share),
#             time_white_a = sum(auto_time * cvap_est_White * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_White * (1 - zvh_share)),
#             time_latinx_t = sum(transit_time * cvap_est_Latinx * zvh_share, na.rm = TRUE) / sum(cvap_est_Latinx * zvh_share),
#             time_latinx_a = sum(auto_time * cvap_est_Latinx * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Latinx * (1 - zvh_share)),
#             time_asian_t = sum(transit_time * cvap_est_Asian * zvh_share, na.rm = TRUE) / sum(cvap_est_Asian * zvh_share),
#             time_asian_a = sum(auto_time * cvap_est_Asian * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Asian * (1 - zvh_share)),
#             n = n()
#             ) %>%
#   pivot_longer(time_transit:time_asian_a)

# Statewide summary with only one drop-off location per county everywhere,
# computed the same way as statewide_summary_all.
statewide_summary_one <- 
  rbind(rest_of_state,
        filter(ht_results, scenario == "one drop-off")) %>%
#   mutate(transit_county = ifelse(county %in% transit_counties, 1, 0)) %>%
  summarize(time_transit = sum(transit_time * cvap_est_total * zvh_share, na.rm = TRUE) / sum(cvap_est_total * zvh_share),
            time_auto = sum(auto_time * cvap_est_total * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_total * (1 - zvh_share)),
            time_black = sum(auto_time * cvap_est_Black * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Black * (1 - zvh_share)),
            time_white = sum(auto_time * cvap_est_White * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_White * (1 - zvh_share)),
            time_latinx = sum(auto_time * cvap_est_Latinx * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Latinx * (1 - zvh_share)),
            time_asian = sum(auto_time * cvap_est_Asian * (1 - zvh_share), na.rm = TRUE) / sum(cvap_est_Asian * (1 - zvh_share)),
            n = n()
            ) %>%
  pivot_longer(time_transit:time_asian)