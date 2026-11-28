# 01-transit-analysis.R
#
# Purpose: Calculate public transit (walk + transit) travel times from every
# Texas census block group to ballot drop-off locations using r5r.
#
# Two scenarios are modeled:
#   1. "One drop-off": every county has a single drop-off location (the
#      situation created by the October 2020 Texas governor's proclamation).
#   2. "All drop-offs": Harris and Travis counties keep their full set of
#      drop-off locations (12 in Harris, 4 in Travis).
#
# Inputs (in data/):
#   - GTFS_final/           OSM street network + GTFS transit feeds for r5r
#   - CenPop2010_Mean_BG48.txt  2010 population-weighted block group centroids
#   - drop-off locations/   Shapefiles of drop-off locations
#
# Outputs (in output/):
#   - ttm_all_full.RData     Raw travel time matrix, one-box scenario
#   - ttm_all_summary.RData  Mean travel times by block group, one-box scenario
#   - ttm_ht_full.RData      Raw travel time matrix, Harris/Travis all-box scenario
#   - ttm_ht_summary.RData   Mean travel times by block group, Harris/Travis
#                            all-box scenario

library(tidycensus)
library(tigris)

# allocate RAM memory to Java
# r5r runs on Java, so the memory setting must be made before r5r is loaded.
# JAVA_HOME points to a JDK 11 install on Windows; edit for your own machine.
options(java.parameters = "-Xmx2G")
Sys.setenv(JAVA_HOME='C:\\Program Files\\Java\\jdk-11.0.10')
Sys.setenv(TZ = 'America/Chicago')

# 1) build transport network, pointing to the path where OSM and GTFS data are stored
library(r5r)
library(dplyr)
library(sf)
path <- ("data/GTFS_final")
r5r_core <- setup_r5(data_path = path, verbose = FALSE)

# Load origin/destination points

# counties with feeds
# Counties served by at least one of the GTFS feeds in data/GTFS_final.
# (Kept for reference; not used further in this script.)
transit_counties <- c(
  "Angelina",
  "Bexar", 
  "Brazos",
  "Dallas",
  "Denton",
  "El Paso",
  "Galveston",
  "Harris",
  "Jones",
  "Liberty",
  "Lubbock",
  "Montgomery",
  "Nacogdoches",
  "Nueces",
  "Potter",
  "Runnels",
  "Tarrant",
  "Taylor",
  "Travis")

# Origins: Census Bureau 2010 population-weighted centroids for every Texas
# block group (state FIPS 48). FIPS components are read as character to keep
# leading zeros, then concatenated into the 12-digit block group GEOID.
origins <- 
  read.csv(
    "data/CenPop2010_Mean_BG48.txt",
    colClasses = c("character", "character", "character", "character",
                   "numeric", "numeric", "numeric")) %>%
  mutate(geoid = paste0(STATEFP, COUNTYFP, TRACTCE, BLKGRPCE)) %>%
  st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326, agr = "constant")
  
# Destinations for the one-box scenario: a single drop-off location in each of
# Texas's 254 counties. GEOID10 is the 5-digit county FIPS code (state + county).
drop_off_locations_254 <- 
  st_read("data/drop-off locations/drop_locations_254.shp")

# destn_boxes <- inner_join(
#   drop_off_locations_254, 
#   select(st_drop_geometry(origins), COUNTYFP),
#   by = c("COUNTYFP10" = "COUNTYFP"))

# Subregion is county in the code below
# Destinations for the all-box scenario: every drop-off location in Harris
# (county FIPS 201) and Travis (county FIPS 453). Each location is tagged only
# with its 3-digit county code, so several destinations share the same ID.
drop_off_locations_ht <- 
  rbind(
  mutate(select(st_read("data/drop-off locations/drop_locations_Harris_FINAL.shp"), geometry), COUNTYFP = "201"),
  mutate(select(st_read("data/drop-off locations/drop_locations_Travis_FINAL.shp"), geometry), COUNTYFP = "453"))
  
# Set routing parameters
mode <- c("WALK", "TRANSIT")
max_walk_dist <- 5000   # meters
max_trip_duration <- 180 # minutes
# departure_datetime <- as.POSIXct("10-27-2020 12:00:00", format = "%m-%d-%Y %H:%M:%S")

# 5-minute blocks between 9am and 6pm central (8 and 5 mountain)
# Travel times vary with transit schedules, so trips are routed at many
# departure times on Tuesday, October 27, 2020 (one week before Election Day).
# The day is split into 108 five-minute windows (9:00 to 17:55), and each
# departure time is jittered by a random 0-300 seconds within its window.
# The seed makes the random departure times reproducible.
set.seed(732)
departure_datetimes <- 
  seq(as.POSIXct("10-27-2020 9:00:00", format = "%m-%d-%Y %H:%M:%S"), 
      as.POSIXct("10-27-2020 17:55:00", format = "%m-%d-%Y %H:%M:%S"), 
      by = "5 min") +
  runif(108, 0, 300)

attr(departure_datetimes, "tzone") <- "" # This shouldn't be necessary 

# Travel time matrix for the entire state with one box - every origin to every box
# For each departure time, compute a travel time matrix from every block group
# to every county's drop-off location, record the departure time in `slice`,
# and stack the results into one long data frame. OD pairs that cannot be
# completed within max_trip_duration are omitted by r5r.
# This step is slow; the saved result can be reloaded with the load() call below.
ttm_all <- 
  do.call(
    rbind,
      lapply(departure_datetimes, 
             function(x) {
               ttm_now <- 
                 travel_time_matrix(
                    r5r_core,
                    origins = select(origins, geoid, geometry),
                    destinations = select(drop_off_locations_254, GEOID10, geometry),
                    mode = mode,
                    departure_datetime = x,
                    max_walk_dist = max_walk_dist,
                    max_trip_duration = max_trip_duration,
                    verbose = FALSE)
               ttm_now$slice <- x
               
               return(ttm_now)
             })
  )

save(ttm_all, file = "output/ttm_all_full.RData")
load(file = "output/ttm_all_full.RData")

# Include only origins with their destination drop box in the same county
# Calculate total trip count
# fromId is the 12-digit block group GEOID, so its first five characters are
# the state + county FIPS code, which matches the drop-off location's GEOID10.
#
# For each block group:
#   mean_time  = mean travel time over the departure slices with a feasible trip
#   trips      = number of slices (out of 108) with a feasible trip
#   final_mean = mean over all 108 slices, where any slice without a feasible
#                trip is assigned the 180-minute maximum travel time
ttm_summary <- ttm_all %>%
  mutate(fromCty = substr(fromId, 1, 5)) %>%
  filter(fromCty == toId) %>%
  group_by(fromId, toId) %>%
  summarize(mean_time = mean(travel_time),
            trips = n(),
            final_mean = ((108 - trips) * 180 + trips * mean_time) / 108)
 
# table(ttm_all$trips) # Most OD pairs have times for all slices
# Set others at max time - 180 for purposes of averaging 

save(ttm_summary, file = "output/ttm_all_summary.RData")

# Travel time matrix for Harris and Travis only, routing each block group in
# those two counties to every drop-off location in both counties, at each
# departure time.
ttm_ht <- 
  do.call(
    rbind,
      lapply(departure_datetimes, 
             function(x) {
               ttm_now <- 
                 travel_time_matrix(
                    r5r_core,
                    origins = select(filter(origins, COUNTYFP %in% c("201", "453")), geoid, geometry),
                    destinations = select(drop_off_locations_ht, COUNTYFP, geometry),
                    mode = mode,
                    departure_datetime = x,
                    max_walk_dist = max_walk_dist,
                    max_trip_duration = max_trip_duration,
                    verbose = FALSE)
               ttm_now$slice <- x
               
               return(ttm_now)
             })
  )

save(ttm_ht, file = "output/ttm_ht_full.RData")

# Include only origins with their destination drop box in the same county
# Calculate total trip count
# Here toId is the 3-digit county code, so characters 3-5 of the block group
# GEOID are compared against it. Because each county has several drop-off
# locations, the first summarize() keeps the fastest (nearest) location for
# each block group and departure slice. The second summarize() then averages
# across slices exactly as in ttm_summary above, with missing slices set to
# 180 minutes.
ttm_ht_summary <- ttm_ht %>%
  mutate(fromCty = substr(fromId, 3, 5)) %>%
  filter(fromCty == toId) %>%
  group_by(fromId, toId, slice) %>%
  summarize(travel_time = min(travel_time)) %>%
  summarize(mean_time = mean(travel_time),
            trips = n(),
            final_mean = ((108 - trips) * 180 + trips * mean_time) / 108)

save(ttm_ht_summary, file = "output/ttm_ht_summary.RData")

# Shut down the r5r Java process and free its memory
stop_r5(r5r_core)
rJava::.jgc(R.gc = TRUE)
