#########################################################################
### CCFRP data import and clean up
### CA Yellowtail rockfish assessment 2027
### Madison Sandquist
### 11/9/2026
### Adapted from Quillback 2025 Assessment files by Melissa Monk
#########################################################################
rm(list = ls(all = TRUE))
graphics.off()

library(RColorBrewer)
library(dplyr)
library(tidyr)
library(ggplot2)
library(here)
library(readr)


#species and area identifiers - eventually put in function
pacfinSpecies <- 'YTRK'
speciesName <- "yellowtail"
#CCFRP has their own species codes
ccfrpSpeciesCode <- "YTL"

setwd("~/Documents/GitHub/South_Yellowtail_CCFRP_index")
dir <- "~/Documents/GitHub/South_Yellowtail_CCFRP_index"
plot.dir <- "~/Documents/GitHub/South_Yellowtail_CCFRP_index/tables_figs"

dir.create(plot.dir, recursive = TRUE, showWarnings = FALSE)
#-------------------------------------------------------------------------------

#Read in data and basic cleanup
#Data are the CSV tables downloaded from DataONE (instead of the Access database)

#trips
trips <- read.csv("data-raw//1-Trip Information.csv")
#drifts
drifts <- read.csv("data-raw//3-Drift Information.csv")
#catches
catches <- read.csv("data-raw//4-Caught Fishes.csv")
#species
specieslu <- read.csv("data-raw//Fish Species.csv")
#cell locations
cellLocation <- read.csv("data-raw//Grid Cell Locations.csv")

#monitoring areas - the DataONE download has no "Monitoring Areas" table,
#so build it from the location table (one row per area)
areas <- read.csv("data-raw//CCFRP_location_table.csv") %>%
  distinct(Area.code = Area_Code, Name = Area,
           Monitoring.Group = Monitoring_Group)

#returned tags - not included in the DataONE download, so not read in

#columns have spaces - remove all spaces here
trips <- trips %>% rename_all(make.names)
catches <- catches %>% rename_all(make.names)
drifts <- drifts %>% rename_all(make.names)
specieslu <- specieslu %>% rename_all(make.names)
cellLocation <- cellLocation %>% rename_all(make.names)

#Fixed two instances of a space after month by hand in access database
#clean up trip table
trips <- trips %>%
  rename(tripID = Trip.ID,
         area = Area,
         site = Site..MPA..REF.,
         year = Year.Automatic,
         month = Month,
         day = Day,
         vessel = Vessel,
         captain = Captain,
         deckhand = Deckhand,
         boatAnglers = .Volunteer.Anglers,
         comments = Comments)

#clean up drift table
drifts <- drifts %>%
  rename(driftID = Drift.ID, 
         tripID = Trip.ID,
         tripCellID = ID.Cell.per.Trip, 
         gridCellID = Grid.Cell.ID,
         site = Site..MPA..REF., 
         driftTime = Drift.Time..hrs., 
         anglers = Total...Anglers.Fishing,
         startDepthft = Start.Depth..ft., 
         endDepthft = End.Depth..ft., 
         excludeDrift = Excluded.Drift.Comment,
         startLat = ST_LatDD, 
         startLong = ST_LonDD, 
         anglerHours = Total.Angler.Hrs,
         relief = Relief..1.3.)

#clean up catches table
catches <- catches %>%
  rename(fishID = Fish.ID,
         driftID = Drift.ID,
         speciesCode = Species.Code,
         tagID = Tag.ID,
         lengthcm = Length..cm.,
         gear = Gear.Type,
         station = Station..,
         anglerID = Angler.ID,
         sex = Sex,
         retained = Retained,
         recapture = Recapture,
         comments = Comments)

#clean up species look up table
specieslu <- specieslu %>%
  rename(speciesCode = Species.Code,
         commonName = Common.Name)

#clean up cell location
cellLocation <- cellLocation %>%
  rename(gridCellID = Grid.Cell.ID,
         area = Area,
         site = Site..MPA..REF.)

#clean up monitoring areas
#(MPA area and region are not in the DataONE location table)
areas <- areas %>%
  rename(area = Area.code,
         name = Name,
         monitoringGroup = Monitoring.Group)


#Join trip to areas
trips_areas <- left_join(trips, areas, by = "area")
#join trips_areas to drifts
drifts_trip_area <- left_join(drifts, trips_areas, by = "tripID")

#-------------------------------------------------------------------------------
# Collapse catches to drift level
#each line in the catch table is a single fish
Target_catches <- subset(catches, speciesCode == ccfrpSpeciesCode)

Target_catches <- Target_catches %>%
  group_by(driftID) %>%
  tally()
#Target is the number of fish by drift for the species you're interested in

colnames(Target_catches)[2] <- "Target"  #number of fish

#join drifts and catch info and make NA 0 where target species not observed
dat <- left_join(drifts_trip_area, Target_catches)
dat <- dat %>%
  mutate(
    Target = replace_na(Target, 0),
    area = substring(driftID, 1, 2) #pulls out the area sampled
  ) %>%
  mutate(effort = anglers * driftTime) %>%
  mutate(cpue = Target / effort) %>%
  rename(site = site.x)


#DO NOT use these lengths carte blanche if your species has a forked tail!
lengths <- catches %>%
  filter(speciesCode == ccfrpSpeciesCode)
lengths <- inner_join(lengths, drifts_trip_area, by = "driftID")

summary(lengths$Fork.Length..mm.)
summary(lengths$Total.Length..mm.)


lengths <- lengths %>%
  mutate(Forklengthcm = Fork.Length..mm./10,
         length_cm = coalesce(lengthcm, Forklengthcm)) %>%
  filter(!is.na(length_cm))



summary(lengths$Fork.Length..mm.)
summary(lengths$Total.Length..mm.)

#-------------------------------------------------------------------------------
#how many drifts with target species by MPA
total_effort <- dat %>% 
  group_by(name) %>%
  summarise(total_effort = sum(effort, na.rm=TRUE))

#total of the target species 
total_target <- dat %>% group_by(name) %>%
  summarise(total_target = sum(Target))

totals <- inner_join(total_effort, total_target) %>%
  mutate(total_cpue = total_target/total_effort)

#how often sites (500 m x 500m cell) sampled
sites_sampled <- dat %>%
  group_by(name, year) %>%
  tally() %>%
  pivot_wider(names_from = name, values_from = n)

#-------------------------------------------------------------------------------


ggplot(dat %>% filter(cpue>0, cpue <20), aes(cpue, fill = name)) +
  geom_boxplot() +
  scale_color_viridis_d()

ggsave(file = file.path(plot.dir, "ccfrp_cpue_name.png"), width = 7, height = 7)



#removed from the data in the process file where it's documented
#remove here for plotting purposes
#left over from qb assessment, but removing all southern MPAs

name.remove = c( "Anacapa Island", "Laguna Beach","Point Conception", "Reading Rock",
                 "South La Jolla", "Swamis", "Trinidad", "Carrington Point")

#dat <- dat %>% filter(!name %in% name.remove)



#average cpue
cpue_summary <- dat %>% 
  group_by(year,name,site) %>%
  mutate(avg_cpue = mean(cpue))

#plot
ggplot(cpue_summary %>% filter(!name %in% name.remove), aes(x = year , y = avg_cpue, color = site)) +
  geom_point(size = 1) +
  geom_line() +
  facet_wrap(~name) +
  xlab("Year") + ylab("Average CPUE") +
  scale_color_viridis_d(begin = .5, end = .8)
ggsave(file = file.path(plot.dir, "ccfrp_cpue_site_name.png"), width = 7, height = 7)


ggplot(lengths %>% filter(!name %in% name.remove), aes(lengthcm, fill = site.x)) +
  geom_density(alpha = .5) +
  facet_wrap(~name) +
  xlab("Length cm") + ylab("Density") +
  scale_fill_viridis_d("Site")
ggsave(file = file.path(plot.dir, "ccfrp_lengths_by_mpa.png"), width = 7, height = 7)


#-------------------------------------------------------------------------------
#look at depth data
summary(dat$startDepthft)
#NAs for 679
summary(dat$endDepthft)
#NAs for 1888 sites

#see how much depth changes within a drift when available
ggplot(dat, aes(x = startDepthft , y = endDepthft, color = name)) +
  geom_point(alpha = .5) +
  xlab("Start depth (ft)") + ylab(" End depth (ft)") +
  scale_color_viridis_d()
ggsave(file = file.path(plot.dir, "ccfrp_start_end_depth.png"), width = 7, height = 7)

#where are the depth NA's
aa <- subset(dat, is.na(startDepthft))
summary(as.factor(aa$monitoringGroup))


## most of the NAs are from HSU - 652
bb <- subset(dat, is.na(endDepthft))
summary(as.factor(bb$monitoringGroup))
#mostly humboldt that doesn't have depth
bb <- bb %>% 
  filter(monitoringGroup == "HSU")

#which cells missing any depth info
cc <- dat %>% 
  group_by(gridCellID) %>%
  summarise(SdepthMean = mean(startDepthft, na.rm = T))
View(cc)


#read in the GIS interpreted depths
#Rebecca Miller took all of the recorded start and end lat/long information from
# each drift and used the 2m resolution bathymetry layer and the 90m  resolution
#bathymetry layer to interpret depths
#These Excel files are not part of the DataONE download. If you don't have
#them, this section is skipped and depth is just the recorded start depth.
gis.files <- file.path(dir, "data-raw", c("ccfrp_for_arc_Start_copy.csv",
                                          "ccfrp_for_arc_End_copy.csv"))
file.exists(gis.files)   # should now be TRUE TRUE

if (all(file.exists(gis.files))) {
  gis.start.depth1 <- readr::read_csv(gis.files[1])
  gis.end.depth1   <- readr::read_csv(gis.files[2])
  
  # convert negative depth in meters to positive feet
  gis.start.depth <- gis.start.depth1 %>%
    dplyr::select(Drift_ID, Depth_2m, Depth90m, Grid_Cell_ID) %>%
    mutate(across(c(Depth_2m, Depth90m), ~ suppressWarnings(as.numeric(.x))),
           gis.start.2mtoft  = -Depth_2m * 3.281,
           gis.start.90mtoft = -Depth90m * 3.281) %>%
    dplyr::select(-Depth_2m, -Depth90m)
  
  gis.end.depth <- gis.end.depth1 %>%
    dplyr::select(Drift_ID, Depth2m, Depth90m, Grid_Cell_ID) %>%
    mutate(across(c(Depth2m, Depth90m), ~ suppressWarnings(as.numeric(.x))),
           gis.end.2mtoft  = -Depth2m * 3.281,
           gis.end.90mtoft = -Depth90m * 3.281) %>%
    dplyr::select(-Depth2m, -Depth90m)
  
  # join on IDs only (previously also joined on Depth90m by accident)
  gis.depth <- left_join(gis.start.depth, gis.end.depth,
                         by = c("Drift_ID", "Grid_Cell_ID")) %>%
    rename(driftID = Drift_ID) %>%
    filter(Grid_Cell_ID %in% dat$gridCellID)
  
  ggplot(gis.depth, aes(gis.start.2mtoft, gis.start.90mtoft)) + geom_point()
  
  # cell-level mean GIS depth; NaN or <= 0 treated as missing
  gis.depth.cell <- gis.depth %>%
    group_by(Grid_Cell_ID) %>%
    summarise(meanSGisDepth   = mean(gis.start.2mtoft,  na.rm = TRUE),
              meanSGisDepth90 = mean(gis.start.90mtoft, na.rm = TRUE),
              meanEGisDepth   = mean(gis.end.2mtoft,    na.rm = TRUE)) %>%
    mutate(across(starts_with("mean"), ~ ifelse(is.nan(.x) | .x <= 0, NA, .x))) %>%
    rename(gridCellID = Grid_Cell_ID)
  
  # recorded depth first, then GIS 2 m cell mean, then GIS 90 m cell mean
  dat <- dat %>%
    left_join(gis.depth.cell %>% dplyr::select(gridCellID, meanSGisDepth, meanSGisDepth90),
              by = "gridCellID") %>%
    mutate(depth = coalesce(startDepthft, meanSGisDepth, meanSGisDepth90))
} else {
  message("GIS depth files not found - using recorded start depth only")
  dat <- dat %>% mutate(depth = startDepthft)
}

sum(is.na(dat$depth)) #no NAs

ggplot(dat, aes(x = depth, y = startDepthft)) + geom_point()


#-----------------------------------------------------------                        -------------------
#save the data or save it and just open the process_ccfrp R script
save(dat, areas, catches, lengths, cellLocation, drifts, specieslu,
     file = file.path("ccfrp.RData"))

