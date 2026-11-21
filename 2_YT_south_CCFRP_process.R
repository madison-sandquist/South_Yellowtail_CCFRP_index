################################################################################
### CCFRP data filtering and prep for an index
### CA yellowtail rockfish assessment 2027
### Madison Sandquist 11/9/25
### Adapted from Quillback 2025 Assessment files by Melissa Monk
################################################################################
rm(list = ls(all = TRUE))
graphics.off()

library(RColorBrewer)
library(dplyr)
library(tidyr)
library(ggplot2)
library(RODBC)
library(here)

#species and area identifiers - eventually put in function
pacfinSpecies <- 'YTRK'
speciesName <- "yellowtail"
#CCFRP has their own species codes
ccfrpSpeciesCode <- "YTL"

dir <- "C:/Users/madison.sandquist/Documents/GitHub/South_Yellowtail_CCFRP_index/data-raw"
plot.dir <- here("data_explore_figs","survey_figs")
load(file.path(dir,"ccfrp.RData")) ##don't know what this does

#-------------------------------------------------------------------------------
# Data filter dataframe
filter.num <- 1
data_filters <- data.frame(matrix(vector(), 10, 4,
                                  dimnames = list(c(), c(
                                    "Filter", "Description", "Samples",
                                    "Positive_Samples"))), stringsAsFactors = F)
#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# Add to filter dataframe
data_filters$Filter[filter.num] <- c("None")
data_filters$Description[filter.num] <- c("All data")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

  
#-------------------------------------------------------------------------------

####data for Arc maps
grid_cells <- dat %>%
  group_by(gridCellID) %>%
  summarise(sum_copper = sum(Target))

grid_cells <- left_join(grid_cells, cellLocation, by = "gridCellID")
write.csv(grid_cells, file.path(dir, "ccfrp_gridcells_forarc.csv"))

#-------------------------------------------------------------------------------

# Remove cells marked for exclusion - Looked at each of these and removal makes sense
#dat <- dat %>%
 # filter(is.na(excludeDrift))

## add filter to remove years before 2017
dat <- dat %>%
  filter(year > 2016)

#-------------------------------------------------------------------------------
# Add to filter data frame
# Creates data frame that notes what has been removed. 
data_filters$Filter[filter.num] <- c("Sampling Years")
data_filters$Description[filter.num] <- c("Northern sampling started in 2017")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#---------------------------------

#Remove drifts noted to exclude due to gear
dat <- dat %>% 
  filter(!Exclude.Gear.Specific.CPUE == 1)

#-------------------------------------------------------------------------------
# Add to filter data frame
# Creates data frame that notes what has been removed. 
data_filters$Filter[filter.num] <- c("Drift errors")
data_filters$Description[filter.num] <- c("Remove drifts marked for exclusion")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#---------------------------------

## add filter to remove FN 
dat <- dat %>%
  filter(!area == "FN")

#-------------------------------------------------------------------------------
# Add to filter data frame
# Creates data frame that notes what has been removed. 
data_filters$Filter[filter.num] <- c("Removing Farralones")
data_filters$Description[filter.num] <- c("Only sampled 4 years out of 10")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#---------------------------------


#remove the grid dells with MM and RR
#look in manual
dat <- dat %>%
  filter(!grepl("MM", gridCellID), 
         !grepl("RR", gridCellID))


#-------------------------------------------------------------------------------
# Add to filter data frame
# Creates data frame that notes what has been removed. 
data_filters$Filter[filter.num] <- c("Drift errors")
data_filters$Description[filter.num] <- c("Remove drifts marked for exclusion")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#-------------------------------------------------------------------------------


# look at each location to see if yt observed
drifts_by_area <- dat %>%
  group_by(area, year) %>%
  tally() %>%
  rename(total_drifts = n)

# tally how many yt in an area
target_by_area <- dat %>%
  filter(Target>0) %>%
  group_by(area) %>%
  summarise(tot = sum(Target))


#-------------------------------------------------------------------------------
# Add to filter dataframe
#data_filters$Filter[filter.num] <- c("All data")
#data_filters$Description[filter.num] <- c("Remove MPA locations with fewer than two observed quillback")
#data_filters$Samples[filter.num] <- dim(dat)[1]
#data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
#filter.num <- filter.num + 1

#---------------------------------------------------------------------------------

#remove cells that sampled only 1 year except the Farallons
# cell_years_remove <- dat %>%
# filter(!grepl("FN", gridCellID)) %>%
#    group_by(gridCellID) %>%
#     summarise(n = n_distinct(year)) %>%
#     filter(n==1)


# dat <- dat %>%
# filter(!gridCellID %in% cell_years_remove$gridCellID)

# # #-------------------------------------------------------------------------------
# # # Add to filter dataframe
#  data_filters$Filter[filter.num] <- c("Location")
#  data_filters$Description[filter.num] <- c("Remove exploratory grid cells")
#  data_filters$Samples[filter.num] <- dim(dat)[1]
#  data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
#  filter.num <- filter.num + 1
# #-------------------------------------------------------------------------------

# #grid cells where the target was never observed
# #see how many
 target_by_gridcell <- dat %>%
    group_by(gridCellID,name) %>%
    summarise(target = sum(Target),
    count = n())

# gridcell.to.keep <- target_by_gridcell %>%
# filter(target>0)
# length(unique(target_by_gridcell$gridCellID))
# length(unique(gridcell.to.keep$gridCellID))


# #lose 20 grid cells
#  dat <- dat %>%
#  filter(gridCellID %in% gridcell.to.keep$gridCellID)

# # #-------------------------------------------------------------------------------
# # # Add to filter dataframe
#  data_filters$Filter[filter.num] <- c("Location")
#  data_filters$Description[filter.num] <- c("Keep grid cells saw at least one quillback")
#  data_filters$Samples[filter.num] <- dim(dat)[1]
#  data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
#  filter.num <- filter.num + 1
# #-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# Fished time filter
#Remove drifts fished less than two minutes
dat <- dat %>%
  filter(driftTime > (2/60))

# # Give drifts within a cell on the same day a drift number
# # See how many drifts and total fished time
# Num_drifts_fished <- dat %>%
#   group_by(tripCellID) %>%
#   summarise(
#     num.drifts = n(),
#     tot_time = sum(driftTime)) %>%
#   filter(tot_time >= .25)


# ggplot(Num_drifts_fished, aes(x = tot_time, colour = "#E69F00", fill = "#E69F00")) +
#   geom_histogram(show.legend = FALSE) +
#      xlab("Hours fished") + ylab("Count") +
#        scale_color_viridis_d()
# ggsave(file = file.path(plot.dir, "ccfrp_time_fished.png"), width = 7, height = 7)

# # Remove cells fished less than a total of 15 minutes on a day
# dat <- dat %>%
#   filter(tripCellID %in% Num_drifts_fished$tripCellID)
# #-------------------------------------------------------------------------------
# # Add to filter dataframe
data_filters$Filter[filter.num] <- c("Time fished")
data_filters$Description[filter.num] <- c("Remove drifts less than two minutes")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1
# #-------------------------------------------------------------------------------




#-------------------------------------------------------------------------------
## Raw cpue
avg.cpue.area <- dat %>%
  group_by(year, area, site) %>%
  summarise(avg.cpue = mean(cpue))

# Plot the average cpue by year and reef
ggplot(avg.cpue.area, aes(year, avg.cpue, colour = as.factor(area))) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 2) +
  facet_wrap(~site, ncol = 1) +
  theme_bw() +
  labs(colour = "Area", x = "Year", y = "Average CPUE") +
  scale_color_viridis_d()

ggsave(paste0(dir, "/Average CPUE by year and site.png"),
       width = 7, height = 7, units = "in")

with(dat, table(year, site))
with(dat, table(year, area))
with(dat %>% filter(cpue >0), table(year, area))

## make this into a graph 
## do w/ area as well 
percent_pos <-round(with(subset(dat, Target > 0), table(year, area)) / with(dat, table(year, area)), 2)
write.csv(percent_pos, file.path(dir, "percent_pos_2.csv"))


#-------------------------------------------------------------------------------
#get the average depth per cell
target_lengths <- lengths

#keep only lengths in the index
lengths <- lengths %>%
  filter(driftID %in% dat$driftID)

lengths <- left_join(lengths, dat %>% dplyr::select(driftID,depth))

#write out length data
lengths <- lengths %>%
  dplyr::select(fishID, driftID, gridCellID, sex, speciesCode, monitoringGroup, name, length_cm, depth,
                site.x, tripID, year, name) %>%
  rename(site = site.x) %>%
  filter(driftID %in% dat$driftID)

with(lengths, table(year, site))



save(lengths, file = file.path(dir,"CCFRP_lengths.RData"))
write.csv(lengths, file = file.path(dir,"CCFRP_lengths.csv"), row.names = FALSE)







save(dat, data_filters,file = file.path(dir,"Filtered_data_CCFRP.RData"))

