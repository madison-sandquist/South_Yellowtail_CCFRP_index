################################################################################
### CCFRP data filtering and prep for an index
### CA yellowtail rockfish assessment 2027
### Madison Sandquist 11/9/25
### Adapted from Quillback 2025 Assessment files by Melissa Monk
################################################################################


#species and area identifiers - eventually put in function
pacfinSpecies <- 'YTRK'
speciesName <- "yellowtail"
#CCFRP has their own species codes
ccfrpSpeciesCode <- "YTL"

setwd("~/Documents/GitHub/South_Yellowtail_CCFRP_index")
dir <- "~/Documents/GitHub/South_Yellowtail_CCFRP_index"
plot.dir <- "~/Documents/GitHub/South_Yellowtail_CCFRP_index/tables_figs"
data.dir <- "~/Documents/GitHub/South_Yellowtail_CCFRP_index/data-raw"

dir.create(plot.dir, recursive = TRUE, showWarnings = FALSE)

load(file.path("ccfrp.RData")) 

## ordering locations so then are in N to S when graphing
dat  <- dat %>%
  mutate(area = factor(area, levels = 
                         c("CM", "TM", "SP", "BH", 
                           "AN", "PL", "PB", "BL")))
#-------------------------------------------------------------------------------
# Data filter dataframe
# sets up an empty table for logging each
# filtering step in a data-cleaning pipeline
filter.num <- 1
data_filters <- data.frame(matrix(vector(), 10, 4,
                                  dimnames = list(c(), c(
                                    "Filter", "Description", "Samples",
                                    "Positive_Samples"))), stringsAsFactors = F)
#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# Add to filter dataframe
# this creates the first line with nothing filtered out
data_filters$Filter[filter.num] <- c("None")
data_filters$Description[filter.num] <- c("All data north")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#-------------------------------------------------------------------------------

# Remove locations south of point concpetion
name.remove = c( "Anacapa Island", "Laguna Beach","Point Conception", "Reading Rock",
                 "South La Jolla", "Swamis", "Trinidad", "Carrington Point")

dat <- dat %>% filter(!name %in% name.remove)

# Adding excluded drifts to code
data_filters$Filter[filter.num] <- c("Sites South of Pt. Conpcetion")
data_filters$Description[filter.num] <- c("Remove all sites south of Pt. Conception")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1


#-------------------------------------------------------------------------------

####data for Arc maps, DONT have data for yet, hashed out for now
grid_cells <- dat %>%
  group_by(gridCellID) %>%
  summarise(sum_copper = sum(Target))

grid_cells <- left_join(grid_cells, cellLocation, by = "gridCellID")
write.csv(grid_cells, file.path(dir, "ccfrp_gridcells_forarc.csv"))

#-------------------------------------------------------------------------------

# Remove cells marked for exclusion - Looked at each of these and removal makes sense
unique(dat$excludeDrift) # looks at all the different comments to see if they make sense 
# Removes anything without a comment
dat <- dat %>%
  filter(excludeDrift == "")

# Adding excluded drifts to code
data_filters$Filter[filter.num] <- c("Drift errors")
data_filters$Description[filter.num] <- c("Remove drifts marked for exclusion")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#-------------------------------------------------------------------------------

## add filter to remove years before 2017
dat <- dat %>%
  filter(year > 2016)

# Add to filter data frame
data_filters$Filter[filter.num] <- c("Sampling Years")
data_filters$Description[filter.num] <- c("Northern sampling started in 2017")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#-----------------------------------------------------------

#Remove drifts noted to exclude due to gear
dat <- dat %>% 
  filter(!Exclude.Gear.Specific.CPUE == 1)

# Creates data frame that notes what has been removed. 
data_filters$Filter[filter.num] <- c("Excluded Gear")
data_filters$Description[filter.num] <- c("Remove drifts that are excluded for gear")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#-------------------------------------------------------------------------------

## add filter to remove FN 
dat <- dat %>%
  filter(!area == "FN")
 
data_filters$Filter[filter.num] <- c("Removing Farallon Site")
data_filters$Description[filter.num] <- c("Only sampled 4 years out of 10")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

#-------------------------------------------------------------------------------


#remove the grid dells with MM and RR
#look in manual
dat <- dat %>%
  filter(!grepl("MM", gridCellID), 
         !grepl("RR", gridCellID))

data_filters$Filter[filter.num] <- c("Removing grid cells")
data_filters$Description[filter.num] <- c("Removing MM and RR grid cells")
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

# #grid cells where the target was never observed
# #see how many
 target_by_gridcell <- dat %>%
    group_by(gridCellID,name) %>%
    summarise(target = sum(Target),
    count = n()) #count is number of times grid cell was sampled
 
sum(target_by_gridcell$target == 0, na.rm = TRUE) #total of 69 cells that never saw YT, 
 
gridcell.zero <- target_by_gridcell %>%
  filter(target == 0) %>%
  pull(gridCellID) %>%
  unique()

gridcell.zero.depth <- dat %>% filter(gridCellID %in% gridcell.zero)

## Look at depth of cells without YT
ggplot(data = gridcell.zero.depth, aes(x = name, y = depth))+
  geom_boxplot()+
  stat_summary(
    fun.data = function(y) {
      data.frame(y = max(y) + 1.5, label = paste0("n = ", length(y)))
    },
    geom = "text"
  )+
  labs(title = "Depth of cells without YT")
ggsave(file = file.path(plot.dir, "depths_without_YT.png"), width = 7, height = 7)


# removing those cells, don't know if we want to keep this ... need to ask
# update - not removing these cells, hash out for now 
#dat <- dat %>%
#  filter(!gridCellID %in% gridcell.zero)

# Add to filter dataframe
#data_filters$Filter[filter.num] <- c("Location")
#data_filters$Description[filter.num] <- c("Keep grid cells saw at least one quillback")
#data_filters$Samples[filter.num] <- dim(dat)[1]
#data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
#filter.num <- filter.num + 1

#-------------------------------------------------------------------------------
# Fished time filter
# Remove drifts fished less than two minutes
# when this is ran, currently does nothing - going to hash out for now
#dat <- dat %>%
#  filter(driftTime > (2/60))

#data_filters$Filter[filter.num] <- c("Drift Time")
#data_filters$Description[filter.num] <- c("Remove drifts fished less than two minutes")
#data_filters$Samples[filter.num] <- dim(dat)[1]
#data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
#filter.num <- filter.num + 1

#-------------------------------------------------------------------------------

# # Give drifts within a cell on the same day a drift number
# # See how many drifts and total fished time
Num_drifts_fished <- dat %>%
   group_by(tripCellID) %>%
   summarise(
     num.drifts = n(),
     tot_time = sum(driftTime)) %>%
   filter(tot_time >= .25)


ggplot(Num_drifts_fished, aes(x = tot_time, colour = "#E69F00", fill = "#E69F00")) +
  geom_histogram(show.legend = FALSE) +
  xlab("Hours fished") + ylab("Count") +
  scale_color_viridis_d()+
  labs(title = "histogram of drift time")

# ggsave(file = file.path(plot.dir, "ccfrp_time_fished.png"), width = 7, height = 7)



# #-------------------------------------------------------------------------------
# # Remove cells fished less than a total of 15 minutes on a day, removes 26 cells
dat <- dat %>%
  filter(tripCellID %in% Num_drifts_fished$tripCellID)

# # Add to filter dataframe
data_filters$Filter[filter.num] <- c("Time fished")
data_filters$Description[filter.num] <- c("Removing cells fished less than 15 minutes on a day")
data_filters$Samples[filter.num] <- dim(dat)[1]
data_filters$Positive_Samples[filter.num] <- dim(subset(dat, Target > 0))[1]
filter.num <- filter.num + 1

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
ggsave(file = file.path(plot.dir, "Average CPUE by year and site.png"), width = 7, height = 7)


with(dat, table(year, site))
with(dat, table(year, area))
with(dat %>% filter(cpue >0), table(year, area))

## calculates percent of yellow tail seen in each areas across years
percent_pos <-round(with(subset(dat, Target > 0), table(year, area)) / with(dat, table(year, area)), 2)

write.csv(percent_pos, file.path( plot.dir, "percent_pos.csv"))

## percent positive as table
pct <- dat %>%
  group_by(year, area) %>%
  summarise(pct_pos = mean(Target > 0, na.rm = TRUE),
            n = n(), .groups = "drop")

ggplot(pct, aes(x = year, y = pct_pos, color = area)) +
  geom_line() +
  geom_point(aes(size = n)) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Year", y = "% positive", size = "Samples") +
  scale_color_viridis_d(option = "viridis") +   # or "plasma", "magma", "cividis"
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() 


ggsave(file = file.path(plot.dir, "percent_positive.png"), width = 9, height = 4)


# percent positive as a table not separated by location
pct1 <- dat %>%
  group_by(year) %>%
  summarise(pct_pos = mean(Target > 0, na.rm = TRUE),
            n = n(), .groups = "drop")

ggplot(pct1, aes(x = year, y = pct_pos)) +
  geom_line() +
  geom_point(aes(size = n)) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Year", y = "% positive", size = "Samples") +
  scale_color_viridis_d(option = "viridis") +   # or "plasma", "magma", "cividis"
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()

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
write.csv(lengths, file = file.path(data.dir,"CCFRP_lengths.csv"), row.names = FALSE)

save(dat, data_filters,file = file.path(dir,"Filtered_data_CCFRP.RData"))

## Saving the data filtering table to show sample sizes
write.csv(data_filters, file = file.path(data.dir,"data_filtering.csv"), row.names = FALSE)
#-------------------------------------------------------------------------------
## Exploring stewarts point and big increase in 2020
dat_sp <- dat %>% 
  filter(area == "SP") 
## So the 18.0 CPUE, but only caught 9 of the target, effort was 0.5 
## anglers = 6 (normal), driftTime = 0.083 (5 minutes, this is what is driving it)

ggplot(dat_sp, aes(year, cpue, colour = as.factor(gridCellID))) +
  geom_point(size = 2) +
  facet_wrap(~site, ncol = 1) +
  theme_bw() +
  labs(colour = "Area", x = "Year", y = "CPUE") +
  scale_color_viridis_d()

## also looked at the cells fished that same day (September 9th 2020)
dat_sp_1 <- dat_sp |> 
 # filter(day == 9, year == 2020 ) |> 
  filter(year == 2020)

ggplot(dat_sp_1, aes(day, cpue, color = as.factor(gridCellID))) +
  geom_point(size = 2) +
  facet_wrap(~site, ncol = 1) +
  theme_bw() +
  labs(colour = "Area", x = "Day", y = "CPUE") +
  labs(title = "CPUE by sampling day in 2020 from Stewarts Point")

