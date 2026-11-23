################################################################################
### Length Composition of YTRF from Recfin 
### CA yellowtail rockfish assessment 2027
### Madison Sandquist 11/22/25
################################################################################
rm(list = ls(all = TRUE))
graphics.off()

library(RColorBrewer)
library(dplyr)
library(tidyr)
library(ggplot2)
library(RODBC)
library(here)
library(stringr)

#species and area identifiers - eventually put in function
pacfinSpecies <- 'YTRK'
speciesName <- "yellowtail"
#CCFRP has their own species codes
ccfrpSpeciesCode <- "YTL"

dir <- "C:\\Users\\msand\\OneDrive\\Documents\\GitHub\\South_Yellowtail_CCFRP_index\\data-raw"
plot.dir <- here("data_explore_figs","survey_figs")

## Load and merge data from recfin, 
## had to separate by year because file was too large to download
df <- read.csv("data-raw/data_recfin/SD001-CALIFORNIA-2025---2026.csv")
df1 <- read.csv("data-raw/data_recfin/SD001-CALIFORNIA-2022---2024.csv")
df2 <- read.csv("data-raw/data_recfin/SD001-CALIFORNIA-2017---2021.csv")

combine <- rbind(df, df1, df2)

combine <- combine %>% 
  filter(!RECFIN_PORT_NAME == "NOT KNOWN")

df3 <- combine %>%
  mutate(
    port_upper = str_to_upper(str_trim(RECFIN_PORT_NAME)),
    DISTRICT = case_when(
      # 1) Match on the district name at the start of the string first
      str_detect(port_upper, "^REDWOOD")                    ~ "6 - Redwood",
      str_detect(port_upper, "^WINE")                       ~ "5 - Wine",
      str_detect(port_upper, "^SAN FRANCISCO|^BAY AREA")    ~ "4 - San Francisco",
      str_detect(port_upper, "^CENTRAL")                    ~ "3 - Central",
      str_detect(port_upper, "^CHANNEL")                    ~ "2 - Channel",
      str_detect(port_upper, "^SOUTH")                      ~ "1 - South",
     ),
    DISTRICT = factor(DISTRICT, levels = c("6 - Redwood", "5 - Wine", "4 - San Francisco",
                                           "3 - Central", "2 - Channel", "1 - South"))
  ) %>%
  select(-port_upper)


## Finds sample size, mean, and SD for each port and year
len_summary <- df3 %>%
  group_by(DISTRICT, RECFIN_YEAR) %>%
  summarise(
    n        = n(),
    mean_len = mean(AGENCY_LENGTH),
    sd_len   = sd(AGENCY_LENGTH),
    .groups  = "drop"
  ) 

## Recfin lengths from party boats, by year and district densities 
ggplot(df3, aes(x = AGENCY_LENGTH)) +
  geom_density(fill = "steelblue", alpha = 0.4) +
  geom_vline(data = len_summary, aes(xintercept = mean_len),
             linetype = "dashed", colour = "red") +
  geom_text(data = len_summary, aes(x = Inf, y = Inf, label = n),
            hjust = 1.1, vjust = 1.3, size = 3) +
  facet_grid(RECFIN_YEAR ~ DISTRICT, scales = "free_y") +
  labs(x = "Length (mm)", y = "Density",
       title = "")+
  theme_bw()

###################### Compare w/ CCFRP mean lengths ################
load(file.path(dir,"ccfrp.RData"))

## removing the same sites as dat from script 1
name.remove = c( "Anacapa Island", "Laguna Beach","Point Conception", "Reading Rock",
                 "South La Jolla", "Swamis", "Trinidad", "Carrington Point", "Southeast Farallon Islands")

lengths <- lengths %>% filter(!name %in% name.remove)


## split CCFRP sites (name column) into districts
list(unique(lengths$name))



district_levels <- c("6 - Redwood", "5 - Wine", "4 - San Francisco",
                     "3 - Central", "2 - Channel", "1 - South")

ccfrp_sites <- tribble(
  ~name,                         ~DISTRICT,
  "South Cape Mendocino",        "6 - Redwood",       # Humboldt County;
  "Ten Mile",                    "5 - Wine",          # Mendocino County
  "Stewarts Point",              "4 - San Francisco", # Sonoma County
  "Bodega Head",                 "4 - San Francisco", # Sonoma County
  "Southeast Farallon Islands",  "4 - San Francisco", # San Francisco County
  "Ano Nuevo",                   "4 - San Francisco", # San Mateo County
  "Point Lobos",                 "3 - Central",       # Monterey County
  "Piedras Blancas",             "3 - Central",       # San Luis Obispo County
  "Point Buchon",                "3 - Central"        # San Luis Obispo County
) %>%
  mutate(DISTRICT = factor(DISTRICT, levels = district_levels))

lengths_district <- lengths %>%
  left_join(ccfrp_sites, by = "name") %>% 
  filter(year > 2016) %>% 
  mutate(lengths_mm = length_cm *10)

ccfrp_summary <- lengths_district %>%
  filter(!is.na(lengths_mm), !is.na(DISTRICT)) %>%
  group_by(DISTRICT, year, site.x) %>%
  summarise(n = n(), mean_len = mean(lengths_mm), .groups = "drop") %>%
  group_by(DISTRICT, year) %>%
  mutate(label = paste0(site.x, ": n = ", n, ", mean = ", round(mean_len, 1)),
         label_row = row_number()) %>%   # stack labels within each panel
  ungroup()

ggplot(lengths_district, aes(x = lengths_mm)) +
  geom_density(aes(fill = site.x), alpha = 0.4) +
  geom_vline(data = ccfrp_summary,
             aes(xintercept = mean_len, colour = site.x),
             linetype = "dashed", show.legend = FALSE) +
  geom_text(data = ccfrp_summary,
            aes(x = Inf, y = Inf, label = label, colour = site.x),
            hjust = 1.05, vjust = 1.5 * ccfrp_summary$label_row,
            size = 2.8, show.legend = FALSE) +
  facet_grid(year ~ DISTRICT, scales = "free_y") +
  labs(x = "Length (mm)", y = "Density", fill = "Site",
       title = "",
       subtitle = "") +
  theme_bw()

############ Combined Plot ###############################
###################### Combined RecFIN + CCFRP (MPA / REF) ################

## Put both datasets in a common format
rec_comb <- df3 %>%
  filter(!is.na(AGENCY_LENGTH), !is.na(DISTRICT)) %>%
  transmute(DISTRICT,
            year      = as.integer(RECFIN_YEAR),
            length_mm = AGENCY_LENGTH,
            source    = "RecFIN")

ccfrp_comb <- lengths_district %>%
  filter(!is.na(lengths_mm), !is.na(DISTRICT)) %>%
  transmute(DISTRICT,
            year      = as.integer(year),
            length_mm = lengths_mm,
            source    = paste("CCFRP", site.x))   # e.g. "CCFRP MPA", "CCFRP REF"

source_levels <- c("RecFIN", sort(unique(ccfrp_comb$source)))

all_len <- bind_rows(rec_comb, ccfrp_comb) %>%
  mutate(source = factor(source, levels = source_levels))

## keep only districts that have CCFRP data
 all_len <- all_len %>% filter(DISTRICT %in% unique(ccfrp_comb$DISTRICT))

## n and mean per source, district and year
all_summary <- all_len %>%
  group_by(DISTRICT, year, source) %>%
  summarise(n = n(), mean_len = mean(length_mm), .groups = "drop") %>%
  group_by(DISTRICT, year) %>%
  arrange(source, .by_group = TRUE) %>%
  mutate(label     = paste0(source, ": n=", n, ", ", round(mean_len), " mm"),
         label_row = row_number()) %>%
  ungroup()


p_comb <- ggplot(all_len, aes(x = length_mm, fill = source, colour = source)) +
  geom_density(alpha = 0.3, linewidth = 0.4) +
  geom_vline(data = all_summary,
             aes(xintercept = mean_len, colour = source),
             linetype = "dashed", linewidth = 0.7, show.legend = FALSE) +
  geom_text(data = all_summary,
            aes(x = Inf, y = Inf, label = label, colour = source),
            hjust = 1.03, vjust = 1.4 * all_summary$label_row,
            size = 2.3, show.legend = FALSE, inherit.aes = FALSE) +
  facet_grid(year ~ DISTRICT, scales = "free_y") +
  labs(x = "Length (mm)", y = "Density", fill = NULL, colour = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")

p_comb


ggsave(paste0(dir, "/length_composition_RECFIN_VS_CCFRP.png"),
       width = 12, height = 12, units = "in")

###################### Mean length dot plot ################

mean_summary <- all_len %>%
  group_by(DISTRICT, year, source) %>%
  summarise(
    n        = n(),
    mean_len = mean(length_mm),
    se       = sd(length_mm) / sqrt(n),
    .groups  = "drop"
  ) %>%
  mutate(lower = mean_len - 1.96 * se,
         upper = mean_len + 1.96 * se)

p_means <- ggplot(mean_summary,
                  aes(x = year, y = mean_len, colour = source)) +
  geom_errorbar(aes(ymin = lower, ymax = upper),
                width = 0, linewidth = 0.5,
                position = position_dodge(width = 0.5)) +
  geom_point(position = position_dodge(width = 0.5)) +
  scale_size_area(max_size = 4, guide = "none") +
  scale_x_continuous(breaks = sort(unique(mean_summary$year))) +
  facet_wrap(~ DISTRICT, ncol = 2) +
  labs(x = "Year", y = "Mean length (mm)", colour = NULL) +
  theme_bw() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 45, hjust = 1))

p_means

ggsave(paste0(dir, "/average_length_RECFIN_VS_CCFRP.png"),
       width = 7, height = 7, units = "in")
