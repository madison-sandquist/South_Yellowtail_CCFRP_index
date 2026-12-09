################################################################################
### CCFRP index
### Yellowtail South rockfish assessment 2027
### Madison Sandquist
### Adapted from Quillback 2025 Assessment files by Melissa Monk
################################################################################
rm(list = ls(all = TRUE))
graphics.off()

library(sdmTMB)
library(ggeffects)
library(MuMIn)
library(here)
library(glue)
library(tidyr)
library(dplyr)
#library(rstanarm)
#options(mc.cores = parallel::detectCores())
library(ggplot2)
#library(bayesplot)
library(grid)
library(devtools)
library(ggeffects)
#library(tidybayes)
library(gridExtra)
#library(fitdistrplus)
library(mgcv)
library(mgcViz)
library(DHARMa)
library(gratia)

#-------------------------------------------------------------------------------

#species and area identifiers
pacfinSpecies <- 'YTRK'
speciesName <- "yellowtail"
#CCFRP has their own species codes
ccfrpSpeciesCode <- "YTL"

setwd("~/Documents/GitHub/South_Yellowtail_CCFRP_index")
dir <- "~/Documents/GitHub/South_Yellowtail_CCFRP_index"
plot.dir <- "~/Documents/GitHub/South_Yellowtail_CCFRP_index/tables_figs"
load("Filtered_data_CCFRP.RData")
orginal_dat <- dat

district_lookup <- tibble::tribble(
  ~name,                         ~district,
  "South Cape Mendocino",        "5 - Wine",          # Mendocino County
  "Ten Mile",                    "5 - Wine",          # Mendocino County
  "Stewarts Point",              "4 - San Francisco", # Sonoma County
  "Bodega Head",                 "4 - San Francisco", # Sonoma County
  "Southeast Farallon Islands",  "4 - San Francisco", # San Francisco County
  "Ano Nuevo",                   "4 - San Francisco", # San Mateo County
  "Point Lobos",                 "3 - Central",       # Monterey County
  "Piedras Blancas",             "3 - Central",       # San Luis Obispo County
  "Point Buchon",                "3 - Central"        # San Luis Obispo County
)

dat <- dat %>%
  left_join(district_lookup, by = c("name"))

#grid cell summary for mapping
grid_summary <- dat %>%
  group_by(gridCellID) %>%
  summarise(sum_copp = sum(Target),
            avg_lat = mean(startLat),
            avg_long = mean(startLong))

grid_zeroes <- dat %>%
  filter(Target==0) %>%
  group_by(gridCellID) %>%
  summarise(avg_lat = mean(startLat),
            avg_long = mean(startLong))

#summary of depths for positive fish 
pos <- dat %>% filter(cpue>0)
summary(pos$depth)

ggplot(pos, aes(depth, cpue)) +geom_point()

#bin depth
dat <- dat %>%
  mutate(depth_bin = cut(depth, breaks = c(0, 40, 80, 120, 160, 200)))

#-------------------------------------------------------------------------------
#Ensure columns named appropriately and covariates are factors
covars <- c("year", "month", "siteName", "MPAorREF", "gridCellID", "depth_bin")

## There is one drift, SP in 2022 where the start and stop were entered opposing, 
## so the driftime is negative, this just flips the sign of the drift time 
dat <- dat %>%
  mutate(driftTime = ifelse(year == 2022 & name == "Stewarts Point" &
                              gridCellID == "SP18" & driftTime < 0,
                            abs(driftTime), driftTime))

# confirm no negative or zero drift times remain
sum(dat$driftTime <= 0, na.rm = TRUE)   # should be 0

dat <- dat %>%
  dplyr::select(year, month, name, site, effort, gridCellID, monitoringGroup,
                anglers, driftTime, Target, depth_bin, depth, district) %>%
  mutate(Effort = anglers * (driftTime * 60)) %>% #need cpue > 1 to take log
  rename(siteName = name,
         MPAorREF = site) %>%
  mutate(logEffort = log(Effort),
         cpue = Target/Effort) %>%
  mutate_at(covars, as.factor) # %>% # make sure covariates are factors
#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# models to explore
# inside/outside MPAs the same in northern and southern CA 80/20
# region here represents the location of the MPAs - can likely use district
# region weights will be the interpreted habitat by district or finer if needed
#
#-------------------------------------------------------------------------------
average_cpue <- dat %>% group_by(year) %>% summarise(avg_cpue = mean(cpue))

#All data combined
ggplot(average_cpue, aes(x = year, y = avg_cpue, group = 1)) +
  geom_point() +
  geom_line() 
ggsave(file = file.path(dir, "all_cpue.png"), width = 7, height = 7)


#more visualizations
year_site_mpa <- dat %>% 
  group_by(year, siteName, MPAorREF) %>% 
  summarise(avg_cpue = mean(cpue))


#cpue by mpa and site
ggplot(year_site_mpa, aes(x = year, y = avg_cpue, colour = MPAorREF, group = MPAorREF)) +
  geom_point(size = 2) +
  geom_path() +
  facet_wrap(~siteName) +
  labs(x = 'Year', y = 'Average CPUE')+
  scale_color_viridis_d(begin = .2, end = .5)
ggsave(file = file.path(dir, "mpa_site_cpue.png"), width = 9, height = 9)


#cpue by depth
ggplot(dat %>% filter(cpue >0), aes(x = depth_bin, y = cpue)) +
  geom_boxplot() +
  # geom_path() +
  labs(x = 'Depth Bin (ft)', y = 'CPUE')+
  scale_color_viridis_d(begin = .2, end = .5)
ggsave(file = file.path(dir, "depth_cpue.png"), width = 9, height = 9)


#same as above but flip the facet
ggplot(year_site_mpa, aes(x = year, y = avg_cpue, colour = siteName, group = siteName)) +
  geom_point() +
  geom_line() +
  facet_wrap(~MPAorREF) +
  scale_color_viridis_d()
ggsave(file = file.path(dir, "site_mpa_cpue.png"), width = 7, height = 7)

#all 6 trends
ggplot(year_site_mpa, aes(x = year, y = avg_cpue, colour = MPAorREF, 
                          linetype = year_site_mpa$siteName,
                          group = interaction(siteName:MPAorREF))) +
  geom_line(linewidth = 1.5) +
  scale_color_viridis_d(begin = .2, end = .5)
ggsave(file = file.path(dir, "mpa_site_3way_cpue.png"), width = 7, height = 7)


#-------------------------------------------------------------------------------
#Models

area_summary <- dat %>% filter(MPAorREF=="MPA") %>% group_by(siteName) %>% 
  summarise(ngrids = n_distinct(gridCellID))
area_summary

#How many hectares within each MPA does CCFRP sample
#Bodega 325
#Farallons 300
#Cape Mendo 400
#Stewarts 225
#Ten Mile 200

#full model with main effect
model.full <- gam(
  Target ~  year + siteName + MPAorREF, 
  offset = log(dat$Effort),
  family = nb(),
  data = dat)
summary(model.full)
anova(model.full)
draw(model.full, parametric = TRUE)

#full model with main effect, with district instead of site
dat$district <- as.factor(dat$district)
model.full <- gam(
  Target ~  year + district + MPAorREF, 
  offset = log(dat$Effort),
  family = nb(),
  data = dat)
summary(model.full)
anova(model.full)
draw(model.full, parametric = TRUE)

#see if the year:region interaction is significant, the interaction is not significant
model.full <- gam(
  Target ~  year*MPAorREF + siteName ,
  offset = log(dat$Effort),
  family = nb(),
  data = dat)
summary(model.full)
anova(model.full)
draw(model.full, parametric = TRUE)

#see if the year:region interaction is significant, the interaction is not significant
model.full <- gam(
  Target ~  year*MPAorREF + district ,
  offset = log(dat$Effort),
  family = nb(),
  data = dat)
summary(model.full)
anova(model.full)
draw(model.full, parametric = TRUE)

#see if we can add the gridCellID as a random effect - removing the interaction first
#model.full <- gam(
#  Target ~ year * MPAorREF + siteName +
#    s(gridCellID, bs = "re") +
 #   offset(log(Effort)),
#  family = nb(),
#  data = dat,
#  method = "REML"
#)


#MuMIn will fit all models and then rank them by AICc
options(na.action=na.fail)
model.suite <- MuMIn::dredge(model.full,
                             rank = "AICc", 
                             fixed= c("year", "offset(logEffort)"))

#Create model selection data frame for the document
Model_selection <- as.data.frame(model.suite) %>%
  dplyr::select(-weight)
View(Model_selection) ujikhi


#qq plot for full model
qq.gam(model.full)
draw(model.full, parametric = TRUE)

#----------------------------------------------------------------------------------
## Comparing full models with site vs. districts, site performs better 
dat$siteName <- factor(dat$siteName)
dat$district <- factor(dat$district)
dat$MPAorREF <- factor(dat$MPAorREF)

# keep only rows that are complete for every variable used
vars <- c("Target", "year", "siteName", "district", "MPAorREF", "Effort")
dat2 <- dat[complete.cases(dat[, vars]), ]

fit <- function(f) gam(f, family = nb(), data = dat2, method = "ML")

m.site     <- fit(Target ~ year + MPAorREF + siteName + offset(log(Effort)))
m.dist     <- fit(Target ~ year + MPAorREF + district + offset(log(Effort)))
m.site.int <- fit(Target ~ year * MPAorREF + siteName + offset(log(Effort)))
m.dist.int <- fit(Target ~ year * MPAorREF + district + offset(log(Effort)))

ms <- model.sel(m.site, m.dist, m.site.int, m.dist.int, rank = "AICc")
ms

aggregate(depth ~ siteName, data = dat, FUN = function(x) c(min = min(x), max = max(x)))

#----------------------------------------------------------------------------------
## now we know site does better than districts do full dredge on site models
options(na.action = "na.fail")   # dredge requires this

global.site <- gam(
  Target ~ year * MPAorREF + siteName + s(depth, k = 5) + offset(log(Effort)),
  family = nb(),
  data   = dat2,      # the complete-cases data from before
  method = "ML"
)

Model_selection <- dredge(global.site, rank = "AICc",
                      fixed = "offset(log(Effort))")
Model_selection

# the best model is year, sitename, and depth,
options(na.action = "na.omit")   # reset afterwards

# models with substantial support
subset(Model_selection, delta < 2)

# best model
best <- get.models(Model_selection, subset = 1)[[1]]
summary(best)

# plot top model
draw(best, parametric = TRUE)

#----------------------------------------------------------------------------------
## check that k isnt too restrictive
m3 <- gam(Target ~ year + siteName + s(depth, k = 3) + offset(log(Effort)),
          family = nb(), data = dat, method = "ML")
m6 <- update(m3, . ~ . - s(depth, k = 3) + s(depth, k = 6))
model.sel(m3, m6)
gam.check(m6)
draw(m6)
#----------------------------------------------------------------------------------
## model diagonstics
set.seed(123)
res <- simulateResiduals(best, n = 500)
plot(res)

appraise(best, method = "simulate")   # QQ, residuals vs fitted, histogram, observed vs fitted
gam.check(best)                       # k check + convergence
concurvity(best, full = TRUE)         # overlap between s(depth) and the other terms
testDispersion(res)                   # underdispersed, data is less variable than model expects
testOutliers(res, type = "bootstrap")    # indicates no outliers
outliers(res)                            # row numbers of the outlying observations
fit.mod$data[outliers(res), c("Target", "Effort", "depth", "siteName", "year")]
dat[which.max(dat$Target), c("Target", "Effort", "anglers", "driftTime", "depth", "siteName", "year")]

#--------------------------------------------------------------------------------------------
# remove the one drift, which was max outlier - does nothing 
drop  <- with(dat, Target == 35 & siteName == "Ten Mile" & year == "2020" & Effort == 72)
sum(drop)                 # should be 1
dat_no <- dat[!drop, ]

# same model, with and without the point
best_with <- gam(Target ~ year + siteName + s(depth, k = 5) + offset(log(Effort)),
                 family = nb(), data = dat,    method = "REML")

best_without <- gam(Target ~ year + siteName + s(depth, k = 5) + offset(log(Effort)),
                    family = nb(), data = dat_no, method = "REML")

summary(best_with)
summary(best_without)
round(cbind(with = exp(coef(best_with)), without = exp(coef(best_without)))[1:17, ], 3)

cpue_by_year <- function(m, label) {
  nd <- expand.grid(year     = levels(dat2$year),
                    siteName = levels(dat2$siteName),
                    depth    = mean(dat2$depth),
                    Effort   = 60)
  X <- predict(m, newdata = nd, type = "lpmatrix")          # excludes the offset
  A <- t(sapply(levels(dat2$year), function(y) colMeans(X[nd$year == y, , drop = FALSE])))
  eta <- drop(A %*% coef(m)) + log(60)                       # add offset: per angler-hour
  se  <- sqrt(rowSums((A %*% vcov(m)) * A))
  data.frame(year = as.numeric(levels(dat2$year)), fit = label,
             cpue = exp(eta), lwr = exp(eta - 1.96 * se), upr = exp(eta + 1.96 * se))
}

cp <- rbind(cpue_by_year(best_with,    "With 35-fish drift"),
            cpue_by_year(best_without, "Without"))

ggplot(cp, aes(year, cpue, colour = fit)) +
  geom_pointrange(aes(ymin = lwr, ymax = upr), position = position_dodge(width = 0.4)) +
  geom_line(position = position_dodge(width = 0.4), alpha = 0.5) +
  scale_x_continuous(breaks = unique(cp$year)) +
  labs(x = "Year", y = "CPUE (fish per angler-hour)", colour = NULL) +
  theme_classic() +
  theme(legend.position = "top")
#--------------------------------------------------------------------------------------------
## removing that drift that 5 minute drift from SP 2020 to test influence 
## makes no difference
drop <- with(dat2, Target == 7 &
                abs(Effort - 42) < 0.01 &
                abs(depth - 50) < 0.01 &
                siteName == "Stewarts Point" &
                year == "2020")
sum(drop)   
dat_no <- dat[!drop, ]

# same model, with and without the point
best_with <- gam(Target ~ year + siteName + s(depth, k = 5) + offset(log(Effort)),
                 family = nb(), data = dat,    method = "REML")

best_without <- gam(Target ~ year + siteName + s(depth, k = 5) + offset(log(Effort)),
                    family = nb(), data = dat_no, method = "REML")

summary(best_with)
summary(best_without)
round(cbind(with = exp(coef(best_with)), without = exp(coef(best_without)))[1:17, ], 3)

cpue_by_year <- function(m, label) {
  nd <- expand.grid(year     = levels(dat2$year),
                    siteName = levels(dat2$siteName),
                    depth    = mean(dat2$depth),
                    Effort   = 60)
  X <- predict(m, newdata = nd, type = "lpmatrix")          # excludes the offset
  A <- t(sapply(levels(dat2$year), function(y) colMeans(X[nd$year == y, , drop = FALSE])))
  eta <- drop(A %*% coef(m)) + log(60)                       # add offset: per angler-hour
  se  <- sqrt(rowSums((A %*% vcov(m)) * A))
  data.frame(year = as.numeric(levels(dat2$year)), fit = label,
             cpue = exp(eta), lwr = exp(eta - 1.96 * se), upr = exp(eta + 1.96 * se))
}

cp <- rbind(cpue_by_year(best_with,    "With 35-fish drift"),
            cpue_by_year(best_without, "Without"))

ggplot(cp, aes(year, cpue, colour = fit)) +
  geom_pointrange(aes(ymin = lwr, ymax = upr), position = position_dodge(width = 0.4)) +
  geom_line(position = position_dodge(width = 0.4), alpha = 0.5) +
  scale_x_continuous(breaks = unique(cp$year)) +
  labs(x = "Year", y = "CPUE (fish per angler-hour)", colour = NULL) +
  theme_classic() +
  theme(legend.position = "top")
#----------------------------------------------------------------------------------
## Makes index, not in smdtmb because MPA and Ref are not in the final model
## dont know if they are needed 
grid <- expand.grid(
  year     = levels(dat$year),
  siteName = levels(dat$siteName),
  depth    = mean(dat$depth)
)
grid$year     <- factor(grid$year, levels = levels(dat$year))
grid$siteName <- factor(grid$siteName, levels = levels(dat$siteName))

p <- predict(best, newdata = grid, return_tmb_object = TRUE,
             offset = rep(0, nrow(grid)))          # log(1) = per unit effort

ind <- get_index(p, area = rep(1 / nlevels(dat$siteName), nrow(grid)),
                 bias_correct = TRUE)

ind$year_num <- as.numeric(as.character(ind$year))  

ggplot(ind, aes(x = year_num, y = est)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "grey80") +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = ind$year_num) +
  labs(x = "Year", y = "CPUE (fish / angler / minutes)") +
  theme_classic()

#----------------------------------------------------------------------------------
## there is no MPA influece, do I need sdmTMB
#Set up the grid for sdmTMB 
#Weight by inside/outside 20/80
#MPA and year interaction

grid <- expand.grid(
  year = unique(dat$year),
  MPAorREF = levels(dat$MPAorREF)[1],
  siteName = levels(dat$siteName)[1],
  depth = mean(dat$depth))

grid2 <- NULL
for (a in 1:20){
  grid2 <- rbind(grid2, grid[grid$MPAorREF == "MPA", ])
}
for (a in 1:80){
  grid2 <- rbind(grid2, grid[grid$MPAorREF == "REF", ])
}



fit.mod <- sdmTMB(
  Target ~  year + siteName + s(depth),
  data = dat,
  offset = dat$logEffort,
  time = "year",
  spatial="off",
  spatiotemporal = "off",
  family = nbinom2(),
  control = sdmTMBcontrol(newton_loops = 1))

# plot residuals
sim <- simulate(fit.mod, nsim = 500, type = "mle-mvn")
res <- dharma_residuals(sim, fit.mod, return_DHARMa = TRUE)
plot(res)

#check number of zeros
sum(dat$Target == 0) / length(dat$Target)
sum(diag.fit.mod == 0)/length(diag.fit.mod)

#sanity check
do_diagnostics(
  dir = file.path(dir), 
  fit = fit.mod,
  plot_resid = FALSE)

#calculate the index
index <- calc_index(
  dir = file.path(dir), 
  fit = fit.mod,
  grid = grid)

#format the index
format_index(index = index,
             dir = file.path(dir),
             month = 7,
             fleet = 4
)



#########################################################################################################
# Model selection and data filter tables ---------------------------------------
#Format data filtering table and the model selection table for document
dataFilters <- data.frame(lapply(data_filters, as.character), stringsasFactors = FALSE)
write.csv(dataFilters, 
          file = file.path(plot.dir, "dataFilters.csv"), 
          row.names = FALSE)

View(Model_selection)
names(Model_selection)
#format table for the document
term_cols <- c("MPAorREF", "s(depth, k = 5)", "siteName", "year",
               "MPAorREF:year", "offset(log(Effort))")

out <- as.data.frame(Model_selection) %>%
  dplyr::select(-`(Intercept)`) %>%
  mutate(across(all_of(term_cols), ~ ifelse(is.na(.x), "", "Included"))) %>%
  mutate(across(c(logLik, AICc, delta), ~ round(.x, 1)),
         weight = round(weight, 3)) %>%
  rename(`Effort offset`  = `offset(log(Effort))`,
         `log-likelihood` = logLik,
         `Site`           = siteName,
         `Depth`          = `s(depth, k = 5)`,
         `Interaction`    = `MPAorREF:year`)

out

write.csv(out, file = file.path(plot.dir, "model_selection.csv"), 
          row.names = FALSE)
