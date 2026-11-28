library(readxl)
library(dplyr)
library(stringr)
library(tidyverse)
library(lubridate)
library(ggplot2)
library(ggrepel)
library(minpack.lm) 



cud <- read_excel("data/003a_Cudinka_7ddm.xlsx")
cor <- read_excel("data/004a_CorUvala_11ddm.xlsx")
gul <- read_excel("data/005a_GulVrh_8ddm.xlsx")
uva <- read_excel("data/007a_Uvalica_8ddm.xlsx")
lug <- read_excel("data/009a_Lugarnica_9ddm.xlsx")

meta <- read_excel("dendrometers list.xlsx" )

# change the single digit serial number to double digit
# change the code for C.uval from CU to CO so CU is exluded to Cudinka
meta <- meta %>%
  mutate(
    `ddm_serial_no.` = sprintf("%02d",  as.integer(`ddm_serial_no.`)),
    CODE = if_else(
      Plot=="C.uvala" & str_detect (CODE, "^CU"),
      str_replace(CODE, "^CU", "CO"),
      CODE
    )
  )


head(meta)


# select only beech and fir
target_serials <- meta %>% 
  filter (str_detect(tolower(species), 
                     "fagus_sylvatica|abies_alba")) %>%
  pull ('ddm_serial_no.') %>%
  as.character()

dfs <- list(cud = cud, cor = cor, gul = gul, 
            uva = uva, lug = lug)

select_target <- function (df){
  serials <- str_match(names(df), "^\\d+\\.\\s*(\\d+)")[,2]
  keep <- names(df) == "Time" | serials %in% target_serials
  df [, keep, drop = FALSE]
}

beechfironly <- map(dfs, select_target)


# select the time series from 01/01/2025 to 12/05/2025
start_time <- as.POSIXct(
  "01/01/2025 01:00",
  format = "%m/%d/%Y %H:%M"
)

end_time <- as.POSIXct(
  "12/05/2025 01:00",
  format = "%m/%d/%Y %H:%M"
)


beechfir2025 <- lapply(beechfironly, function(data){
  data$Time <- as.POSIXct(
    data$Time, format = "%m/%d/%Y %H:%M"
  )
  data <- data[data$Time >= start_time & 
                 data$Time <= end_time,]
  return(data)
})


# keep only the time stamps at every half hour
beechfir2025_halfhr <- lapply(beechfir2025, function(data)
{
  data <- data [
    minute(data$Time)%in% c(0,30)&
      second (data$Time) == 0,
  ]
  return(data)
})

# remove N.A.
beechfir2025_halfhr_clean <- lapply(beechfir2025_halfhr, function(data)
{
  data <- na.omit(data) 
  return(data)
})


#### new codes compared to script01###
#### daily in stead of every 30 min.###

library(purrr)
beechfir2025_daily <- map(beechfir2025_halfhr_clean, function(df) {
  
  df %>%
    mutate(Date = as.Date(Time)) %>%
    group_by(Date) %>%
    summarise(
      across(where(is.numeric), ~ mean(.x, na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    rename(Time = Date)
  
})

# define the cleaned data as MYDATA
MYDATA <- beechfir2025_daily

# calculate Stem radius variation
SRV <- lapply(names(MYDATA), function(site_name){
  data <- MYDATA[[site_name]]
  
  tree_cols <- colnames(data)[2:ncol(data)]
  SRV <- data.frame(Time = data$Time)
  
  for (col in tree_cols){
    values <- data[[col]]
    fluct <- (values - values[1])/(2*pi)*1000
    SRV[[col]] <- fluct
  }
  SRV$Time <- as.POSIXct(
    SRV$Time, format = "%m/%d/%Y %H:%M"
  )
  
  SRV$Site <-  site_name
  
  return (SRV)
})


# change the df names in SRV
names (SRV) <- c("cud","cor","gul","uva","lug")

# change the column names to each sensor's unique CODE
lookup <- setNames(meta$CODE,meta$ddm_serial_no.)

SRV <- lapply(SRV, function (df){
  old <- names(df)[-1]
  serial <- sub("^\\d+\\.\\s*(\\d+)\\s+Increment.*$", "\\1", old)
  new <- unname(lookup[serial])
  names(df)[-1] <- new
  df
})

# delete the last useless column in each df
SRV <- lapply(SRV, function(d) d[, !is.na(names(d))])


#create df for site elevatoin
elev <- data.frame(
  name = c("rap","med","cud","cor","gul","rje","uva",
           "pan","lug","vre"),
  elevation = c(542,685,1097,912,836,747,858,862,930,921),
  beech_num = c(7,4,2,4,3,6,4,5,4,0),
  fir_num = c(0,0,5,4,3,0,4,0,4,3)
)

# new from sript02
# calculated the site-mean of DBH for both species
# which is to devide the SRV
# in order to remove the effect of DBH from SRV


# calculated the site-mean of DBH and height for both species
dbh <- meta %>%
  group_by (Plot, species) %>%
  summarise(
    mean_DBH = mean (d_cm, na.rm = TRUE),
    mean_height = mean (h_m, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

# to uniform the site name
plot_lookup <- data.frame(
  Plot = c("C.uvala","Cudinka","Gulanov_vrh","Lugarnica","Medvedak",
            "Panos","Rapajinka","Rjecica","Uvalica","Vreline"),
  site = c ("cor", "cud", "gul", "lug", "med",
            "pan", "rap", "rje", "uva", "vre")
)


dbh <- dbh %>% 
  left_join (plot_lookup, by = "Plot")

dbh_beech <- dbh %>%
  filter (species == "Fagus_sylvatica")%>%
  select (site, mean_DBH)

dbh_fir <- dbh %>%
  filter (species == "Abies_alba")%>%
  select (site, mean_DBH)


# select all the sensors for beech, calculate the mean of beech sensors
# in each site, then create a df for site_mean 

fagus_codes <- meta$CODE [grepl("^Fagus_sylvatica", meta$species, 
                                ignore.case = TRUE)]

SRV_site_mean_beech <- bind_rows(lapply(names(SRV), function (s){
  df <- SRV[[s]]
  cols <- intersect(names(df),fagus_codes)

  data.frame(
    Time = as.POSIXct(df$Time),
    site = s,
    mean_incr = rowMeans(df[, cols, drop = FALSE], na.rm = TRUE),
    n_sensors = length(cols)
  )
}))


# create new df with added normalize SRV 
SRV_site_mean_beech_norm <- SRV_site_mean_beech %>%
  left_join (dbh_beech, by = "site") %>%
  mutate (mean_incr_norm = mean_incr / mean_DBH)


# add elevation to the site means
SRV_site_mean_beech_norm <- SRV_site_mean_beech_norm %>%
  left_join(elev %>% mutate(name = as.character(name)) %>% select(name, elevation),
            by = c("site" = "name")) %>%
  mutate(
    site_label = paste0(site, " (", elevation, " m)"),
    # order the legend from highest to lowest elevation
    site_label = factor(site_label,
                        levels = unique(site_label[order(-elevation)]))
  )

## plot the site means for beeches by the real increment
ggplot(SRV_site_mean_beech_norm, aes(Time, mean_incr, colour = site_label)) +
  geom_line() +
  scale_colour_viridis_d(option = "D", end = 0.9) +
  labs(
    title = "Stem Radius Variation (SRV) of beeches",
    y = "Site-mean SRV of beeches [mm]", colour = "Site (elevation)") +
  theme_bw()

## plot the site means for beeches by the increment normalized by site-mean dbh
ggplot(SRV_site_mean_beech_norm, aes(Time, mean_incr_norm, colour = site_label)) +
  geom_line() +
  scale_colour_viridis_d(option = "D", end = 0.9) +
  labs(
    title = "Stem Radius Variation (SRV) of beeches, normalized by DBH",
    y = "Site-mean SRV of beeches [mm]", colour = "Site (elevation)") +
  theme_bw()


### same thing, for firs

# select all the sensors for firs, calculate the mean of fir sensors
# in each site, then create a df for site_mean 

abies_codes <- meta$CODE [grepl("^Abies_alba", meta$species, 
                                ignore.case = TRUE)]

SRV_site_mean_fir <- bind_rows(lapply(names(SRV), function (s){
  df <- SRV[[s]]
  cols <- intersect(names(df),abies_codes)
  
  data.frame(
    Time = as.POSIXct(df$Time),
    site = s,
    mean_incr = rowMeans(df[, cols, drop = FALSE], na.rm = TRUE),
    n_sensors = length(cols)
  )
}))

# create new df with added normalize SRV 
SRV_site_mean_fir_norm <- SRV_site_mean_fir %>%
  left_join (dbh_fir, by = "site") %>%
  mutate (mean_incr_norm = mean_incr / mean_DBH)


# add elevation to the site means
SRV_site_mean_fir_norm <- SRV_site_mean_fir_norm %>%
  left_join(elev %>% mutate(name = as.character(name)) %>% select(name, elevation),
            by = c("site" = "name")) %>%
  mutate(
    site_label = paste0(site, " (", elevation, " m)"),
    # order the legend from highest to lowest elevation
    site_label = factor(site_label,
                        levels = unique(site_label[order(-elevation)]))
  )

## plot the site means for firs
ggplot(SRV_site_mean_fir_norm, aes(Time, mean_incr, colour = site_label)) +
  geom_line() +
  scale_colour_viridis_d(option = "D", end = 0.9) +
  labs(
    title = "Stem Radius Variation (SRV) of firs",
    y = "Site-mean SRV of firs [mm]", colour = "Site (elevation)") +
  theme_bw()

## plot the site means for firs by the increment normalized by site-mean dbh
ggplot(SRV_site_mean_fir_norm, aes(Time, mean_incr_norm, colour = site_label)) +
  geom_line() +
  scale_colour_viridis_d(option = "D", end = 0.9) +
  labs(
    title = "Stem Radius Variation (SRV) of firs, normalized by DBH",
    y = "Site-mean SRV of firs [mm]", colour = "Site (elevation)") +
  theme_bw()



################
###############
###
###   new in script 04
###
################
################

mybeech <- SRV_site_mean_beech_norm
myfir <- SRV_site_mean_fir_norm

summary(mybeech)
head (mybeech)


# 1. Prepare: DOY + zero-growth (ZG) curve ---------------------------------
mybeech <- mybeech %>%
  mutate(doy = as.numeric(format(Time, "%j"))) %>%
  group_by(site_label) %>%
  arrange(doy, .by_group = TRUE) %>%
  mutate(
    GRO      = cummax(mean_incr) - mean_incr[1],            # absolute, µm
    GRO_norm = cummax(mean_incr_norm) - mean_incr_norm[1]   # relative to DBH
  ) %>%
  ungroup()


# 2. Gompertz and helper for metrics -----------------------------------------
gomp <- function(t, A, b, k) A * exp(-b * exp(-k * t))

fit_site <- function(d, yvar = "GRO_norm") {
  t <- d$doy; y <- d[[yvar]]
  A0  <- max(y)
  t50 <- t[which(y >= 0.5 * A0)[1]]
  k0  <- 0.03
  b0  <- exp(k0 * t50)                     # since inflection = ln(b)/k
  nlsLM(y ~ gomp(t, A, b, k),
        start = list(A = A0, b = b0, k = k0),
        control = nls.lm.control(maxiter = 500))
}

metrics <- function(m) {
  p <- coef(m); A <- p["A"]; b <- p["b"]; k <- p["k"]
  tp <- function(q) -log(-log(q) / b) / k     # DOY at fraction q of A
  tibble(A = A, b = b, k = k,
         onset_doy      = tp(0.05),
         inflection_doy = log(b) / k,         # = DOY of max growth rate
         cessation_doy  = tp(0.95),
         max_rate       = A * k / exp(1),     # µm per day
         duration       = tp(0.95) - tp(0.05),
         RMSE           = sqrt(mean(resid(m)^2)))
}

# 3. Fit all sites ----------------------------------------------------------
parameter_beech <- mybeech %>%
  group_by(site_label, elevation) %>%
  group_modify(~ {
    m <- fit_site(.x, "GRO_norm")
    metrics(m)
  }) %>% ungroup()

print(parameter_beech)


# 4. Plot ----------------------------------------------------------------------
predict_beech <- mybeech %>%
  group_by(site_label) %>%
  group_modify(~ {
    m <- fit_site(.x, "GRO_norm")
    tibble(doy = .x$doy, fit = predict(m))
  })

ggplot(mybeech, aes(doy, GRO_norm)) +
  geom_point(size = 0.6, alpha = 0.5) +
  geom_line(data = predict_beech, aes(y = fit), colour = "red", linewidth = 0.9) +
  facet_wrap(~ site_label) +
  labs(
    title = "Beech Stem Radius Growth Curve, Plitvice 2025, DBH effect removed",
    x = "Day of year", y = "Stem radius increment")


#same thing for fir

summary(myfir)
head (myfir)

# 1. Prepare: DOY + zero-growth (ZG) curve ---------------------------------
myfir <- myfir %>%
  mutate(doy = as.numeric(format(Time, "%j"))) %>%
  group_by(site_label) %>%
  arrange(doy, .by_group = TRUE) %>%
  mutate(
    GRO      = cummax(mean_incr) - mean_incr[1],            # absolute, µm
    GRO_norm = cummax(mean_incr_norm) - mean_incr_norm[1]   # relative to DBH
  ) %>%
  ungroup()


# 2. Gompertz and helper for metrics -----------------------------------------
gomp <- function(t, A, b, k) A * exp(-b * exp(-k * t))

fit_site <- function(d, yvar = "GRO_norm") {
  t <- d$doy; y <- d[[yvar]]
  A0  <- max(y)
  t50 <- t[which(y >= 0.5 * A0)[1]]
  k0  <- 0.03
  b0  <- exp(k0 * t50)                     # since inflection = ln(b)/k
  nlsLM(y ~ gomp(t, A, b, k),
        start = list(A = A0, b = b0, k = k0),
        control = nls.lm.control(maxiter = 500))
}

metrics <- function(m) {
  p <- coef(m); A <- p["A"]; b <- p["b"]; k <- p["k"]
  tp <- function(q) -log(-log(q) / b) / k     # DOY at fraction q of A
  tibble(A = A, b = b, k = k,
         onset_doy      = tp(0.05),
         inflection_doy = log(b) / k,         # = DOY of max growth rate
         cessation_doy  = tp(0.95),
         max_rate       = A * k / exp(1),     # µm per day
         duration       = tp(0.95) - tp(0.05),
         RMSE           = sqrt(mean(resid(m)^2)))
}

# 3. Fit all sites ----------------------------------------------------------
parameter_fir <- myfir %>%
  group_by(site_label, elevation) %>%
  group_modify(~ {
    m <- fit_site(.x, "GRO_norm")
    metrics(m)
  }) %>% ungroup()

print(parameter_fir)


# 4. Plot ----------------------------------------------------------------------
predict_fir <- myfir %>%
  group_by(site_label) %>%
  group_modify(~ {
    m <- fit_site(.x, "GRO_norm")
    tibble(doy = .x$doy, fit = predict(m))
  })

ggplot(myfir, aes(doy, GRO_norm)) +
  geom_point(size = 0.6, alpha = 0.5) +
  geom_line(data = predict_fir, aes(y = fit), colour = "red", linewidth = 0.9) +
  facet_wrap(~ site_label) +
  labs(
    title = "Fir Stem Radius Growth Curve, Plitvice 2025, DBH effect removed",
    x = "Day of year", y = "Stem radius increment")




#####
#####
##
#####
#####

# plot all the predicted curve in one graph.
ggplot() +
  geom_point(data = mybeech, aes(doy, GRO_norm, colour = site_label),
             size = 0.5, alpha = 0.25) +
  geom_line(data = predict_beech, aes(doy, fit, colour = site_label),
            linewidth = 1) +
  scale_colour_viridis_d(option = "D", end = 0.9) +
  labs(
    title = "Growth Curve for beeches, Plitvice 2025",
    x = "Day of year",
    y = "Stem radius increment",
       colour = "Site") +
  theme_bw()

ggplot() +
  geom_point(data = myfir, aes(doy, GRO_norm, colour = site_label),
             size = 0.5, alpha = 0.25) +
  geom_line(data = predict_fir, aes(doy, fit, colour = site_label),
            linewidth = 1) +
  scale_colour_viridis_d(option = "D", end = 0.9) +
  labs(
    title = "Growth Curve for firs, Plitvice 2025",
    x = "Day of year",
    y = "Stem radius increment",
       colour = "Site") +
  theme_bw()



# compare parameters for both species
parameter_all <- bind_rows(
  parameter_beech %>%
    mutate(species = "Beech"),
  
  parameter_fir %>%
    mutate(species = "Fir")
)


#### to be checked from here 20261128
####
####

# visulize the paramters

parameter_all <- parameter_all %>%
  mutate(site_label = fct_reorder(site_label, elevation))


ggplot(parameter_all, aes(y = site_label, colour = species)) +
  geom_linerange(aes(xmin = onset_doy, xmax = cessation_doy),
                 linewidth = 2, alpha = 0.5,
                 position = position_dodge(width = 0.6)) +
  geom_point(aes(x = inflection_doy), size = 3.5,
             position = position_dodge(width = 0.6)) +
  labs(x = "Day of year", y = NULL, colour = "Species",
       caption = "Bar = onset to cessation (5-95% of A); dot = inflection (max growth rate)") +
  theme_bw()



params_long <- parameter_all %>%
  pivot_longer(c(onset_doy, inflection_doy, cessation_doy, duration, max_rate),
               names_to = "metric", values_to = "value") %>%
  mutate(metric = factor(metric,
                         levels = c("onset_doy", "inflection_doy", "cessation_doy",
                                    "duration", "max_rate"),
                         labels = c("Onset (DOY)", "Inflection (DOY)", "Cessation (DOY)",
                                    "Duration (days)", "Max growth rate")))

ggplot(params_long, aes(elevation, value, colour = species)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.7) +
  facet_wrap(~ metric, scales = "free_y", ncol = 3) +
  labs(x = "Elevation (m)", y = NULL, colour = "Species") +
  theme_bw()


ggplot(params_long, aes(species, value, fill = species)) +
  geom_boxplot(alpha = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.1, size = 2) +
  facet_wrap(~ metric, scales = "free_y", ncol = 3) +
  labs(x = NULL, y = NULL) +
  theme_bw() +
  theme(legend.position = "none")
