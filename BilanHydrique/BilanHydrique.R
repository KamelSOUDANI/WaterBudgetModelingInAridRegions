
# Chargement des packages
library(readr)
library(lubridate)
library(dplyr)
library(ggplot2)
library(lubridate)
library(patchwork)
library(zoo)
rm(list = ls())
gc()

#Data Solar radiation NASA: https://power.larc.nasa.gov/api/temporal/daily/point?parameters=ALLSKY_SFC_SW_DWN,T2M,RH2M,WS2M&community=AG&longitude=141.71&latitude=-31.09&start=19890101&end=20240423&format=CSV
# Data Solar radiation ERA 5 : https://cds.climate.copernicus.eu/datasets/reanalysis-era5-single-levels?tab=overview
#NDVI and LAI : https://code.earthengine.google.com/b7e6c5993ff53fe651fc04076bd7bc56
# --------------------------------------
# Soil : 
# Data used : https://developers.google.com/earth-engine/datasets/catalog/CSIRO_SLGA?hl=fr
#https://sydney-informatics-hub.github.io/dataharvester/articles/slga.html
# GEE Script to extract soil parameters (field capacity and wilting point and soil texture) for the study area (Shrubland aride) :
# https://code.earthengine.google.com/bd5d8a649e1aa45908d58e4372f06b52

#-----------------------------------------
# Input data
# Meteo from field measurements
path <- "D:/Recherche/PhDDureux/BilanHydrique/"
#path <- "C:/Users/ksoudan/Desktop/Dureux/"
df <- read.csv(paste0(path, "Data_Meteo.csv"),sep=';')
names(df)



# Solar Radiation from ERA5 and NASA POWER
SolarRadiation_Power <- read.csv(paste0(path, "SolarRadiation_Power.csv"))
SolarRadiation_era <- read.csv(paste0(path, "SolarRadiation_era.csv"))
SolarRadiation_era$DATE   <- as.Date(SolarRadiation_era$DATE)
SolarRadiation_Power$DATE <- as.Date(SolarRadiation_Power$DATE)
df$DATE <- as.Date(df$RainDate, format = "%d/%m/%Y")

rm(df_rad, df_all)

df_rad <- merge(
  SolarRadiation_era,
  SolarRadiation_Power,
  by = "DATE",
  all = TRUE
)

df_all <- merge(
  df_rad,
  df,
  by = "DATE",
  all = TRUE
)

names(df_all)


### 1) Cleaning data
df_all$DATE <- trimws(df_all$DATE)        # invisible spaces
df_all$DATE <- gsub("\r", "", df_all$DATE) # windows characters

### 2) Date conversion format
df_all$DATE <- as.Date(df_all$DATE, format = "%Y-%m-%d")

### 3) Verification 
summary(df_all$DATE)
class(df_all$DATE)
head(df_all$DATE)

# Subplots
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))

# 1. Max_Precip
plot(df_all$DATE, df_all$Max_Precip, type = "l", col = "blue",
     xlab = "Date", ylab = "Max Precip (mm)",
     main = "Max Precipitation")

# 2. MeanAirTemp
plot(df_all$DATE, df_all$MeanAirTemp, type = "l", col = "red",
     xlab = "Date", ylab = "Mean Air Temp (°C)",
     main = "Mean Air Temperature")

# 3. RelativAirHumidity
plot(df_all$DATE, df_all$RelativAirHumidity, type = "l", col = "darkgreen",
     xlab = "Date", ylab = "Relative Humidity (%)",
     main = "Relative Air Humidity")

# 4. MeanWinSpeed
plot(df_all$DATE, df_all$MeanWinSpeed, type = "l", col = "purple",
     xlab = "Date", ylab = "Wind Speed (m/s)",
     main = "Mean Wind Speed")

# 5. SSRD_MJ (ERA5)
plot(df_all$DATE, df_all$SSRD_MJ, type = "l", col = "orange",
     xlab = "Date", ylab = "SSRD (MJ/m²/j)",
     main = "Solar Radiation ERA5 (SSRD_MJ)")

# 6. Rs_POWER (NASA POWER)
plot(df_all$DATE, df_all$Rs_POWER, type = "l", col = "brown",
     xlab = "Date", ylab = "Rs POWER (MJ/m²/j)",
     main = "Solar Radiation NASA POWER")



# Scatter plots
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))

df_all$SSRD=df_all$SSRD/1000 # conversion Solar radiation ERA5 de W/m² en MJ/m²/j
# 1. ERA5 temperature_2m vs NASA POWER T2M
plot(df_all$temperature_2m, df_all$T2M,
     xlab = "ERA5 temperature_2m (°C)",
     ylab = "NASA POWER T2M (°C)",
     main = "ERA5 vs POWER Temperature",
     pch = 19, col = rgb(0, 0, 1, 0.4))

# 2. Station MeanAirTemp vs NASA POWER T2M
plot(df_all$MeanAirTemp, df_all$T2M,
     xlab = "Station MeanAirTemp (°C)",
     ylab = "NASA POWER T2M (°C)",
     main = "Station vs POWER Temperature",
     pch = 19, col = rgb(1, 0, 0, 0.4))

# 3. Station RelativAirHumidity vs NASA POWER RH2M
plot(df_all$RelativAirHumidity, df_all$RH2M,
     xlab = "Station Relative Humidity (%)",
     ylab = "NASA POWER RH2M (%)",
     main = "Station vs POWER Humidity",
     pch = 19, col = rgb(0, 0.5, 0, 0.4))

# 4. Station MeanWinSpeed vs NASA POWER WS2M
MeanWindSpeed <- as.numeric(df_all$MeanWinSpeed) * (1000/3600) # Convertir de km/h en m/s
plot(MeanWindSpeed, df_all$WS2M,
     xlab = "Station Wind Speed (m/s)",
     ylab = "NASA POWER WS2M (m/s)",
     main = "Station vs NASA POWER Wind Speed",
     pch = 19, col = rgb(0.5, 0, 0.5, 0.4))


# 5. Max_Precip vs ERA_total_Precipitation
ERA_total_Precipitation = as.numeric(df_all$total_precipitation)*1000
plot(df$Max_Precip, ERA_total_Precipitation,
     xlab = "Station Precipitation (mm)",
     ylab = "ERA Total Precipitation (mm)",
     main = "Station vs ERA Precipitation",
     pch = 19, col = rgb(0.5, 0, 0, 0.4))
# 6. Solar radiation NASA vs ERA 
plot(df_all$Rs_POWER, df_all$SSRD_MJ,
     xlab = "Solar radiation NASA Power (MJ/m^2/j)",
     ylab = "Solar radiation ERA (MJ/m^2/j)",
     main = "Station vs NASA POWER Solar radiation",
     pch = 19, col = rgb(0.5, 0, 0, 0.4))


# Cleaning

df_all$Max_Precip[is.na(df_all$Max_Precip)] <- 0
df_all$Rs_POWER[is.na(df_all$Rs_POWER)] <- 0
df_all$MeanWinSpeed[is.na(df_all$MeanWinSpeed)] <- 0

df_all$MeanAirTemp <- zoo::na.approx(df_all$MeanAirTemp, na.rm = FALSE)
df_all$RelativAirHumidity <- zoo::na.approx(df_all$RelativAirHumidity, na.rm = FALSE)


df_all$Max_Precip[is.na(df_all$Max_Precip)] <- 0
df_all$Rs_POWER[is.na(df_all$Rs_POWER)] <- 0
df_all$MeanWinSpeed[is.na(df_all$MeanWinSpeed)] <- 0

df_all$MeanAirTemp <- zoo::na.approx(df_all$MeanAirTemp, na.rm = FALSE)
df_all$RelativAirHumidity <- zoo::na.approx(df_all$RelativAirHumidity, na.rm = FALSE)



#NDVI and LAI From MODIS 
# https://code.earthengine.google.com/b7e6c5993ff53fe651fc04076bd7bc56

pathndvilai= "D:/Recherche/PhDDureux/NDVI/"

lai  <- read_csv(paste0(pathndvilai, "LAI_MODIS_averagedOver8kmsq4days.txt"))
ndvi <- read_csv(paste0(pathndvilai, "NDVI_MODIS_averagedOver8kmsq8days.txt"))
lai$DATE <- parse_date_time(lai$`system:time_start`, orders = "b d, Y")
ndvi$DATE <-parse_date_time(ndvi$`system:time_start`, orders = "b d, Y")
# Add ndvi and lai to df_all
df_all$Date <- as.Date(df_all$DATE)
lai$Date    <- as.Date(lai$DATE)
ndvi$Date   <- as.Date(ndvi$DATE)

###Interpolation (linear) of  LAI at dates of df_all (no extrapolation)
lai_Int <- approx(
  x = lai$Date,
  y = lai$Lai,
  xout = df_all$Date,
  method = "linear",
  rule = 1   # 
)$y

###Interpolation (linear) of  NDVI  at dates of df_all (no extrapolation)
ndvi_Int <- approx(
  x = ndvi$Date,
  y = ndvi$NDVI,
  xout = df_all$Date,
  method = "linear",
  rule = 1   # 
)$y

### 4. all dataframe
df_all_withLAINDVI <- df_all %>%
  mutate(
    LAI  = lai_Int,
    NDVI = ndvi_Int
  )

summary(df_all_withLAINDVI$LAI)
summary(df_all_withLAINDVI$NDVI)
head(df_all_withLAINDVI)

# NDVI min et max used to get time series of evolution of Kndvi  - fraction of vegetation (between 0 and 1)
ndvi_min <- min(df_all_withLAINDVI$NDVI, na.rm = TRUE)
ndvi_max <- max(df_all_withLAINDVI$NDVI, na.rm = TRUE)

#  Kndvi 
df_all_withLAINDVI$Kndvi <- (df_all_withLAINDVI$NDVI - ndvi_min) /
  (ndvi_max - ndvi_min)
df_all_withLAINDVI$Kndvi[df_all_withLAINDVI$Kndvi < 0] <- 0
df_all_withLAINDVI$Kndvi[df_all_withLAINDVI$Kndvi > 1] <- 1

## Vegetation fraction  <- Kfix * df_all_withLAINDVI$Kndvi
# Kfix proportion to be fixed to get reaf maximum vegetation fraction

par(mfrow = c(3, 1), mar = c(4, 4, 3, 1))

# 1. NDVI
plot(df_all_withLAINDVI$DATE, df_all_withLAINDVI$NDVI,
     type = "l", col = "green",
     xlab = "Date", ylab = "NDVI",
     main = "NDVI MODIS",
     xlim = range(df_all_withLAINDVI$DATE))

# 2. LAI
plot(df_all_withLAINDVI$DATE, df_all_withLAINDVI$LAI,
     type = "l", col = "green",
     xlab = "Date", ylab = "LAI (m²/m²)",
     main = "LAI MODIS",
     xlim = range(df_all_withLAINDVI$DATE))
# 3. Kndvi
plot(df_all_withLAINDVI$DATE, df_all_withLAINDVI$Kndvi,
     type = "l", col = "green",
     xlab = "Date", ylab = "Kndvi",
     main = "Time series of vegetation fraction before correction",
     xlim = range(df_all_withLAINDVI$DATE))



# Soil 

# Data used : https://developers.google.com/earth-engine/datasets/catalog/CSIRO_SLGA?hl=fr
#https://sydney-informatics-hub.github.io/dataharvester/articles/slga.html
# GEE Script to extract soil parameters (field capacity and wilting point) for the study area (Shrubland aride) :
# https://code.earthengine.google.com/bd5d8a649e1aa45908d58e4372f06b52
# Based p
# PWP depth, value (0-5, 5-15,15-30, 30-60, 60-100 cm )
# 2.5,0.161
# 10,0.172
# 22.5,0.199
# 45,0.214
# 80,0.224

# # FC depth, value
# 2.5,0.328
# 10,0.336
# 22.5,0.357
# 45,0.375
# 80,0.384

# Weigthed average for the three layers (0-30 cm, 30-60 cm and 60-100 cm) :


###############################################
# MODEL 

# 1. SOIL PARAMETERS (Shrubland)


# depth of the three layers (top soil, middle and botton) (mm)
#Generally soil has layers that are different

Z1 <- 300   # 0-30 cm
Z2 <- 300   # 30-60 cm
Z3 <- 400   # 60-100 cm

# Field capacity (m3/m3) // From CSIRO_SLGA but Need to better determined (may be low)
theta1_CC <- 0.344
theta2_CC <- 0.375
theta3_CC <- 0.384

#Water content at wilting point (m3/m3) // / From CSIRO_SLGA but Need to better determined (it seems too high)
theta1_PF <- 0.183
theta2_PF <- 0.214
theta3_PF <- 0.224

#Field capacity water storage (mm)
S1_CC <- theta1_CC * Z1
S2_CC <- theta2_CC * Z2
S3_CC <- theta3_CC * Z3
S_CC=S1_CC+S2_CC+S3_CC
# Wilting point water storage (mm) (mm)
S1_PF <- theta1_PF * Z1
S2_PF <- theta2_PF * Z2
S3_PF <- theta3_PF * Z3

S_PF=S1_PF+S2_PF+S3_PF

# 2. VEGETATION PARAMETERS

I_max <- 0.5     # Water intercepted by canopy (without reaching the soil) (mm) 

# Distribution of roots (the sum is one : 40% in layer 1, 35% in layer 2 and 25% in layer 3) // To be verified or it is possible to put the same proportion if no information
w1 <- 0.40
w2 <- 0.35
w3 <- 0.25


###############################################
# 3. GLOBAL WATER STRESS
###############################################

# Total available water capacity (AWC)
RU <- (S1_CC - S1_PF) + (S2_CC - S2_PF) + (S3_CC - S3_PF)

# Minimum threshold = total wilting point
S_min <- S1_PF + S2_PF + S3_PF

# Optimal threshold = S_min + 1/3 of the available water capacity (below vegetation stress occurs)
S_opt <- S_min + (RU / 3)


###############################################
# 4. Water storage  at initial conditions
###############################################
k=1 #Soil is at its field capacity at the beginning (Junary but to be recalibrated)
S1 <- k * S1_CC
S2 <- k* S2_CC
S3 <- k* S3_CC

###############################################
# 5. Soil moisture for validation
###############################################
### 5-1
#Soil moisture for VALIDATION FROM SMAP used for validation
# https://code.earthengine.google.com/b7e6c5993ff53fe651fc04076bd7bc56

#sm_surface in m3/m3 of soil over 5 cm -> *50 to get mm of water in the soil
pathndvilai= "D:/Recherche/PhDDureux/NDVI/"
sm2020 <- read_csv(paste0(pathndvilai, "SMAP_all2020.txt"))
sm2020$DATE <- parse_date_time(sm2020$`system:time_start`, orders = "b d, Y")
sm2021 <- read_csv(paste0(pathndvilai, "SMAP_all2021.txt"))
sm2021$DATE <- parse_date_time(sm2021$`system:time_start`, orders = "b d, Y")
sm2022 <- read_csv(paste0(pathndvilai, "SMAP_all2022.txt"))
sm2022$DATE <- parse_date_time(sm2022$`system:time_start`, orders = "b d, Y")
sm2023 <- read_csv(paste0(pathndvilai, "SMAP_all2023.txt"))
sm2023$DATE <- parse_date_time(sm2023$`system:time_start`, orders = "b d, Y")
sm2024 <- read_csv(paste0(pathndvilai, "SMAP_all2024.txt"))
sm2024$DATE <- parse_date_time(sm2024$`system:time_start`, orders = "b d, Y")
sm_all2020_2024 <- rbind(sm2020, sm2021, sm2022, sm2023, sm2024)

sm_all_2020_2024_daily <- sm_all2020_2024 %>%
  group_by(DATE) %>%
  summarise(across(
    .cols = c(sm_profile,
              sm_profile_wetness,
              sm_rootzone,
              sm_rootzone_wetness,
              sm_surface,
              sm_surface_wetness),
    .fns = ~ mean(.x, na.rm = TRUE)
  ))

### ---------------------------------------------------------
### ### 5-2. CONVERSION SURFACE WETNESS
### ---------------------------------------------------------
theta_surf_CC=theta1_CC
theta_surf_PF=theta1_PF
Z_surf=50 # depth of the surface layer in mm (0-5 cm)
sm_all_2020_2024_daily$sm_surface_0_5cm_mm <- apply(
  sm_all_2020_2024_daily, 1, function(row) {
    W <- as.numeric(row["sm_surface_wetness"]) 
    
    
    theta_surf <- theta_surf_PF + W * (theta_surf_CC - theta_surf_PF)
    S_surf <- theta_surf * Z_surf
    return(S_surf)
  }
)

### ---------------------------------------------------------
### 5- 3. CONVERSION ROOTZONE WETNESS (0–100 cm)
### ---------------------------------------------------------

sm_all_2020_2024_daily$sm_rootzone_0_100cm_mm <- apply(
  sm_all_2020_2024_daily, 1, function(row) {
    
    W <- as.numeric(row["sm_rootzone_wetness"])   # wetness SMAP rootzone
    
    # Stock d’eau dans chaque couche
    S1 <- (theta1_PF + W * (theta1_CC - theta1_PF)) * Z1
    S2 <- (theta2_PF + W * (theta2_CC - theta2_PF)) * Z2
    S3 <- (theta3_PF + W * (theta3_CC - theta3_PF)) * Z3
    
    # Stock total (mm)
    S_rootzone <- S1 + S2 + S3
    return(S_rootzone)
  }
)


###############################################
# 6. Model 
###############################################


n <- nrow(df_all)

df_result <- data.frame(
  DATE = rep(as.Date(NA), n),
  S1 = rep(NA_real_, n),
  S2 = rep(NA_real_, n),
  S3 = rep(NA_real_, n),
  STot = rep(NA_real_, n),
  ET_r = rep(NA_real_, n),
  drainage = rep(NA_real_, n)
)



# years
df_all_withLAINDVI_used <- subset(df_all_withLAINDVI, !is.na(Kndvi) & Kndvi > 0)


years <- unique(df_all_withLAINDVI_used$YEAR)

for (yr in years) {
  
  # Days in the current year
  idx <- which(df_all_withLAINDVI_used$YEAR == yr)
  
  
  # Initialisation at each year (two options: stard from maximum of from the end of the year)
  # S1 <- k * S1_CC // k is one
  # S2 <- k * S2_CC
  # S3 <- k * S3_CC
  
  S1 <- S1
  S2 <- S2
  S3 <- S3
  
  # Boucle journali?re sur l'ann?e
  
  # 
  # names(df_all)
  # [1] "DATE"                        "system.index"                "surface_net_solar_radiation"
  # [4] "SSRD"                        "temperature_2m"              "total_precipitation"        
  # [7] ".geo"                        "SSRD_MJ"                     "YEAR"                       
  # [10] "DOY"                         "Rs_POWER"                    "T2M"                        
  # [13] "RH2M"                        "WS2M"                        "StationNumber"              
  # [16] "RainDate"                    "Day"                         "Month"                      
  # [19] "Year"                        "Max_Precip"                  "MeanAirTemp"                
  # [22] "MinAirTemp"                  "MaxAirTemp"                  "MeanDewPTemp"               
  # [25] "RelativAirHumidity"          "MeanWinSpeed"                "AirPressure" 
  for (i in idx) {
    
    print(i)
    
    
    P  <- as.numeric(df_all_withLAINDVI_used$Max_Precip[i])
    T  <- as.numeric(df_all_withLAINDVI_used$MeanAirTemp[i])
    u2 <- as.numeric(df_all_withLAINDVI_used$MeanWinSpeed[i]) * (1000/3600)  # Convertir de km/h en m/s
    RH <- as.numeric(df_all_withLAINDVI_used$RelativAirHumidity[i])
    Rs <-as.numeric(df_all_withLAINDVI_used$Rs_POWER[i])
    NDVIval <- as.numeric(df_all_withLAINDVI_used$NDVI[i])
    LAIval <- as.numeric(df_all_withLAINDVI_used$lai[i])
    Kndvi=df_all_withLAINDVI_used$Kndvi[i]
    
    print(P)
    
    
    ###############################################
    # Penman-Monteith FAO-56 (direct)
    ###############################################
    
    es <- 0.6108 * exp((17.27 * T) / (T + 237.3))
    ea <- es * RH / 100
    delta <- 4098 * es / (T + 237.3)^2
    gamma <- 0.066
    Rn <- 0.77 * Rs
    
    ET0 <- (0.408 * delta * Rn + gamma * (900/(T+273)) * u2 * (es - ea)) /
      (delta + gamma * (1 + 0.34 * u2))
    ET0 <- max(0, ET0)
    
    ###############################################
    # Maximum Transpiration corrected under high VPD and high temperature despite the available water in the soil
    ###############################################
    
    VPD <- es - ea
    
    D0 <- 1.5  # kPa, to be calibrated
    f_stom <- 1 / (1 + VPD / D0)
    # Stomatal closure uner high VPD
    Kfix=0.8 # Correction coefficient of vegetation cover 
    
    f_veg= Kfix*Kndvi
    f_soil= 1-f_veg
    ET_pveg <- f_veg * ET0*f_stom # Tanspiration is corrected by f_stom
    
    ###########################################
    #Maximum Evaporation directly from bare soil
    ##########################################
    
    ET_psoil <- f_soil * ET0
    
    ###############################################
    # Interception
    ###############################################
    
    I <- min(P, I_max)
    
    #Precipitation reaching the soil and vegetation 
    
    P_sol <- P - I
    
    ###############################################
    # Stress depending on water available
    ###############################################
    
    S_tot <- S1 + S2 + S3
    
    if (S_tot >= S_opt) {
      f_stress <- 1
    } else if (S_tot <= S_min) {
      f_stress <- 0
    } else {
      f_stress <- (S_tot - S_min) / (S_opt - S_min)
    }
    
    # Evaporation limited in the upper layer // to checked - here only upper layer is considered (we can also consider all layers)
    
    if (S1 >= S1_CC) {
      decreaseFactor <- 0
    } else {
      decreaseFactor <- 1 - (S1 - S1_PF) / (S1_CC - S1_PF)
    }
    
    
    # Decrease factor considering all layers
    # if (S_tot >= S_CC) {
    #   decreaseFactor <- 0
    # } else {
    #   decreaseFactor <- 1 - (S_tot - S_PF) / (S_CC - S_PF)
    # }
    # 
   
    ET_rsoil <- ET_psoil * (1 - decreaseFactor)
    ET_rveg <- ET_pveg * f_stress
    ET_r <- ET_rveg + ET_rsoil
    
    ###############################################
    #Roots
    ###############################################
    
    ET1 <- w1 *  ET_rveg+ET_rsoil
    ET2 <- w2 *  ET_rveg+ET_rsoil
    ET3 <- w3 *  ET_rveg+ET_rsoil
    
    ###############################################
    # Water budget
    ###############################################
    
    #La teneur en eau n'est jamais en dessous du point de fletrissement
    # On fait l'hypoth?se que l'eau alimente la couche inf?rieure si la teneur en eau d?passe la capacit? au champ
    # L'Evapotranspiration est fortement r?duite si l'eau dans le sol atteint le point de fletrissement. 
    # et de toute mani?re on descend pas en dessous
    
    # layer  1 
    S1_star <- S1 + P_sol - ET1
    
    # Low limit : PF 
    if (S1_star < S1_PF) {
      ET1 <- S1 + P_sol - S1_PF   # 
      S1_star <- S1_PF
    }
    
    # High limit : CC
    if (S1_star > S1_CC) {
      Perc1 <- S1_star - S1_CC
      S1 <- S1_CC
    } else {
      Perc1 <- 0
      S1 <- S1_star
    }
    
    # 2
    
    S2_star <- S2 + Perc1 - ET2
    
    if (S2_star < S2_PF) {
      ET2 <- S2 + Perc1 - S2_PF
      S2_star <- S2_PF
    }
    
    if (S2_star > S2_CC) {
      Perc2 <- S2_star - S2_CC
      S2 <- S2_CC
    } else {
      Perc2 <- 0
      S2 <- S2_star
    }
    
    # 3
    S3_star <- S3 + Perc2 - ET3
    
    if (S3_star < S3_PF) {
      ET3 <- S3 + Perc2 - S3_PF
      S3_star <- S3_PF
    }
    
    if (S3_star > S3_CC) {
      drainage <- S3_star - S3_CC
      S3 <- S3_CC
    } else {
      drainage <- 0
      S3 <- S3_star
    }
    
    
    
    
    ###############################################
    # Save simulation
    ###############################################
    j=i+1
    df_result$DATE[j] <- df_all_withLAINDVI_used$DATE[j]
    df_result$S1[j] <- S1
    df_result$S2[j] <- S2
    df_result$S3[j] <- S3
    df_result$STot[j] <- S_tot
    df_result$ET_r[j] <- ET_r
    df_result$drainage[j] <- drainage
    
    print(j)
  }
}




###############################################
# Charts
###############################################

df_result$DATE <- as.Date(df_result$DATE)

par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))

# --- 1. S1 ---
plot(df_result$DATE, df_result$S1, type = "l", col = "blue",
     xlab = "Date", ylab = "S1",
     main = "S1 - Time Series",
     ylim = range(df_result$S1, na.rm = TRUE))

# --- 2. S2 ---
plot(df_result$DATE, df_result$S2, type = "l", col = "red",
     xlab = "Date", ylab = "S2",
     main = "S2 - Time Series",
     ylim = range(df_result$S2, na.rm = TRUE))

# --- 3. S3 ---
plot(df_result$DATE, df_result$S3, type = "l", col = "darkgreen",
     xlab = "Date", ylab = "S3",
     main = "S3 - Time Series",
     ylim = range(df_result$S3, na.rm = TRUE))

# --- 4. ET_r ---
plot(df_result$DATE, df_result$ET_r, type = "l", col = "purple",
     xlab = "Date", ylab = "ET_r",
     main = "ET_r - Time Series",
     ylim = range(df_result$ET_r, na.rm = TRUE))

# --- 5. drainage ---
plot(df_result$DATE, df_result$drainage, type = "l", col = "brown",
     xlab = "Date", ylab = "Drainage",
     main = "Drainage - Time Series",
     ylim = range(df_result$drainage, na.rm = TRUE))

# --- 6. (optionnel) S1 + S2 + S3 superposés ---
plot(df_result$DATE, df_result$S1, type = "l", col = "blue",
     xlab = "Date", ylab = "Stock (mm)",
     main = "S1 / S2 / S3 superposés",
     ylim = range(c(df_result$S1, df_result$S2, df_result$S3), na.rm = TRUE))
lines(df_result$DATE, df_result$S2, col = "red")
lines(df_result$DATE, df_result$S3, col = "darkgreen")
legend("topright", legend = c("S1", "S2", "S3"),
       col = c("blue", "red", "darkgreen"), lty = 1, bty = "n")


# Charts for a fixed period

df_result$DATE <- as.Date(df_result$DATE)


year_start <- 2020
year_end   <- 2024

df_period <- subset(df_result,
                    format(DATE, "%Y") >= year_start &
                      format(DATE, "%Y") <= year_end)

par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))

# --- 1. S1 ---
plot(df_period$DATE, df_period$S1, type = "l", col = "blue",
     xlab = "Date", ylab = "S1",
     main = paste("S1 -", year_start, "à", year_end),
     ylim = range(df_period$S1, na.rm = TRUE))

# --- 2. S2 ---
plot(df_period$DATE, df_period$S2, type = "l", col = "red",
     xlab = "Date", ylab = "S2",
     main = paste("S2 -", year_start, "à", year_end),
     ylim = range(df_period$S2, na.rm = TRUE))

# --- 3. S3 ---
plot(df_period$DATE, df_period$S3, type = "l", col = "darkgreen",
     xlab = "Date", ylab = "S3",
     main = paste("S3 -", year_start, "à", year_end),
     ylim = range(df_period$S3, na.rm = TRUE))

# --- 4. ET_r ---
plot(df_period$DATE, df_period$ET_r, type = "l", col = "purple",
     xlab = "Date", ylab = "ET_r",
     main = paste("ET_r -", year_start, "à", year_end),
     ylim = range(df_period$ET_r, na.rm = TRUE))

# --- 5. Drainage ---
plot(df_period$DATE, df_period$drainage, type = "l", col = "brown",
     xlab = "Date", ylab = "Drainage",
     main = paste("Drainage -", year_start, "à", year_end),
     ylim = range(df_period$drainage, na.rm = TRUE))

# --- 6. S1 + S2 + S3 superposés ---
plot(df_period$DATE, df_period$S1, type = "l", col = "blue",
     xlab = "Date", ylab = "Stock (mm)",
     main = paste("S1 / S2 / S3 / STot-", year_start, "à", year_end),
     ylim = range(c(df_period$S1, df_period$S2, df_period$S3,df_period$STot), na.rm = TRUE))
lines(df_period$DATE, df_period$S2, col = "red")
lines(df_period$DATE, df_period$S3, col = "green")
lines(df_period$DATE, df_period$S2, col = "red")
lines(df_period$DATE, df_period$STot, col = "black")

legend("topright", legend = c("S1", "S2", "S3","STot"),
       col = c("blue", "red", "green",'black'), lty = 2, bty = "n")


# ## Validation  only during the period 2020-2024


sm_all_2020_2024_daily$DATE <- as.Date(sm_all_2020_2024_daily$DATE)


sm_extract <- merge(
  df_period["DATE"],
  sm_all_2020_2024_daily[, c("DATE", "sm_surface_wetness","sm_rootzone_wetness","sm_rootzone_0_100cm_mm","sm_surface_0_5cm_mm")],
  by = "DATE",
  all.x = TRUE
)

par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))
ylim_all <- range(c(df_period$S1, df_period$S2, df_period$S3,df_period$STot,sm_extract$sm_surface_0_5cm_mm, sm_extract$sm_rootzone_0_100cm_mm), na.rm = TRUE)

ylim_S1 <- range(df_period$S1, na.rm = TRUE)

plot(df_period$DATE, df_period$S1, type = "l", col = "blue",
     xlab = "Date",
     ylab = "Stock (mm)",
     main = paste("S1 et Surface moisture SMAP 0–5 cm", year_start, "à", year_end),
     ylim = ylim_S1)

par(new = TRUE)
ylim_SMAP <- range(sm_extract$sm_surface_0_5cm_mm, na.rm = TRUE)
plot(df_period$DATE, sm_extract$sm_surface_0_5cm_mm, type = "l",
     col = "black", lwd = 2,
     axes = FALSE, xlab = "", ylab = "",
     ylim = ylim_SMAP)

axis(side = 4)
mtext("Surface moisture SMAP 0-5 cm (mm)", side = 4, line = 3)

legend("topright",
       legend = c("S1 (mm)", "SMAP 0–5 cm (mm)"),
       col = c("blue", "black"),
       lty = 1, lwd = c(1, 2), bty = "n")



par(mfrow = c(1, 1), mar = c(4, 4, 3, 1))
ylim_all <- range(c(df_period$S1, df_period$S2, df_period$S3,df_period$STot,sm_extract$sm_surface_0_5cm_mm, sm_extract$sm_rootzone_0_100cm_mm), na.rm = TRUE)

ylim_STot <- range(df_period$STot, na.rm = TRUE)

plot(df_period$DATE, df_period$STot, type = "l", col = "blue",lwd = 4,
     xlab = "Date",
     ylab = "Stock (mm)",
     main = paste("Total Water et Soil moisture SMAP 0–100 cm in mm", year_start, "à", year_end),
     ylim = ylim_STot)

par(new = TRUE)
ylim_SMAP <- range(sm_extract$sm_rootzone_0_100cm_mm, na.rm = TRUE)
plot(df_period$DATE, sm_extract$sm_rootzone_0_100cm_mm, type = "l",
     col = "black", lwd = 4,
     axes = FALSE, xlab = "", ylab = "",
     ylim = ylim_SMAP)

axis(side = 4)
mtext("Soil moisture SMAP 0-100 cm (mm)", side = 4, line = 3)

legend("topright",
       legend = c("STot (mm)", "SMAP 0–100 cm (mm)"),
       col = c("blue", "black"),
       lty = 1, lwd = c(1, 2), bty = "n")


# # Lissage
# 
# # Définir les limites pour SMAP
# ylim_SMAP <- range(sm_extract$sm_rootzone_0_100cm_mm, na.rm = TRUE)
# 
# # Tracé SMAP sur le même graphique mais sans axes
# plot(df_period$DATE, sm_extract$sm_rootzone_0_100cm_mm, type = "l",
#      col = "black", lwd = 2,
#      axes = FALSE, xlab = "", ylab = "",
#      ylim = ylim_SMAP)

