
# Chargement des packages
library(readr)
library(lubridate)
library(dplyr)
library(ggplot2)
library(lubridate)
library(patchwork)


############################################################
# 1. Lecture des fichiers CSV
############################################################

# NASA POWER
df_power <-read_delim("D:/Recherche/PhDDureux/BilanHydrique/BilanHydriqueDureux/SolarRadiation_PowerNASA_Product.csv", delim = ";")

# ERA5-Land (horaire)
df_era <- read_delim("D:/Recherche/PhDDureux/BilanHydrique/BilanHydriqueDureux/ERA5_Land_daily_FowlersGap.csv", delim = ";")


############################################################
# 2. Pr?paration NASA POWER
############################################################


# Renommer la colonne si n?cessaire
names(df_power)[names(df_power) == "SW_DWN"] <- "Rs_POWER"

df_power <- df_power %>%
  mutate(
    Date = as.Date(DOY - 1, origin = paste0(YEAR, "-01-01")),
    Date = format(Date, "%d/%m/%Y")
  )

names(df_power)[names(df_power) == "Date"] <- "DATE"
names(df_power)

# [1] "YEAR"   "DOY"    "SW_DWN" "T2M"    "RH2M"   "WS2M"  
# SW_DWN :  CERES SYN1deg All Sky Surface Shortwave Downward Irradiance (MJ/m^2/day)  0.3- 5 um


############################################################
# 3. Pr?paration ERA5 (horaire ??? journalier)
############################################################

# La colonne de radiation ERA5 est en Joules/m2
names(df_era)[names(df_era) == "surface_solar_radiation_downwards"] <- "SSRD"

#df_era$DATE <- as.Date(df_era$date)
names(df_era)[names(df_era) == "date"] <- "DATE"
# Conversion J/m2 ??? MJ/m2
df_era$SSRD_MJ <- df_era$SSRD / 1e6
names(df_era)
# 
# # Agr?gation journali?re
# library(dplyr)
# 
# df_era_daily <- df_era %>%
#   group_by(DATE) %>%
#   summarise(Rs_ERA5 = sum(SSRD_MJ)) %>%
#   arrange(DATE)




############################################################
# 5. Plot superpos? des s?ries temporelles
############################################################





# --- ERA5 ---
df_era$DATE <- as.Date(df_era$DATE, format = "%d/%m/%Y")

plot(df_era$DATE, df_era$SSRD_MJ,
     type = "l",
     col = "red",
     ylim = c(0, 40),   # Limite Y fixée à 40
     xlab = "Date",
     ylab = "Rayonnement global (MJ/m²/jour)",
     main = "Rayonnement solaire : ERA5 vs NASA POWER")

# --- NASA POWER ---
df_power$DATE <- as.Date(df_power$DATE, format = "%d/%m/%Y")

lines(df_power$DATE, df_power$Rs_POWER, col = "blue")

# --- Légende ---
legend("topright",
       legend = c("ERA5 (SSRD)", "NASA POWER (SW_DWN)"),
       col = c("red", "blue"),
       lty = 1, bty = "n")
# 
# Article to be read 
# 
# # https://ieeexplore.ieee.org/document/10942006
# 10.1109/BTS-I2C63534.2024.10942006


# Path

write.csv(df_era,
          "D:/Recherche/PhDDureux/BilanHydrique/BilanHydriqueDureux/",
          row.names = FALSE)

write.csv(df_power,
          "D:/Recherche/PhDDureux/BilanHydrique/BilanHydriqueDureux/SolarRadiation_power.csv",
          row.names = FALSE)



