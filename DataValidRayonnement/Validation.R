
# DOY	Date (DD/MM/YY)	Rg Tour CMP22 (MJ/m²)	Rn Tour CNR4 (MJ/m²)	PARi_tot (PQS1) (µmol/m²/s)
# Rg Tour CMP22 = Rg_CMP22_MJ_m2
# Rn Tour CNR4 = Rn_CNR4_MJ_m2
# PARi_tot (PQS1) = PARi_PQS1_umol_m2_s

library(readxl)
library(dplyr)
library(lubridate)
library(stringi)
library(ggplot2)
library(patchwork)


file_Barbeau <- "D:/Recherche/PhDDureux/DataValidRayonnement/data_globalRadiation_Barbeau_2015_2019.xls"


sheets <- excel_sheets(file_Barbeau)


read_year <- function(sheet_name) {
  
  df <- read_excel(file_Barbeau, sheet = sheet_name)   # <-- CORRECTION ICI
  

  names(df) <- gsub("Date.*", "Date", names(df))
  

  df$Date <- ymd(df$Date)
  

  df$Year <- as.numeric(sheet_name)
  
  return(df)
}


list_df <- lapply(sheets, read_year)


df_RG_Barbeau <- bind_rows(list_df)
df_RG_Barbeau <- df_RG_Barbeau %>%
  arrange(Date) %>%
  filter(Date >= ymd("2015-01-01"),
         Date <= ymd("2019-12-31"))


print(head(df_RG_Barbeau))
print(str(df_RG_Barbeau))

# 
# -BEGIN HEADER-
#   NASA/POWER Source Native Resolution Daily Data 
# Dates (month/day/year): 01/01/2015 through 12/31/2019 in LST
# Location: latitude  48.4764   longitude 2.7801 
# elevation from MERRA-2: Average for 0.5 x 0.625 degree lat/lon region = 103.89 meters
# The value for missing source data that cannot be computed or is outside of the sources availability range: -999 
# parameter(s): 
#   ALLSKY_SFC_SW_DWN     CERES SYN1deg All Sky Surface Shortwave Downward Irradiance (MJ/m^2/day) 
# T2M                   MERRA-2 Temperature at 2 Meters (C) 
# RH2M                  MERRA-2 Relative Humidity at 2 Meters (%) 
# WS2M                  MERRA-2 Wind Speed at 2 Meters (m/s) 
# -END HEADER-



# Chemin du fichier NASA




df_nasa <- read_csv(
  "D:/Recherche/PhDDureux/DataValidRayonnement/Data_NASA_Daily_2015_2019.txt",
  show_col_types = FALSE
)
df_nasa <- df_nasa %>%
  mutate(
    YEAR = as.numeric(YEAR),
    DOY  = as.numeric(DOY),
    ALLSKY_SFC_SW_DWN = as.numeric(ALLSKY_SFC_SW_DWN),
    T2M  = as.numeric(T2M),
    RH2M = as.numeric(RH2M),
    WS2M = as.numeric(WS2M)
  )


print(head(df_nasa))
print(str(df_nasa))

library(readr)
library(dplyr)
library(lubridate)

# ---------------------------------------------------------
# 1. Lecture du fichier NASA (sans skip, header déjà supprimé)
# ---------------------------------------------------------

df_nasa <- read_csv(
  "D:/Recherche/PhDDureux/DataValidRayonnement/Data_NASA_Daily_2015_2019.txt",
  show_col_types = FALSE
)


df_nasa <- df_nasa %>%
  mutate(
    YEAR = as.numeric(YEAR),
    DOY  = as.numeric(DOY),
    ALLSKY_SFC_SW_DWN = as.numeric(ALLSKY_SFC_SW_DWN),
    T2M  = as.numeric(T2M),
    RH2M = as.numeric(RH2M),
    WS2M = as.numeric(WS2M)
  )


df_nasa <- df_nasa %>%
  mutate(
    Date = ymd(paste0(YEAR, "-01-01")) + (DOY - 1)
  )



print(head(df_nasa))
print(str(df_nasa))



df_nasa <- df_nasa %>%
  arrange(Date) %>%
  filter(Date >= ymd("2015-01-01"),
         Date <= ymd("2019-12-31"))



p1 <- ggplot(df_nasa, aes(x = Date, y = ALLSKY_SFC_SW_DWN)) +
  geom_line(color = "red", size = 0.6) +
  labs(title = "NASA POWER – Rayonnement global (ALLSKY_SFC_SW_DWN)",
       x = "",
       y = "MJ/m²/jour") +
  theme_bw(base_size = 13)



p2 <- ggplot(df_RG_Barbeau, aes(x = Date, y = Rg_CMP22_MJ_m2)) +
  geom_line(color = "darkgreen", size = 0.6) +
  labs(title = "Station Barbeau – Rayonnement global (Rg_CMP22_MJ_m2)",
       x = "Date",
       y = "MJ/m²/jour") +
  theme_bw(base_size = 13)


# ---------------------------------------------------------

p1 / p2


p_superpose <- ggplot() +
  geom_line(data = df_nasa,
            aes(x = Date, y = ALLSKY_SFC_SW_DWN, color = "NASA POWER"),
            size = 0.7) +
  geom_line(data = df_RG_Barbeau,
            aes(x = Date, y = Rg_CMP22_MJ_m2, color = "Barbeau CMP22"),
            size = 0.7) +
  labs(title = "Superposition des séries temporelles : NASA vs Barbeau",
       x = "Date",
       y = "Rayonnement global (MJ/m²/jour)",
       color = "") +
  scale_color_manual(values = c("NASA POWER" = "red",
                                "Barbeau CMP22" = "darkgreen")) +
  theme_bw(base_size = 13) +
  theme(legend.position = "top")

p_superpose

df_scatter <- df_nasa %>%
  select(Date, ALLSKY_SFC_SW_DWN) %>%
  inner_join(
    df_RG_Barbeau %>% select(Date, Rg_CMP22_MJ_m2),
    by = "Date"
  )

p_scatter <- ggplot(df_scatter, aes(x = ALLSKY_SFC_SW_DWN,
                                    y = Rg_CMP22_MJ_m2)) +
  geom_point(alpha = 0.5, color = "darkblue") +
  labs(title = "Scatterplot : NASA vs Barbeau",
       x = "NASA ALLSKY_SFC_SW_DWN (MJ/m²/jour)",
       y = "Barbeau Rg_CMP22_MJ_m2 (MJ/m²/jour)") +
  theme_bw(base_size = 13)

p_scatter




