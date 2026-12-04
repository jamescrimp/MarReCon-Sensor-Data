# COMBINED ANALYSIS AND VISUALIZATION FROM MULTIPLE SENSORS

# ---- Load required packages --------------------------------
library(dplyr)
library(readr)
library(lubridate)
library(stringr)
library(ggplot2)
library(cowplot)
library(patchwork)


# Set File Paths ----------------------------------------------------------

# # Sierra File Path
# dir <- file.path(
#   "I:\\Shared drives\\Mariculture ReCon\\Data\\Sensor Data Management")
# dir.data <- file.path(dir.data, "QAQC sensor data")  
# dir.csv <- file.path(dir.data, "CSVs")  
# dir.outputs <- file.path(dir.data, "Outputs")


# James File path
dir <- file.path("~/Library/CloudStorage/GoogleDrive-jcrimp@alaska.edu/Shared drives/Mariculture ReCon/Data/Sensor Data Management")
dir.data <- file.path(dir, "QAQC sensor data")  
dir.csv <- file.path(dir, "CSVs")  
dir.outputs <- file.path(dir, "Outputs")


# Set Global Constratins --------------------------------------------------

SITE_LEVELS <- c(
  "AOF1","KIS1","KOB1","BCF1","MIO1",
  "SSF1","ROK1","SBO1","SBR1"
)

REGION_LABELS <- c(
  kod = "Kodiak",
  pws = "Prince William Sound",
  kby = "Kachemak Bay"
)

SITE_REGION_COLORS <- c(
  "kod.AOF1" = "#377EB8", "kod.KIS1" = "#6BAED6", "kod.KOB1" = "#9ECAE1",
  "pws.ROK1" = "#4DAF4A", "pws.SBO1" = "#74C476", "pws.SBR1" = "#A1D99B",
  "kby.SSF1" = "#E41A1C", "kby.BCF1" = "#D95F02", "kby.MIO1" = "#FC9272"
)

REGION_COLORS <- c(
  kod = "#377EB8",
  pws = "#4DAF4A",
  kby = "#E41A1C"
)

DATE_MIN <- as.Date("2024-01-01")

EXO_VARS <- c(
  "MeanTemp",
  "MeanSal",
  "MeanChlor",
  "MeanTurb",
  "MeanCond",
  "MeanDOSat",
  "MeanDOMgL"
)


# Create Directories for Outputs ------------------------------------------

MeanTemp  = file.path(dir.outputs, "Temperature_plots")
MeanSal   = file.path(dir.outputs, "Salinity_plots")
MeanChlor = file.path(dir.outputs, "Chlorophyll_plots")
MeanTurb  = file.path(dir.outputs, "Turbidity_plots")
MeanCond  = file.path(dir.outputs, "Conductivity_plots")
PAR       = file.path(dir.outputs, "PAR_plots")
Oxygen    = file.path(dir.outputs, "Oxygen_plots")
DO        = file.path(dir.outputs, "DO_plots")
Hobo      = file.path(dir.outputs, "Hobo_plots")


# Read in data ------------------------------------------------------------

#EXO
exo_dat <- read_csv(file.path(dir.csv, "EXO_I_clean.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  mutate(
    date   = as.Date(date),
    site   = factor(toupper(site), levels = SITE_LEVELS),
    region = tolower(region)
  )

#RBR
rbr_csv <- read_csv(file.path(dir.csv, "RBR_data_clean.csv"), show_col_types = FALSE)
rbr_xlsx <- read_csv(file.path(dir.csv, "xlsx.RBR_data_clean.csv"))

rbr_dat <- bind_rows(rbr_csv, rbr_xlsx) %>%
  rename_with(tolower) %>%
  mutate(
    date = as.Date(date),
    time = as.POSIXct(time, tz = "UTC"),
    site = factor(site, levels = SITE_LEVELS)
  )

#PAR

par_dat <- read_csv(file.path(dir.csv, "par_clean.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  mutate(
    date = as.Date(date),
    time = as.POSIXct(time_utc),
    site = factor(site, levels = SITE_LEVELS)
  )

#TCM

tcm_dat <-  read_csv(file.path(dir.csv, "tcm_clean.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  mutate(
    time = as.POSIXct(time_utc),
    date = as.Date(date),
    hour = floor_date(time, "hour")
  )

#HOBO

hobo_dat <- read_csv(file.path(dir.csv, "hobo_data_final.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  na.omit() %>%
  mutate(
    time = as.POSIXct(datetime),
    date = as.Date(date)
  )


# Summarize by date ---------------------------------

exo_date <- exo_dat |> group_by(date, site, region) %>%
  summarise(
    MeanTemp  = mean(temp_c, na.rm = TRUE),
    MeanSal   = mean(sal_psu, na.rm = TRUE),
    MeanTurb  = mean(turbidity_fnu, na.rm = TRUE),
    MeanChlor = mean(chlorophyll_rfu, na.rm = TRUE),
    MeanCond  = mean(`cond_us.cm`, na.rm = TRUE),
    MeanDOSat    = mean(`odo_sat`, na.rm = TRUE),
    MeanDOMgL    = mean(`odo_mg.l`, na.rm = TRUE),
    .groups = "drop"
  )

exo_date_region <- exo_dat |> group_by(date, region) %>%
  summarise(
    MeanTemp  = mean(temp_c, na.rm = TRUE),
    MeanSal   = mean(sal_psu, na.rm = TRUE),
    MeanTurb  = mean(turbidity_fnu, na.rm = TRUE),
    MeanChlor = mean(chlorophyll_rfu, na.rm = TRUE),
    MeanCond  = mean(`cond_us.cm`, na.rm = TRUE),
    MeanDOSat    = mean(`odo_sat`, na.rm = TRUE),
    MeanDOMgL    = mean(`odo_mg.l`, na.rm = TRUE),
    .groups = "drop"
  )

rbr_surface <- rbr_dat |> filter(pressure >= 0 & pressure < 0.5) %>%
  group_by(date, site, region) %>%
  summarise(
    MeanPressure = mean(pressure, na.rm = TRUE),
    MeanTemp     = mean(temperature, na.rm = TRUE),
    MeanCond     = mean(conductivity, na.rm = TRUE),
    MeanSal      = mean(salinity, na.rm = TRUE),
    .groups = "drop"
  )

rbr_3m <- rbr_dat |> filter(pressure >= 3.5 & pressure < 4.5) %>%
  group_by(date, site, region) %>%
  summarise(
    MeanPressure = mean(pressure, na.rm = TRUE),
    MeanTemp     = mean(temperature, na.rm = TRUE),
    MeanCond     = mean(conductivity, na.rm = TRUE),
    MeanSal      = mean(salinity, na.rm = TRUE),
    .groups = "drop"
  )

par_date <- par_dat |> group_by(date, site, region) %>%
  summarise(
    MeanPAR  = mean(par, na.rm = TRUE),
    MeanTemp = mean(temp_c, na.rm = TRUE),
    .groups = "drop"
  )

tcm_hour <- tcm_dat |> group_by(date, site, region, hour) %>%
  summarise(
    HourlySpeed = mean(speed_cm_s, na.rm = TRUE),
    MeanHead    = mean(heading_deg, na.rm = TRUE),
    .groups = "drop"
  )

hobo_day <- hobo_dat |> group_by(date, site, region) %>%
  summarise(
    MeanTemp = mean(temp_c, na.rm = TRUE),
    MeanSal  = mean(sal_psu, na.rm = TRUE),
    MeanCond = mean(`cond_us.cm`, na.rm = TRUE),
    .groups = "drop"
  )


# Summarize by week -------------------------------------------------------


