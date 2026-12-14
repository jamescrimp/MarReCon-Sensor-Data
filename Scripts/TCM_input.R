
# TCM-1 Current Meter Input and QAQC
# Part 1: Import, attach spatial/deployment metadata, and export raw yearly CSVs
# Part 2: Filter low-speed headings, trim deployment edges, remove anomalies, and export QAQC data

library(tidyverse)


# 1. Setup & Directory Paths ----------------------------------------------

#James
dir_base    <- "~/Library/CloudStorage/GoogleDrive-jcrimp@alaska.edu/Shared drives/Mariculture ReCon/Data/Sensor Data Management"
dir.data    <- file.path(dir_base, "Raw data from sensors/TCM1")
dir.outputs <- file.path(dir_base, "Outputs")
dir.csv     <- file.path(dir_base, "CSVs")


# -Identify folders containing current data

# Recursively search for subfolders that end with "/Current" as opposed to temperature
# data from TCM-1s
current_dirs <- list.dirs(
  path        = dir.data,
  recursive   = TRUE,
  full.names = TRUE
) |>
  grep("/Current$", x = _, value = TRUE)



# List all current CSV files

# Find all CSV files contained within "Current" folders
current_files <- list.files(
  path        = current_dirs,
  pattern     = "\\.csv$",
  full.names  = TRUE,
  recursive   = TRUE
)


# Read and process each CSV

current_list <- list()

for (file in current_files) {
  
  # Read raw CSV
  df <- read_csv(file, show_col_types = FALSE)
  
  # Attach file-level metadata
  df <- df %>%
    mutate(
      source_file = basename(file),
      row_in_file = row_number(),
      
      # Extract 4-character site code from filename
      # Example: "_BCF1_" → "BCF1"
      site = str_extract(basename(file), "_([A-Za-z0-9]{4})_") |>
        str_remove_all("_")
    )
  
  current_list[[file]] <- df
}

# Combine all files into one data frame

current_data <- bind_rows(current_list)

# Identify folders containing temperature data

# Recursively search for subfolders that end with "/Temperature" as opposed to current
# data from TCM-1s
temp_dirs <- list.dirs(
  path        = dir.data,
  recursive   = TRUE,
  full.names = TRUE
) |>
  grep("/Temperature$", x = _, value = TRUE)


# List all temperature CSV files

# Find all CSV files contained within "Temperature" folders
temp_files <- list.files(
  path        = temp_dirs,
  pattern     = "\\.csv$",
  full.names  = TRUE,
  recursive   = TRUE
)


# Read and process each CSV

temp_list <- list()

for (file in temp_files) {
  
  # Read raw CSV
  df <- read_csv(file, show_col_types = FALSE)
  
  # Attach file-level metadata
  df <- df %>%
    mutate(
      source_file = basename(file),
      
      # Extract 4-character site code from filename
      # Example: "_BCF1_" → "BCF1"
      site = str_extract(basename(file), "_([A-Za-z0-9]{4})_") |>
        str_remove_all("_")
    )
  
  temp_list[[file]] <- df
}

# Combine all files into one data frame

temp_data <- bind_rows(temp_list)

# Merge current and temp data

tcm_data <- left_join(current_data, temp_data, by = c("site", "ISO 8601 Time"))




# Remove/rename columns for consistency

tcm_data <- tcm_data[,-c(7, 10)]

colnames(tcm_data) <- c(
  "Time_UTC",
  "Speed_cm_s",
  "Heading_deg",
  "Velocity_N_cm_s",
  "Velocity_E_cm_s",
  "source_file",
  "site",
  "Temp_C"
)

#Attach date column
tcm_data$date <- as.Date(tcm_data$Time_UTC)

# Attach latitude and longitude

# Coordinates correspond to fixed monitoring sites
latitude_values <- c(
  AOF1 = 57.65784, KOB1 = 57.53318, KIS1 = 57.76711,
  SSF1 = 59.46033, MIO1 = 59.57137, BCF1 = 59.46783,
  ROK1 = 60.56290, SBO1 = 60.65705, SBR1 = 60.63698
)

longitude_values <- c(
  AOF1 = -152.42018, KOB1 = -154.02696, KIS1 = -152.41043,
  SSF1 = -151.51878, MIO1 = -151.27263, BCF1 = -151.51840,
  ROK1 = -145.96046, SBO1 = -145.89151, SBR1 = -146.00447
)

tcm_data <- tcm_data %>%
  mutate(
    Latitude  = latitude_values[site],
    Longitude = longitude_values[site]
  )


# Attach region identifier

# Region codes used consistently across the project
region_values <- c(
  AOF1 = "kod",  KOB1 = "kod",  KIS1 = "kod",
  SSF1 = "kbay", MIO1 = "kbay", BCF1 = "kbay",
  ROK1 = "pws",  SBO1 = "pws",  SBR1 = "pws"
)

tcm_data <- tcm_data %>%
  mutate(region = region_values[site])

# Ensure all timestamps are parsed consistently in UTC

tcm_data <- tcm_data %>%
  mutate(Time_UTC = parse_date_time(
    Time_UTC,
    orders = c("ymd HMS", "ymd HM", "ymd"),
    tz = "UTC"
  ))

#I need to convert one deployment into 10 minute increments, as I accidentally did it in 1 minute

# Filter targeted 1-minute files down to 10-minute intervals

target_files <- c(
  "2307055_KBY_BCF1_06APR26_Current.csv",
  "2307055_KBY_BCF1_06APR26_Temperature.csv"
)

tcm_data <- tcm_data %>%
  filter(
    !(source_file %in% target_files) | 
      (minute(Time_UTC) %% 10 == 0 & second(Time_UTC) == 0)
  )

# Create raw CSV for 2023
write.csv(
  tcm_data %>% filter(year(as.Date(Time_UTC)) == 2023),
  file.path(dir.csv, "TCM_2023_RAW.csv"),
  row.names = FALSE
)

# Create raw CSV for 2024
write.csv(
  tcm_data %>% filter(year(as.Date(Time_UTC)) == 2024),
  file.path(dir.csv, "TCM_2024_RAW.csv"),
  row.names = FALSE
)

# Create raw CSV for 2025
write.csv(
  tcm_data %>% filter(year(as.Date(Time_UTC)) == 2025),
  file.path(dir.csv, "TCM_2025_RAW.csv"),
  row.names = FALSE
)


# QAQC --------------------------------------------------------------------

# #Set Parameters
# raw_output_dir <- file.path(dir.outputs, "tcm_data_plots")
# dir.create(raw_output_dir, showWarnings = FALSE, recursive = TRUE)
# 
# #Determine common date range across the entire dataset
# date_range <- range(tcm_data$date, na.rm = TRUE)

# Create a raw diagnostic plotting function

plot_tcm_qc <- function(data,
                        vars = c("Speed_cm_s", "Heading_deg", "Temp_C"),
                        prefix = "",
                        out_dir = NULL,
                        save_pdf = FALSE,
                        date_limits = range(data$date, na.rm = TRUE)) {
  
  y_labels <- c(
    Speed_cm_s  = "Speed (cm/s)",
    Heading_deg = "Heading (Degrees)",
    Temp_C      = "Temperature (°C)"
  )
  
  if (save_pdf && !is.null(out_dir)) {
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  }
  
  for (v in vars) {
    if (save_pdf && !is.null(out_dir)) {
      pdf(file.path(out_dir, paste0(prefix, v, ".pdf")), width = 12, height = 6)
    }
    
    for (s in sort(unique(data$site))) {
      p <- data |>
        filter(site == s) |>
        ggplot(aes(x = date, y = .data[[v]], color = source_file)) +
        geom_point(size = 0.6) +
        scale_x_date(
          limits            = date_limits,
          date_breaks       = "3 months",
          date_minor_breaks = "1 month",
          date_labels       = "%b %Y",
          expand            = c(0.02, 0.02)
        ) +
        labs(
          title = paste(v, "—", s),
          x     = "Date",
          y     = y_labels[[v]],
          color = "Deployment"
        ) +
        theme_minimal() +
        theme(
          axis.text.x     = element_text(angle = 45, hjust = 1),
          legend.position = "bottom"
        )
      
      if (v == "Heading_deg") {
        p <- p + scale_y_continuous(breaks = seq(0, 360, by = 20), expand = expansion(mult = c(0, 0.02)))
      }
      
      print(p)
    }
    
    if (save_pdf && !is.null(out_dir)) dev.off()
  }
}



# Start on QC -------------------------------------------------------------

#Make a raw diagnostic plot
plot_tcm_qc(tcm_data)
dev.off()

#We can see that heading data is all over the place and changes quite a bit from deployment to deployment
#Probably because of all the low current observations that have low accrual


# The first thing we want to do is discount directional data when current speed is 
# below 5 cm/s, as the meter's directional accuracy is unverified below this point
# To do this, we make headings when speead is < 5 into NAs

tcm_data <- tcm_data |>
  mutate(
    Heading_deg = if_else(Speed_cm_s < 5, NA_real_, Heading_deg)
  )

#We take another look and it is a lot better
plot_tcm_qc(tcm_data, vars = "Heading_deg")
dev.off()

#We see spikes in speed data during deployment edges that need to be trimmed

# ---- 3. Trim deployment edges ------------------------------

deploy_bounds <- tcm_data %>%
  drop_na(Time_UTC) %>%
  group_by(region, site, source_file) %>%
  summarise(
    deploy_start = as.Date(min(Time_UTC, na.rm = TRUE)),
    deploy_end   = as.Date(max(Time_UTC, na.rm = TRUE)),
    .groups      = "drop"
  )

DAYS_TRIM <- 2

ends_trimmed <- tcm_data %>%
  group_by(source_file) %>%
  filter(
    date >= min(date) + days(DAYS_TRIM),
    date <= max(date) - days(DAYS_TRIM)
  ) %>%
  ungroup()

#Now lets take another look
plot_tcm_qc(ends_trimmed)
dev.off()

#This cleans up some of the deployment edges, though a lot are still there
#for times when we started data reading on the sensors 
#a while before/after putting them in the water

# Manual data deletion ----------------------------------------------------


trim_rules <- tribble(
  ~file_name,                             ~trim_start_days, ~trim_end_days,
  "2307058_KBY_BCF1_17OCT23_Current.csv", 0,                4,
  "2306038_KBY_BCF1_03APR24_Current.csv", 0,                3,
  "2307054_KBY_BCF1_21SEP24_Current.csv", 0,                0,
  "2307059_KBY_BCF1_17MAR25_Current.csv", 0,                24,
  "2306038_KBY_BCF1_02JUN25_Current.csv", 3,                3,
  "2307055_KBY_BCF1_06APR26_Current.csv", 0,                0,
  "2307054_KBY_MIO1_30MAY25_Current.csv", 4,                2,
  "2307054_KBY_MIO1_06NOV25_Current.csv", 0,                1,
  "2306038_KBY_MIO1_30JUL26_Current.csv", 1,                2,
  "2307050_PWS_ROK1_24OCT24_Current.csv", 0,                2,
  "2307057_WS_SBO1_24OCT24_Current.csv",  0,                0,
  "2306039_KBY_SSF1_04APR26_Current.csv", 0,                1
)

manually_trimmed <- ends_trimmed %>%
  mutate(file_name = basename(source_file)) %>%
  left_join(trim_rules, by = "file_name") %>%
  group_by(source_file) %>%
  filter(
    Time_UTC >= min(Time_UTC, na.rm = TRUE) + ddays(coalesce(trim_start_days, 0)),
    Time_UTC <= max(Time_UTC, na.rm = TRUE) - ddays(coalesce(trim_end_days, 0))
  ) %>%
  ungroup() %>%
  select(-file_name, -trim_start_days, -trim_end_days)

#Now lets take another look
plot_tcm_qc(manually_trimmed)
dev.off()

#Lets do some manual data deletion for times when I know a deployment is funky


#SSF1

#There were a couple of days in April 2026 when Larry was rearranging his barge and moved the TCM from one side the to the other

tcm_clean <- manually_trimmed %>% 
  filter(!(site == "SSF1" & between(date, as.Date("2026-04-24"), as.Date("2026-04-30"))))


#MIO1 

tcm_clean <- tcm_clean %>%
  mutate(
    across(
      c(Heading_deg, Speed_cm_s),
      ~ if_else(
        site == "MIO1" & basename(source_file) == "2307054_KBY_MIO1_06NOV25_Current.csv",
        NA_real_,
        .x
      )
    )
  )

#Now lets take another look
plot_tcm_qc(tcm_clean)
dev.off()

#We're looking pretty good. There are still some outliers from who knows what
#that we will try to get rid of through SD flagging

# ---- 4. SD-based QC outlier flagging -----------------------

#Set parameters
sd_multiplier <- 3

sd_flagged <- tcm_clean %>%
  arrange(site, Time_UTC) %>%
  group_by(site) %>%
  mutate(
    sd_speed   = sd(.data[["Speed_cm_s"]], na.rm = TRUE),
    diff_prev  = abs(.data[["Speed_cm_s"]] - lag(.data[["Speed_cm_s"]])),
    qc_sd_flag = ifelse(
      !is.na(diff_prev) & diff_prev > sd_multiplier * sd_speed,
      "post_trim",
      "kept"
    )
  ) %>%
  ungroup() %>%
  select(-sd_speed, -diff_prev)

# Filter SD outliers (keep only "kept" rows)
sd_trimmed <- sd_flagged %>% filter(qc_sd_flag == "kept")

#Another look
plot_tcm_qc(sd_trimmed)
dev.off()


#Data looks good


# ---- Clean data export ----------------------------------

# Remove source_file column
tcm_clean <- sd_trimmed[,c(-6, -13)]

#Reorder columns

# Create CSV for 2023
write.csv(
  tcm_clean %>% filter(year(date) == 2023),
  file.path(dir.csv, "TCM_2023_QAQC.csv"),
  row.names = FALSE
)

# Create CSV for 2024
write.csv(
  tcm_clean %>% filter(year(date) == 2024),
  file.path(dir.csv, "TCM_2024_QAQC.csv"),
  row.names = FALSE
)

# Create CSV for 2025
write.csv(
  tcm_clean %>% filter(year(date) == 2025),
  file.path(dir.csv, "TCM_2025_QAQC.csv"),
  row.names = FALSE
)

# Export complete cleaned dataset
write_csv(tcm_clean, file.path(dir.csv, "tcm_clean.csv"))





