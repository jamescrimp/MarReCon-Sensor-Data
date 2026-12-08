
#  TCM-1 Current meter input and QAQC
#
#  Purpose:
#   - Locate and import all TCM CSVs
#   - Attach deployment metadata from filenames
#   - Add spatial (lat/lon) and regional context
#   - Export a single combined CSV for QC and analysis
#
#  Notes:
#   - Site codes are inferred from filenames
#   - Coordinates match EXO / PAR sensor locations



# Load required packages
library(readr)      # Fast and consistent CSV reading
library(dplyr)      # Data wrangling
library(stringr)    # Filename parsing via regex
library(lubridate)  # Date-time parsing
library(ggplot2)    # Plotting


# Define working directories
wd <- getwd()

# James drive path
dir <- file.path("~/Library/CloudStorage/GoogleDrive-jcrimp@alaska.edu/Shared drives/Mariculture ReCon/Data/Sensor Data Management")
dir.data <- file.path(dir, "Raw data from sensors/TCM1")
dir.outputs <- file.path(dir, "Outputs")
dir.csv     <- file.path(dir, "CSVs")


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

# Initialize list to hold per-file data frames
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

# Initialize list to hold per-file data frames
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


# # Merge current and temp data
# 
tcm_data <- left_join(current_data, temp_data, by = c("site", "ISO 8601 Time"))
# 
# 
# # Remove/rename columns for consistency
# 
tcm_data <- tcm_data[,-c(7, 10)]
# 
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

#Attache date column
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


# Convert timestamps to POSIXct

# Ensure all timestamps are parsed consistently in UTC
tcm_data <- tcm_data %>%
  mutate(Time_UTC = ymd_hms(Time_UTC, tz = "UTC"))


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

# Export combined dataset

# Write a single CSV for QC and analysis pipelines
write_csv(
  tcm_data,
  file.path(dir.csv, "TCM_data.csv")
)

# Create CSV for 2023
write.csv(
  tcm_data %>% filter(year(as.Date(Time_UTC)) == 2023),
  file.path(dir.csv, "TCM_2023_RAW.csv"),
  row.names = FALSE
)

# Create CSV for 2024
write.csv(
  tcm_data %>% filter(year(as.Date(Time_UTC)) == 2024),
  file.path(dir.csv, "TCM_2024_RAW.csv"),
  row.names = FALSE
)


# QAQC --------------------------------------------------------------------

#Set Parameters
raw_output_dir <- file.path(dir.outputs, "tcm_data_plots")
dir.create(raw_output_dir, showWarnings = FALSE, recursive = TRUE)

raw_vars   <- c("Speed_cm_s", "Heading_deg")
raw_prefix <- "Raw_"

#Determine common date range across the entire dataset
date_range <- range(tcm_data$date, na.rm = TRUE)

# Create a raw diagnostic plotting function

plot_tcm_qc <- function(data,
                        vars = c("Speed_cm_s", "Heading_deg"),
                        prefix = "",
                        out_dir = NULL,
                        save_pdf = FALSE,
                        date_limits = date_range) {
  
  if (save_pdf && !is.null(out_dir)) {
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  }
  
  for (v in vars) {
    if (save_pdf) {
      pdf(file.path(out_dir, paste0(prefix, v, ".pdf")), width = 12, height = 6)
    }
    
    for (s in sort(unique(data$site))) {
      p <- ggplot(
        data %>% filter(site == s),
        aes(x = date, y = .data[[v]], color = source_file)
      ) +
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
          y     = if (v == "Speed_cm_s") "Speed (cm/s)" else "Heading (Degrees)",
          color = "Deployment"
        ) +
        theme_minimal() +
        theme(
          axis.text.x     = element_text(angle = 45, hjust = 1),
          legend.position = "bottom"
        )
      
      # Apply variable-specific y-axis formatting
      if (v == "Heading_deg") {
        p <- p + scale_y_continuous(
          breaks = seq(0, 360, by = 20),
          expand = expansion(mult = c(0, 0.02))
        )
      # } else if (v == "Speed_cm_s") {
      #   p <- p + coord_cartesian(ylim = c(0, 120))
      }
      
      print(p)
    }
    
    if (save_pdf) {
      dev.off()
    }
  }
}



# Start on QC -------------------------------------------------------------

#Make a raw diagnostic plot

date_range <- range(tcm_data$date, na.rm = TRUE)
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

date_range <- range(tcm_data$date, na.rm = TRUE)
plot_tcm_qc(tcm_data)
dev.off()

#We see spikes in speed data during deployment edges that need to be trimmed

# ---- 3. Trim deployment edges ------------------------------

# Set parameters
trim_thresh   <- 60
trim_window   <- 144

ends_flagged <- tcm_data %>%
  group_by(source_file) %>%
  group_modify(~ {
    df <- .x
    
    # Identify observations below threshold
    good <- df[["Speed_cm_s"]] < trim_thresh
    r    <- rle(good)
    
    # Initialize flag
    df$qc_flag <- "pre_trim"
    
    # Find long enough runs of valid data
    long_runs <- which(r$values & r$lengths >= trim_window)
    
    # If no valid block is found, keep everything
    if (length(long_runs) == 0) {
      df$qc_flag <- "kept"
      return(df)
    }
    
    # Determine start/end indices of the valid block
    run_starts <- cumsum(c(1, head(r$lengths, -1)))
    start_idx  <- run_starts[long_runs[1]]
    end_idx    <- run_starts[max(long_runs)] + r$lengths[max(long_runs)] - 1
    
    # Apply flags
    df$qc_flag[start_idx:end_idx] <- "kept"
    df$qc_flag[end_idx:nrow(df)]  <- "post_trim"
    
    df
  }) %>%
  ungroup()

# Filter trimmed data (keep only "kept" rows)
ends_trimmed <- ends_flagged %>% filter(qc_flag == "kept")

#Now lets take another look
date_range <- range(tcm_data$date, na.rm = TRUE)
plot_tcm_qc(ends_trimmed)
dev.off()

#The deployment ends seem to be effectively trimmed off. We still see some outliers
#and potentially messed up readings, however

# Manual data deletion ----------------------------------------------------

#Lets do some manual data deletion for times when I know a deployment is funky

#BCF1
#One sensor was given to Sean in deployment mode but it was several months before
#he got it deployed on his farm

tcm_clean <- ends_trimmed |> 
  filter(!(source_file == "2306038_KBY_BCF1_06NOV25_Current.csv" & date < as.Date("2026-02-13")))

#This same sensor remained on for a while after the deployment out of the water
#before it was read inmso we have to manually delete that data

tcm_clean <- tcm_clean %>% 
  filter(!(source_file == "2306038_KBY_BCF1_06NOV25_Current.csv" & date > as.Date("2026-04-08")))



#SSF1

#There were a couple of days in April 2026 when Larry was rearranging his barge and moved the TCM from one side the to the other

tcm_clean <- tcm_clean %>% 
  filter(!(site == "SSF1" & between(date, as.Date("2026-04-24"), as.Date("2026-04-30"))))

#Now lets take another look
date_range <- range(tcm_data$date, na.rm = TRUE)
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
date_range <- range(tcm_data$date, na.rm = TRUE)
plot_tcm_qc(sd_trimmed)
dev.off()


#Data looks good


# ---- Clean data export ----------------------------------

# Remove helper QC columns before export
tcm_clean <- sd_trimmed[, c(-1, -10, -11, -13, -14)]

# Create CSV for 2023
write.csv(
  tcm_clean %>% filter(year(date) == 2023),
  file.path(dir.csv, "TCM_2023_QAQC.csv"),
  row.names = FALSE
)

# Export complete cleaned dataset
write_csv(tcm_clean, file.path(dir.csv, "tcm_clean.csv"))





