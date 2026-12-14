# ============================================================
#  PAR SENSOR DATA INGESTION & CLEANING PIPELINE
# ============================================================

# ---- 1. Load required packages -----------------------------
library(tidyverse) # Includes dplyr, stringr, purrr, ggplot2, readr, tibble
library(lubridate) # For year() and days()

# ---- 2. Define working directories -------------------------
dir      <- file.path("~/Library/CloudStorage/GoogleDrive-jcrimp@alaska.edu/Shared drives/Mariculture ReCon/Data/Sensor Data Management")
dir.data <- file.path(dir, "Raw data from sensors/PAR")
dir.csv  <- file.path(dir, "CSVs")

dir.create(dir.csv, showWarnings = FALSE, recursive = TRUE)

# ---- 3. Reusable QC visualization function -----------------
plot_qc_stage <- function(df,
                          stage_label,
                          bounds_df = deploy_bounds,
                          variables = vars) {
  
  regions <- sort(unique(na.omit(df$region)))
  
  for (var in variables) {
    outlier_col  <- paste0("outlier_", var)
    has_outliers <- outlier_col %in% names(df)
    
    for (reg in regions) {
      reg_df     <- df %>% filter(region == reg)
      reg_bounds <- bounds_df %>% filter(region == reg)
      
      if (has_outliers) {
        p <- ggplot(reg_df, aes(x = Date, y = .data[[var]], color = factor(.data[[outlier_col]]))) +
          geom_point(alpha = 0.7, size = 1) +
          scale_color_manual(
            values = c("0" = "blue", "1" = "red"),
            labels = c("0" = "Normal", "1" = "Outlier"),
            name   = "Outlier"
          )
      } else {
        p <- ggplot(reg_df, aes(x = Date, y = .data[[var]])) +
          geom_point(color = "blue", alpha = 0.6, size = 1)
      }
      
      p <- p +
        geom_vline(data = reg_bounds, aes(xintercept = deploy_start), color = "darkgreen", linetype = "dashed", alpha = 0.7) +
        geom_vline(data = reg_bounds, aes(xintercept = deploy_end), color = "red", linetype = "dashed", alpha = 0.7) +
        facet_wrap(~ Site, ncol = 1, scales = "free_y") +
        scale_x_date(
          date_breaks = "2 months",
          date_labels = "%b %Y"
        ) +
        labs(
          title = paste(toupper(reg), "-", var, "[", stage_label, "]"),
          x     = "Date",
          y     = var
        ) +
        theme_minimal()
      
      print(p)
    }
  }
  
  invisible(df)
}

# ---- 4. Import & combine raw PAR files ---------------------
par_files <- list.files(
  path       = dir.data,
  pattern    = "\\.TXT$",
  full.names = TRUE,
  recursive  = TRUE
)

par_data <- map_dfr(par_files, ~ {
  read.csv(.x, skip = 9, header = FALSE) %>%
    mutate(Filepath = tools::file_path_sans_ext(basename(.x)))
})

# ---- 5. Clean columns & attach site metadata ---------------
par_data <- par_data[, -c(1, 2)]

colnames(par_data) <- c(
  "Time_UTC", "Battery_V", "Temp_C", "PAR",
  "Accel_X", "Accel_Y", "Accel_Z", "Filepath"
)

lat_vals <- c(
  AOF1 = 57.65784, KOB1 = 57.53318, KIS1 = 57.76711,
  SSF1 = 59.46033, MIO1 = 59.57137, BCF1 = 59.46783,
  ROK1 = 60.56290, SBO1 = 60.65705, SBR1 = 60.63698
)

lon_vals <- c(
  AOF1 = -152.42018, KOB1 = -154.02696, KIS1 = -152.41043,
  SSF1 = -151.51878, MIO1 = -151.27263, BCF1 = -151.51840,
  ROK1 = -145.96046, SBO1 = -145.89151, SBR1 = -146.00447
)

region_vals <- c(
  AOF1 = "kod", KOB1 = "kod", KIS1 = "kod",
  SSF1 = "kby", MIO1 = "kby", BCF1 = "kby",
  ROK1 = "pws", SBO1 = "pws", SBR1 = "pws"
)

par_data <- par_data %>%
  mutate(
    Site      = str_extract(Filepath, "[A-Z]+\\d+(?=_)"),
    Latitude  = lat_vals[Site],
    Longitude = lon_vals[Site],
    region    = region_vals[Site],
    Time_UTC  = as.POSIXct(Time_UTC, format = "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    Date      = as.Date(Time_UTC),
    Year      = year(Date)
  )

# ---- 6. Export raw combined datasets -----------------------
write.csv(par_data, file.path(dir.csv, "PAR_data.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(filter(par_data, Year == 2023), file.path(dir.csv, "PAR_2023_RAW.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(filter(par_data, Year == 2024), file.path(dir.csv, "PAR_2024_RAW.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 7. Initial QC (NAs & sensor bounds) -------------------
vars      <- c("Temp_C", "PAR")
PAR_MAX   <- 3000
PAR_MIN   <- 0
DAYS_TRIM <- 8
SD_MULT   <- 4

raw_rows <- nrow(par_data)

deploy_bounds <- par_data %>%
  drop_na(Time_UTC) %>%
  group_by(region, Site, Filepath) %>%
  summarise(
    deploy_start = as.Date(min(Time_UTC, na.rm = TRUE)),
    deploy_end   = as.Date(max(Time_UTC, na.rm = TRUE)),
    .groups      = "drop"
  )

# VIEW 1: Before any QC
plot_qc_stage(par_data %>% drop_na(Time_UTC), stage_label = "01_before_qc")
dev.off()

par_qc <- par_data %>%
  drop_na(Time_UTC)
na_removed_rows <- nrow(par_qc)

par_qc <- par_qc %>%
  filter(PAR >= PAR_MIN, PAR <= PAR_MAX)
bounds_rows <- nrow(par_qc)

# VIEW 2: After NA & sensor bounds QC
plot_qc_stage(par_qc, stage_label = "02_after_bounds_qc")
dev.off()

# ---- 8. Trim deployment edges ------------------------------
par_trimmed <- par_qc %>%
  group_by(Filepath) %>%
  filter(
    Date >= min(Date) + days(DAYS_TRIM),
    Date <= max(Date) - days(DAYS_TRIM)
  ) %>%
  ungroup()

# VIEW 3: After deployment edge trimming
plot_qc_stage(par_trimmed, stage_label = "03_after_trim")
dev.off()

# ---- 9. Flag SD-based outliers -----------------------------
par_flagged <- par_trimmed %>%
  arrange(Site, Year, Time_UTC) %>%
  group_by(Site, Year) %>%
  mutate(
    across(
      all_of(vars),
      ~ {
        s <- sd(.x, na.rm = TRUE)
        diff_prev <- abs(.x - lag(.x))
        if_else(!is.na(diff_prev) & !is.na(s) & diff_prev > (SD_MULT * s), 1L, 0L)
      },
      .names = "outlier_{.col}"
    )
  ) %>%
  ungroup()

# VIEW 4: After SD outlier flagging
plot_qc_stage(par_flagged, stage_label = "04_after_sd_flag")
dev.off()

# ---- 10. Remove SD outliers (Temp_C only) ------------------
par_sd_clean <- par_flagged %>%
  filter(outlier_Temp_C == 0)

# VIEW 5: After removing Temp_C SD outliers
plot_qc_stage(par_sd_clean, stage_label = "05_after_sd_removal")
dev.off()

# ---- 11. Build QC summary & export final CSVs --------------
qc_summary <- tibble(
  step = c("raw", "remove_NA", "sensor_bounds", "deployment_trim", "outlier_flagging", "temp_outliers_removed"),
  rows_remaining = c(raw_rows, na_removed_rows, bounds_rows, nrow(par_trimmed), nrow(par_flagged), nrow(par_sd_clean))
)

print(qc_summary)

par_clean <- par_flagged %>%
  select(-starts_with("outlier_"))

write.csv(par_clean, file.path(dir.csv, "par_clean.csv"), row.names = FALSE)
write.csv(filter(par_clean, Year == 2023), file.path(dir.csv, "PAR_2023_QAQC.csv"), row.names = FALSE)
write.csv(filter(par_clean, Year == 2024), file.path(dir.csv, "PAR_2024_QAQC.csv"), row.names = FALSE)
write.csv(qc_summary, file.path(dir.csv, "par_QC_summary.csv"), row.names = FALSE)