# ============================================================
#  NORTEC ECO SENSOR DATA INGESTION & CLEANING PIPELINE
# ============================================================

# ---- 1. Load required packages -----------------------------
library(tidyverse) # Includes dplyr, stringr, purrr, ggplot2, readr, tibble
library(lubridate) # For year() and days()

# Define working directories
wd <- getwd()

# James drive path
dir <- file.path("~/Library/CloudStorage/GoogleDrive-jcrimp@alaska.edu/Shared drives/Mariculture ReCon/Data/Sensor Data Management")
dir.data <- file.path(dir, "Raw data from sensors/ECO")
dir.outputs <- file.path(dir, "Outputs")
dir.csv     <- file.path(dir, "CSVs")


# Get all CSV files 
# If a CSV file doesn't load correctly, open the file and "save.as" a CSV again
csv_files <- list.files(dir.data, pattern = "*.csv", full.names = TRUE, recursive = TRUE)

# Create an empty list
data_list <- list()

# Read and store each CSV
for (file in csv_files) {
  df <- read_csv(file, skip = 29, col_names = TRUE)
  df$path <- tools::file_path_sans_ext(basename(file))  # Add source info
  data_list[[file]] <- df
}

# Combine into one data frame
eco_dat <- bind_rows(data_list, .id = "file_path") %>%
  mutate(site_code = str_split_i(path, "_", 3))

#Get rid of columns we don't need
eco_dat <- eco_dat[,c(-1, -13)]

# Change Column labels
colnames(eco_dat) <- c("Time_UTC", 
                         "speed_cm_s",
                         "heading_deg", 
                         "Middle speed", 
                         "Middle direction", 
                         "Lower speed",
                         "Lower direction", 
                         "Temperature", 
                         "Depth",
                         "Tilt",
                         "InAir",
                         "site")

#Change current to cm/s

eco_dat <- eco_dat %>%
  mutate(across(c(2,4,5), ~ .x * 100))


eco_dat$Time_UTC <- mdy_hms(eco_dat$Time_UTC, tz = "UTC")
eco_dat$date <- as.Date(eco_dat$Time_UTC)


# QAQC --------------------------------------------------------------------

#Set Parameters

#Determine common date range across the entire dataset
date_range <- range(eco_dat$date, na.rm = TRUE)

# Create a raw diagnostic plotting function

plot_tcm_qc <- function(data,
                        vars = c("speed_cm_s", "heading_deg"),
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
        aes(x = date, y = .data[[v]])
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

date_range <- range(eco_dat$date, na.rm = TRUE)
plot_tcm_qc(eco_dat)
dev.off()

#We can see that heading data is all over the place and changes quite a bit from deployment to deployment
#Probably because of all the low current observations that have low accrual


# The first thing we want to do is discount directional data when current speed is 
# below 5 cm/s, as the meter's directional accuracy is unverified below this point
# To do this, we make headings when speead is < 5 into NAs

eco_dat <- eco_dat |>
  mutate(
    Heading_deg = if_else(Speed_cm_s < 5, NA_real_, Heading_deg)
  )

#We take another look and it is a lot better

date_range <- range(eco_dat$date, na.rm = TRUE)
plot_tcm_qc(eco_dat)
dev.off()

#We see spikes in speed data during deployment edges that need to be trimmed

# ---- 3. Trim deployment edges ------------------------------

# Set parameters
trim_thresh   <- 60
trim_window   <- 144

ends_flagged <- eco_dat %>%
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
date_range <- range(eco_dat$date, na.rm = TRUE)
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
date_range <- range(eco_dat$date, na.rm = TRUE)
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
date_range <- range(eco_dat$date, na.rm = TRUE)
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



# Current Data Analysis -------------

# Percentage of time with current speed < 5 cm/s by site
low_speed_summary <- eco_dat |>
  group_by(site) |>
  summarise(
    total_obs       = sum(!is.na(speed_cm_s)),
    obs_below_5     = sum(speed_cm_s < 5, na.rm = TRUE),
    pct_time_below5 = mean(speed_cm_s < 5, na.rm = TRUE) * 100
  )

print(low_speed_summary)

# Bin directions into 15-degree sectors and speed into bins
rose_data <- eco_dat %>%
  mutate(
    dir_bin = cut(
      (heading_deg + 7.5) %% 360,
      breaks = seq(0, 360, by = 15),
      labels = seq(0, 345, by = 15),
      include.lowest = TRUE
    ),
    speed_bin = cut(
      speed_cm_s,
      breaks = c(0, 5, 10, 20, 40, Inf),
      labels = c("0-5", "5-10", "10-20", "20-40", ">40")
    )
  ) %>%
  filter(!is.na(dir_bin), !is.na(speed_bin))

rose <- ggplot(rose_data, aes(x = dir_bin, fill = speed_bin)) +
  geom_bar(width = 0.95, color = "white", linewidth = 0.2) +
  coord_polar(start = -pi / 24) + # Centers North (0°) at the top
  facet_wrap(~ site, scales = "free_y") +
  scale_fill_viridis_d(option = "plasma", direction = -1, name = "Speed (cm/s)") +
  labs(
    title = "Current Roses by Site",
    x = NULL,
    y = "Observation Count"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )

rose

#Make the same plots but only during the primary growing season (Apr to Oct)

# 1. Bin directions and speeds, then calculate percentages per site

tcm_apr_oct <-  eco_dat |> filter(between(month(date), 4, 10))

rose_pct <- tcm_apr_oct %>%
  mutate(
    dir_bin = cut(
      (heading_deg + 15) %% 360,
      breaks = seq(0, 360, by = 30),
      labels = seq(0, 345, by = 30),
      include.lowest = TRUE
    ),
    speed_bin = cut(
      speed_cm_s,
      breaks = c(0, 5, 10, 20, 40, Inf),
      labels = c("0-5", "5-10", "10-20", "20-40", ">40"),
      include.lowest = TRUE
    )
  ) %>%
  filter(!is.na(dir_bin), !is.na(speed_bin)) %>%
  count(site, dir_bin, speed_bin) %>%
  group_by(site) %>%
  mutate(pct = (n / sum(n)) * 100) %>%
  ungroup()

# 2. Define ring intervals dynamically based on the tallest wedge across all sites
max_pct <- rose_pct %>%
  group_by(site, dir_bin) %>%
  summarise(total_pct = sum(pct), .groups = "drop") %>%
  pull(total_pct) %>%
  max()

ring_step   <- if (max_pct > 25) 10 else 5
ring_breaks <- seq(ring_step, ceiling(max_pct / ring_step) * ring_step, by = ring_step)

ring_labels <- data.frame(
  x     = factor("45", levels = levels(rose_pct$dir_bin)), # Places labels along NE spoke
  y     = ring_breaks,
  label = paste0(ring_breaks, "%")
)

# 3. Plot with concentric ring labels
ggplot(rose_pct, aes(x = dir_bin, y = pct, fill = speed_bin)) +
  geom_col(width = 0.95, color = "white", linewidth = 0.2) +
  geom_text(
    data = ring_labels,
    aes(x = x, y = y, label = label),
    inherit.aes = FALSE,
    size = 2.8,
    color = "grey30",
    fontface = "bold"
  ) +
  coord_polar(start = -pi / 24) +
  scale_y_continuous(breaks = ring_breaks) +
  facet_wrap(~ site) +
  scale_fill_viridis_d(option = "plasma", direction = -1, name = "Speed (cm/s)") +
  labs(
    title = "Current Roses by Site — % of Observations (April – October)",
    x = NULL,
    y = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_line(color = "grey80", linetype = "dashed")
  )




