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
# dir.data <- file.path(dir, "QAQC sensor data")  
# dir.csv <- file.path(dir, "CSVs")  
# dir.outputs <- file.path(dir, "Outputs")


# James File path
dir <- file.path("~/Library/CloudStorage/GoogleDrive-jcrimp@alaska.edu/Shared drives/Mariculture ReCon/Data/Sensor Data Management")
dir.data <- file.path(dir, "QAQC sensor data")  
dir.csv <- file.path(dir, "CSVs")  
dir.outputs <- file.path(dir, "Outputs")


# Set Global Constraints --------------------------------------------------

SITE_LEVELS <- c(
  "AOF1","KIS1","KOB1","BCF1","MIO1",
  "SSF1","ROK1","SBO1","SBR1"
)

REGION_LABELS <- c(
  kod = "Kodiak",
  pws = "Prince William Sound",
  kby = "Kachemak Bay"
)

region_values <- c(
  AOF1 = "kod",  KOB1 = "kod",  KIS1 = "kod",
  SSF1 = "kbay", MIO1 = "kbay", BCF1 = "kbay",
  ROK1 = "pws",  SBO1 = "pws",  SBR1 = "pws"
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

plot_dirs <- list(
  ExoPlots  = file.path(dir.outputs, "EXO_plots"),
  MeanTemp  = file.path(dir.outputs, "Temperature_plots"),
  MeanSal   = file.path(dir.outputs, "Salinity_plots"),
  MeanChlor = file.path(dir.outputs, "Chlorophyll_plots"),
  MeanTurb  = file.path(dir.outputs, "Turbidity_plots"),
  MeanCond  = file.path(dir.outputs, "Conductivity_plots"),
  PAR       = file.path(dir.outputs, "PAR_plots"),
  Oxygen    = file.path(dir.outputs, "Oxygen_plots"),
  DO        = file.path(dir.outputs, "DO_plots"),
  Hobo      = file.path(dir.outputs, "Hobo_plots")
)

for (p in plot_dirs) {
  if (!dir.exists(p)) dir.create(p, recursive = TRUE)
}


# Read in data ------------------------------------------------------------

# EXO
exo_dat <- read_csv(file.path(dir.csv, "EXO_I_clean.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  mutate(
    time_utc = as.POSIXct(time_utc, tz = "UTC"),
    date     = as.Date(date),
    site     = factor(toupper(site), levels = SITE_LEVELS),
    region   = tolower(region)
  )

# RBR
rbr_dat <- read_csv(file.path(dir.csv, "RBR_data_all_02NOV26.csv"), show_col_types = FALSE) |> 
  rename_with(tolower) %>%
  mutate(
    time_utc = as.POSIXct(time_utc, format = "%m/%d/%y %H:%M", tz = "UTC"),
    date     = as.Date(date, format = "%m/%d/%y"),
    site     = factor(toupper(site), levels = SITE_LEVELS)
  )

# PAR
par_dat <- read_csv(file.path(dir.csv, "par_clean.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  mutate(
    time_utc = as.POSIXct(time_utc, tz = "UTC"),
    date     = as.Date(date),
    site     = factor(toupper(site), levels = SITE_LEVELS)
  )

# TCM
tcm_dat <- read_csv(file.path(dir.csv, "tcm_clean.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  mutate(
    time_utc = as.POSIXct(time_utc, tz = "UTC"),
    date     = as.Date(date),
    hour     = floor_date(time_utc, "hour")
  )

# HOBO
hobo_dat <- read_csv(file.path(dir.data, "HOBO_06NOV26_SG.csv"), show_col_types = FALSE) %>%
  rename_with(tolower) %>%
  mutate(
    time_utc = parse_date_time(time_utc, orders = c("mdy HM", "mdy"), tz = "UTC"),
    date     = as.Date(time_utc),
    site     = factor(toupper(site), levels = SITE_LEVELS),
    region   = region_values[as.character(site)]
  ) %>%
  filter(!is.na(time_utc), !is.na(site))


# Summarize by date ---------------------------------

exo_date <- exo_dat |> group_by(date, site, region) %>%
  summarise(
    MeanTemp  = mean(temp_c, na.rm = TRUE),
    MeanSal   = mean(sal_psu, na.rm = TRUE),
    MeanTurb  = mean(turbidity_fnu, na.rm = TRUE),
    MeanChlor = mean(chlorophyll_rfu, na.rm = TRUE),
    MeanCond  = mean(`cond_us.cm`, na.rm = TRUE),
    MeanDOSat = mean(`odo_sat`, na.rm = TRUE),
    MeanDOMgL = mean(`odo_mg.l`, na.rm = TRUE),
    .groups = "drop"
  )

exo_date_region <- exo_dat |> group_by(date, region) %>%
  summarise(
    MeanTemp  = mean(temp_c, na.rm = TRUE),
    MeanSal   = mean(sal_psu, na.rm = TRUE),
    MeanTurb  = mean(turbidity_fnu, na.rm = TRUE),
    MeanChlor = mean(chlorophyll_rfu, na.rm = TRUE),
    MeanCond  = mean(`cond_us.cm`, na.rm = TRUE),
    MeanDOSat = mean(`odo_sat`, na.rm = TRUE),
    MeanDOMgL = mean(`odo_mg.l`, na.rm = TRUE),
    .groups = "drop"
  )

rbr_surface <- rbr_dat |> filter(depth_m <= -0.25 & depth_m > -.5) %>%
  group_by(date, site, region) %>%
  summarise(
    MeanDepth = mean(depth_m, na.rm = TRUE),
    MeanTemp  = mean(temp_c, na.rm = TRUE),
    MeanCond  = mean(cond_us.cm, na.rm = TRUE),
    MeanSal   = mean(sal_psu, na.rm = TRUE),
    .groups = "drop"
  )

rbr_3m <- rbr_dat |> filter(depth_m <= -3.5 & depth_m > -4.5) %>%
  group_by(date, site, region) %>%
  summarise(
    MeanDepth = mean(depth_m, na.rm = TRUE),
    MeanTemp  = mean(temp_c, na.rm = TRUE),
    MeanCond  = mean(cond_us.cm, na.rm = TRUE),
    MeanSal   = mean(sal_psu, na.rm = TRUE),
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


# Summarize salinity by week -------------------------------------------------------

# exo_sal_week <- exo_dat |> 
#   mutate(week = floor_date(date, unit = "week", week_start = 1)) %>%
#   group_by(week, site, region) %>%
#   summarise(
#     MeanSal = mean(sal_psu, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# hobo_sal_week <- hobo_dat |> 
#   mutate(week = floor_date(date, unit = "week", week_start = 1)) %>%
#   group_by(week, site, region) %>%
#   summarise(
#     MeanSal = mean(sal_psu, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# 
# # Summarize temperature by week -------------------------------------------
# 
# exo_temp_week <- exo_dat |> 
#   mutate(week = floor_date(date, unit = "week", week_start = 1)) %>%
#   group_by(week, site, region) %>%
#   summarise(
#     MeanTemp = mean(temp_c, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# hobo_temp_week <- hobo_dat |> 
#   mutate(week = floor_date(date, unit = "week", week_start = 1)) %>%
#   group_by(week, site, region) %>%
#   summarise(
#     MeanTemp = mean(temp_c, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# par_temp_week <- par_dat |> 
#   mutate(week = floor_date(date, unit = "week", week_start = 1)) %>%
#   group_by(week, site, region) %>%
#   summarise(
#     MeanPAR  = mean(par, na.rm = TRUE),
#     MeanTemp = mean(temp_c, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# tcm_temp_week <- tcm_dat |> 
#   mutate(week = floor_date(date, unit = "week", week_start = 1)) %>%
#   group_by(week, site, region) %>%
#   summarise(
#     MeanPAR  = mean(par, na.rm = TRUE),
#     MeanTemp = mean(temp_c, na.rm = TRUE),
#     .groups = "drop"
#   )


# ---- Plotting helper functions --------------------------------------

x_scale_monthly <- function(date_min = DATE_MIN) {
  scale_x_date(
    limits      = c(date_min, NA),
    date_labels = "%b %Y",
    date_breaks = "1 month",
    expand      = c(0.01, 0)
  )
}

x_scale_monthly_datetime <- function() {
  scale_x_datetime(
    date_labels = "%b %Y",
    date_breaks = "1 month",
    expand      = c(0.01, 0)
  )
}

base_theme <- function() {
  theme_bw() +
    theme(
      axis.text.x  = element_text(angle = 45, hjust = 1),
      axis.title.x = element_blank(),
      legend.title = element_blank(),
      legend.position  = "bottom",
      legend.direction = "horizontal"
    )
}

save_plot <- function(p, filename, out_dir,
                      width = 10, height = 4, dpi = 600) {
  ggsave(
    filename  = filename,
    plot      = p,
    path      = out_dir,
    width     = width,
    height    = height,
    units     = "in",
    dpi       = dpi,
    limitsize = TRUE
  )
}


# ---- Plot EXO Variables -----------------------------------

exo_date <- exo_date |> mutate(site_region = paste(region, site, sep = "."))

for (v in EXO_VARS) {
  
  p <- ggplot(exo_date, aes(
    x     = date,
    y     = .data[[v]],
    group = site_region,
    color = site_region
  )) +
    geom_line() +
    scale_color_manual(values = SITE_REGION_COLORS) +
    x_scale_monthly(DATE_MIN) +
    labs(y = v) +
    base_theme() +
    theme(legend.position = "none")
  
  save_plot(
    p        = p,
    filename = paste0(v, ".pdf"),
    out_dir  = plot_dirs$ExoPlots,
    width    = 12,
    height   = 6
  )
}


# Faceted

for (v in EXO_VARS) {
  
  p <- ggplot(exo_date, aes(
    x     = date,
    y     = .data[[v]],
    group = site,
    color = site
  )) +
    geom_line() +
    facet_wrap(~ region, ncol = 1,
               labeller = as_labeller(REGION_LABELS)) +
    x_scale_monthly(DATE_MIN) +
    labs(y = v) +
    base_theme() +
    theme(
      legend.position  = "none",
      strip.background = element_rect(fill = "white", color = "black"),
      strip.text       = element_text(color = "black")
    )
  
  save_plot(
    p        = p,
    filename = paste0(v, "_faceted", ".pdf"),
    out_dir  = plot_dirs$ExoPlots,
    width    = 12,
    height   = 6
  )
}


# By Region

for (v in EXO_VARS) {
  
  p <- ggplot(exo_date_region, aes(
    x     = date,
    y     = .data[[v]],
    group = region,
    color = region
  )) +
    geom_line() +
    x_scale_monthly(DATE_MIN) +
    labs(y = v) +
    base_theme() +
    theme(
      legend.position  = "none",
      strip.background = element_rect(fill = "white", color = "black"),
      strip.text       = element_text(color = "black")
    )
  
  save_plot(
    p        = p,
    filename = paste0(v, "_region", ".pdf"),
    out_dir  = plot_dirs$ExoPlots,
    width    = 12,
    height   = 6
  )
}


# ---- Plot: Daily Temperature by Site (EXO + RBR + HOBO + PAR) ----

sites <- sort(unique(exo_date$site))
gap_days <- 7

for (site_id in sites) {
  
  date_max_site <- max(
    c(
      exo_date$date[exo_date$site == site_id],
      rbr_surface$date[rbr_surface$site == site_id],
      rbr_3m$date[rbr_3m$site == site_id],
      hobo_day$date[hobo_day$site == site_id],
      par_date$date[par_date$site == site_id]
    ),
    na.rm = TRUE
  )
  
  exo_plot <- exo_date %>%
    filter(site == site_id, date >= DATE_MIN, date <= date_max_site) %>%
    arrange(date) %>%
    mutate(
      gap     = c(0, as.numeric(diff(date))),
      line_id = cumsum(gap > gap_days)
    )
  
  hobo_plot <- hobo_day %>%
    filter(site == site_id, date >= as.Date("2024-05-01"), date <= date_max_site) %>%
    arrange(date) %>%
    mutate(
      gap     = c(0, as.numeric(diff(date))),
      line_id = cumsum(gap > gap_days)
    )
  
  par_plot <- par_date %>%
    filter(site == site_id, date >= DATE_MIN, date <= date_max_site) %>%
    arrange(date) %>%
    mutate(
      gap     = c(0, as.numeric(diff(date))),
      line_id = cumsum(gap > gap_days)
    )
  
  p <- ggplot() +
    geom_line(
      data = exo_plot,
      aes(x = date, y = MeanTemp, group = line_id, color = "EXO (3 m)"),
      linewidth = 0.8
    ) +
    geom_point(
      data = rbr_surface %>% filter(site == site_id, date >= DATE_MIN, date <= date_max_site),
      aes(x = date, y = MeanTemp, color = "RBR (surface)"),
      size = 1.5
    ) +
    geom_point(
      data = rbr_3m %>% filter(site == site_id, date >= DATE_MIN, date <= date_max_site),
      aes(x = date, y = MeanTemp, color = "RBR (3 m)"),
      size = 1.5
    ) +
    geom_line(
      data = hobo_plot,
      aes(x = date, y = MeanTemp, group = line_id, color = "HOBO (0.75 m)"),
      linewidth = 0.8
    ) +
    # geom_line(
    #   data = par_plot,
    #   aes(x = date, y = MeanTemp, group = line_id, color = "miniPAR (3 m)"),
    #   linewidth = 0.8
    # ) +
    scale_color_manual(values = c(
      "EXO (3 m)"     = "#377EB8",
      "RBR (3 m)"     = "#377EB8",
      "HOBO (0.75 m)" = "#E41A1C",
      "RBR (surface)" = "#E41A1C",
      "miniPAR (3 m)" = "#984EA3"
    )) +
    scale_y_continuous(limits = c(0, 20), expand = c(0, 0)) +
    scale_x_date(date_labels = "%b %Y", date_breaks = "1 month", expand = c(0.01, 0)) +
    # coord_cartesian(xlim = c(DATE_MIN, date_max_site)) +
    facet_wrap(~ year(date), scales = "free_x", ncol = 1) +
    labs(
      title = paste("Daily Temperature Time Series –", site_id),
      y     = "Temperature (°C)"
    ) +
    base_theme()
  
  save_plot(
    p        = p,
    filename = paste0("Temperature_Time_Series_", site_id, ".pdf"),
    out_dir  = plot_dirs$MeanTemp,
    width    = 8,
    height   = 10
  )
}


# ---- Plot: Weekly Temperature by Site (EXO + HOBO + PAR) ----

# sites <- sort(unique(exo_temp_week$site))
# gap_weeks <- 2
# 
# for (site_id in sites) {
#   
#   date_max_site <- max(
#     c(
#       exo_temp_week$week[exo_temp_week$site == site_id],
#       hobo_temp_week$week[hobo_temp_week$site == site_id],
#       par_temp_week$week[par_temp_week$site == site_id]
#     ),
#     na.rm = TRUE
#   )
#   
#   exo_plot <- exo_temp_week %>%
#     filter(site == site_id, week >= DATE_MIN, week <= date_max_site) %>%
#     arrange(week) %>%
#     mutate(
#       gap     = c(0, as.numeric(diff(week))),
#       line_id = cumsum(gap > (7 * gap_weeks))
#     )
#   
#   hobo_plot <- hobo_temp_week %>%
#     filter(site == site_id, week >= as.Date("2024-05-01"), week <= date_max_site) %>%
#     arrange(week) %>%
#     mutate(
#       gap     = c(0, as.numeric(diff(week))),
#       line_id = cumsum(gap > (7 * gap_weeks))
#     )
#   
#   par_plot <- par_temp_week %>%
#     filter(site == site_id, week >= DATE_MIN, week <= date_max_site) %>%
#     arrange(week) %>%
#     mutate(
#       gap     = c(0, as.numeric(diff(week))),
#       line_id = cumsum(gap > (7 * gap_weeks))
#     )
#   
#   p <- ggplot() +
#     geom_line(
#       data = exo_plot,
#       aes(x = week, y = MeanTemp, group = line_id, color = "EXO"),
#       linewidth = 0.9
#     ) +
#     geom_line(
#       data = hobo_plot,
#       aes(x = week, y = MeanTemp, group = line_id, color = "HOBO"),
#       linewidth = 0.9
#     ) +
#     geom_line(
#       data = par_plot,
#       aes(x = week, y = MeanTemp, group = line_id),
#       color = "black",
#       linewidth = 0.8
#     ) +
#     scale_color_manual(values = c(
#       "EXO"  = "#377EB8",
#       "HOBO" = "#E41A1C"
#     )) +
#     scale_y_continuous(limits = c(0, 20), expand = c(0, 0)) +
#     scale_x_date(date_labels = "%b %Y", date_breaks = "1 month", expand = c(0.01, 0)) +
#     coord_cartesian(xlim = c(DATE_MIN, date_max_site)) +
#     labs(
#       title = paste("Weekly Temperature Time Series –", site_id),
#       y     = "Temperature (°C)"
#     ) +
#     base_theme() +
#     theme(legend.title = element_blank())
#   
#   save_plot(
#     p        = p,
#     filename = paste0("Temperature_Time_Series_WEEKLY_", site_id, ".pdf"),
#     out_dir  = plot_dirs$MeanTemp,
#     width    = 10,
#     height   = 6
#   )
# }


# ---- Plot: Hourly Temperature by Site (EXO + HOBO) ----

# exo_hourly  <- exo_dat %>% filter(!is.na(time_utc), !is.na(temp_c))
# hobo_hourly <- hobo_dat %>% filter(!is.na(time_utc), !is.na(temp_c))
# 
# sites <- sort(unique(c(as.character(exo_hourly$site), as.character(hobo_hourly$site))))
# sites <- sites[!is.na(sites) & sites != ""]
# gap_hours <- 24 * 7
# 
# for (site_id in sites) {
#   
#   exo_plot <- exo_hourly %>%
#     filter(site == site_id, date >= DATE_MIN) %>%
#     arrange(time_utc) %>%
#     mutate(
#       gap_h   = coalesce(as.numeric(difftime(time_utc, lag(time_utc), units = "hours")), 0),
#       line_id = cumsum(gap_h > gap_hours)
#     )
#   
#   hobo_plot <- hobo_hourly %>%
#     filter(site == site_id, as.Date(time_utc) >= as.Date("2024-05-01")) %>%
#     arrange(time_utc) %>%
#     mutate(
#       gap_h   = coalesce(as.numeric(difftime(time_utc, lag(time_utc), units = "hours")), 0),
#       line_id = cumsum(gap_h > gap_hours)
#     )
#   
#   p <- ggplot() +
#     geom_line(
#       data = exo_plot,
#       aes(x = time_utc, y = temp_c, group = line_id, color = "EXO"),
#       linewidth = 0.6
#     ) +
#     geom_line(
#       data = hobo_plot,
#       aes(x = time_utc, y = temp_c, group = line_id, color = "HOBO"),
#       linewidth = 0.6
#     ) +
#     scale_color_manual(values = c(
#       "EXO"  = "#377EB8",
#       "HOBO" = "#E41A1C"
#     )) +
#     scale_y_continuous(limits = c(0, 20), expand = c(0, 0)) +
#     x_scale_monthly_datetime() +
#     coord_cartesian(xlim = c(as.POSIXct(DATE_MIN, tz = "UTC"), NA)) +
#     labs(
#       title = paste("Hourly Temperature Time Series –", site_id),
#       y     = "Temperature (°C)"
#     ) +
#     base_theme() +
#     theme(legend.title = element_blank())
#   
#   save_plot(
#     p        = p,
#     filename = paste0("Temperature_Time_Series_HOURLY_", site_id, ".pdf"),
#     out_dir  = plot_dirs$MeanTemp,
#     width    = 10,
#     height   = 6
#   )
# }


# ---- Plot: Daily Salinity by Site (EXO + RBR + HOBO) ----

sites <- sort(unique(exo_date$site))
gap_days <- 7

for (site_id in sites) {
  
  exo_plot <- exo_date %>%
    filter(site == site_id, date >= DATE_MIN) %>%
    arrange(date) %>%
    mutate(
      gap     = c(0, as.numeric(diff(date))),
      line_id = cumsum(gap > gap_days)
    )
  
  hobo_plot <- hobo_day %>%
    filter(site == site_id, date >= as.Date("2024-05-01")) %>%
    arrange(date) %>%
    mutate(
      gap     = c(0, as.numeric(diff(date))),
      line_id = cumsum(gap > gap_days)
    )
  
  p <- ggplot() +
    geom_line(
      data = exo_plot,
      aes(x = date, y = MeanSal, group = line_id, color = "EXO (3 m)"),
      linewidth = 0.8
    ) +
    geom_point(
      data = rbr_surface %>% filter(site == site_id, date >= DATE_MIN),
      aes(x = date, y = MeanSal, color = "RBR (surface)"),
      size = 1.5
    ) +
    geom_point(
      data = rbr_3m %>% filter(site == site_id, date >= DATE_MIN),
      aes(x = date, y = MeanSal, color = "RBR (3 m)"),
      size = 1.5
    ) +
    geom_line(
      data = hobo_plot,
      aes(x = date, y = MeanSal, group = line_id, color = "HOBO (0.75 m)"),
      linewidth = 0.8
    ) +
    scale_color_manual(values = c(
      "EXO (3 m)"     = "#377EB8",
      "RBR (3 m)"     = "#377EB8",
      "HOBO (0.75 m)" = "#E41A1C",
      "RBR (surface)" = "#E41A1C"
    )) +
    scale_y_continuous(limits = c(10, 35), expand = c(0, 0)) +
    # scale_x_date(date_labels = "%b %Y", date_breaks = "1 month", expand = c(0.01, 0)) +
    # coord_cartesian(xlim = c(DATE_MIN, NA)) +
    facet_wrap(~ year(date), scales = "free_x", ncol = 1) +
    labs(
      title = paste("Daily Salinity Time Series –", site_id),
      y     = "Salinity"
    ) +
    base_theme() +
    theme(legend.title = element_blank())
  
  save_plot(
    p        = p,
    filename = paste0("Salinity_Time_Series_", site_id, ".pdf"),
    out_dir  = plot_dirs$MeanSal,
    width    = 8,
    height   = 10
  )
}


# ---- Plot: Weekly Salinity by Site (EXO + HOBO) ----

# sites <- sort(unique(exo_sal_week$site))
# gap_weeks <- 2
# 
# for (site_id in sites) {
#   
#   exo_plot <- exo_sal_week %>%
#     filter(site == site_id, week >= DATE_MIN) %>%
#     arrange(week) %>%
#     mutate(
#       gap     = c(0, as.numeric(diff(week))),
#       line_id = cumsum(gap > (7 * gap_weeks))
#     )
#   
#   hobo_plot <- hobo_sal_week %>%
#     filter(site == site_id, week >= as.Date("2024-05-01")) %>%
#     arrange(week) %>%
#     mutate(
#       gap     = c(0, as.numeric(diff(week))),
#       line_id = cumsum(gap > (7 * gap_weeks))
#     )
#   
#   p <- ggplot() +
#     geom_line(
#       data = exo_plot,
#       aes(x = week, y = MeanSal, group = line_id, color = "EXO"),
#       linewidth = 0.9
#     ) +
#     geom_line(
#       data = hobo_plot,
#       aes(x = week, y = MeanSal, group = line_id, color = "HOBO"),
#       linewidth = 0.9
#     ) +
#     scale_color_manual(values = c(
#       "EXO"  = "#377EB8",
#       "HOBO" = "#E41A1C"
#     )) +
#     scale_y_continuous(limits = c(10, 35), expand = c(0, 0)) +
#     scale_x_date(date_labels = "%b %Y", date_breaks = "1 month", expand = c(0.01, 0)) +
#     coord_cartesian(xlim = c(DATE_MIN, NA)) +
#     labs(
#       title = paste("Weekly Salinity Time Series –", site_id),
#       y     = "Salinity"
#     ) +
#     base_theme() +
#     theme(legend.title = element_blank())
#   
#   save_plot(
#     p        = p,
#     filename = paste0("Salinity_Time_Series_WEEKLY_", site_id, ".pdf"),
#     out_dir  = plot_dirs$MeanSal,
#     width    = 10,
#     height   = 6
#   )
# }
# 

# ---- Plot: Hourly Salinity by Site (EXO + HOBO) ----

# exo_hourly  <- exo_dat %>% filter(!is.na(time_utc), !is.na(sal_psu))
# hobo_hourly <- hobo_dat %>% filter(!is.na(time_utc), !is.na(sal_psu))
# 
# sites <- sort(unique(c(as.character(exo_hourly$site), as.character(hobo_hourly$site))))
# sites <- sites[!is.na(sites) & sites != ""]
# gap_hours <- 24 * 7
# 
# for (site_id in sites) {
#   
#   exo_plot <- exo_hourly %>%
#     filter(site == site_id, as.Date(time_utc) >= DATE_MIN) %>%
#     arrange(time_utc) %>%
#     mutate(
#       gap_h   = coalesce(as.numeric(difftime(time_utc, lag(time_utc), units = "hours")), 0),
#       line_id = cumsum(gap_h > gap_hours)
#     )
#   
#   hobo_plot <- hobo_hourly %>%
#     filter(site == site_id, as.Date(time_utc) >= as.Date("2024-05-01")) %>%
#     arrange(time_utc) %>%
#     mutate(
#       gap_h   = coalesce(as.numeric(difftime(time_utc, lag(time_utc), units = "hours")), 0),
#       line_id = cumsum(gap_h > gap_hours)
#     )
#   
#   p <- ggplot() +
#     geom_line(
#       data = exo_plot,
#       aes(x = time_utc, y = sal_psu, group = line_id, color = "EXO"),
#       linewidth = 0.6
#     ) +
#     geom_line(
#       data = hobo_plot,
#       aes(x = time_utc, y = sal_psu, group = line_id, color = "HOBO"),
#       linewidth = 0.6
#     ) +
#     scale_color_manual(values = c(
#       "EXO"  = "#377EB8",
#       "HOBO" = "#E41A1C"
#     )) +
#     scale_y_continuous(limits = c(10, 35), expand = c(0, 0)) +
#     x_scale_monthly_datetime() +
#     coord_cartesian(xlim = c(as.POSIXct(DATE_MIN, tz = "UTC"), NA)) +
#     labs(
#       title = paste("Hourly Salinity Time Series –", site_id),
#       y     = "Salinity"
#     ) +
#     base_theme() +
#     theme(legend.title = element_blank())
#   
#   save_plot(
#     p        = p,
#     filename = paste0("Salinity_Time_Series_HOURLY_", site_id, ".pdf"),
#     out_dir  = plot_dirs$MeanSal,
#     width    = 10,
#     height   = 6
#   )
# }


# ---- Plot: Daily Chlorophyll by Site (EXO) ----

sites <- sort(unique(exo_date$site))
gap_days <- 7

for (site_id in sites) {
  
  date_max_site <- max(exo_date$date[exo_date$site == site_id], na.rm = TRUE)
  
  exo_plot <- exo_date %>%
    filter(site == site_id, date >= DATE_MIN, date <= date_max_site) %>%
    arrange(date) %>%
    mutate(
      gap     = c(0, as.numeric(diff(date))),
      line_id = cumsum(gap > gap_days)
    )
  
  p <- ggplot() +
    geom_line(
      data = exo_plot,
      aes(x = date, y = MeanChlor, group = line_id),
      color = "#377EB8",
      linewidth = 0.8
    ) +
    scale_x_date(date_labels = "%b %Y", date_breaks = "1 month", expand = c(0.01, 0)) +
    coord_cartesian(xlim = c(DATE_MIN, date_max_site)) +
    labs(
      title = paste("Daily Chlorophyll Time Series –", site_id),
      y     = "Chlorophyll (RFU)"
    ) +
    base_theme()
  
  save_plot(
    p        = p,
    filename = paste0("Chlorophyll_Time_Series_", site_id, ".pdf"),
    out_dir  = plot_dirs$MeanChlor,
    width    = 10,
    height   = 6
  )
}


# ---- Plot: Daily Turbidity by Site (EXO) ----

sites <- sort(unique(exo_date$site))
gap_days <- 7

for (site_id in sites) {
  
  date_max_site <- max(exo_date$date[exo_date$site == site_id], na.rm = TRUE)
  
  exo_plot <- exo_date %>%
    filter(site == site_id, date >= DATE_MIN, date <= date_max_site) %>%
    arrange(date) %>%
    mutate(
      gap     = c(0, as.numeric(diff(date))),
      line_id = cumsum(gap > gap_days)
    )
  
  p <- ggplot() +
    geom_line(
      data = exo_plot,
      aes(x = date, y = MeanTurb, group = line_id),
      color = "#377EB8",
      linewidth = 0.8
    ) +
    scale_x_date(date_labels = "%b %Y", date_breaks = "1 month", expand = c(0.01, 0)) +
    coord_cartesian(xlim = c(DATE_MIN, date_max_site)) +
    labs(
      title = paste("Daily Turbidity Time Series –", site_id),
      y     = "Turbidity (FNU)"
    ) +
    base_theme()
  
  save_plot(
    p        = p,
    filename = paste0("Turbidity_Time_Series_", site_id, ".pdf"),
    out_dir  = plot_dirs$MeanTurb,
    width    = 10,
    height   = 6
  )
  
  
  # Current Data Analysis -------------
  
  # Percentage of time with current speed < 5 cm/s by site
  low_speed_summary <- tcm_dat |>
    group_by(site) |>
    summarise(
      total_obs       = sum(!is.na(speed_cm_s)),
      obs_below_5     = sum(speed_cm_s < 5, na.rm = TRUE),
      pct_time_below5 = mean(speed_cm_s < 5, na.rm = TRUE) * 100,
      .groups         = "drop"
    )
  
  print(low_speed_summary)
  
  # Bin directions into 15-degree sectors and speed into bins
  rose_data <- tcm_dat %>%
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
  
  tcm_apr_oct <-  tcm_dat |> filter(between(month(date), 4, 10))
  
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
}