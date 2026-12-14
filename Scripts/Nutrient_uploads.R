#Nutrient upload
#Updated 9/24/2026
#SG
#Required Packages
library(ggplot2)
library(DBI)
library(purrr)
library(readr)
library(gsw)
library(sf)
library(dplyr)
library(lubridate)
library(readxl)
library(tidyr)
library(cowplot)
library(stringr)
library(oce)
library(RSQLite)
library(ggplot2)
library(tibble)
library(tidyverse)

#Start at row 12, only read col 1 - 14
#Read ein csvs in 
#I:\Shared drives\Mariculture ReCon\Data\Kelp, oyster, nutrient, chl\Nutrients\Read into R

#Make sure all files are formatted correctly asnd do not have weird stuff (random words) at the bottom!! 

# Input data from shared drive --------------------------------------------


#Set file path- Sierra
dir.data <- file.path("I:/Shared drives/Mariculture ReCon/Data/Kelp, oyster, nutrient/Nutrients/Read into R")

files <- list.files(dir.data, pattern = "\\.csv$", full.names = TRUE)
files <- files[!grepl("R_Uploads_Template", basename(files))]
files <- files[!grepl("Questionable_dates", basename(files))]


data_upload <- files |>
  set_names(basename(files)) |>
  map(~ read_csv(
    .x,
    skip       = 11,
    col_names  = FALSE,
    col_select = 1:14,
    col_types  = cols(.default = "c")
  ) |>
    filter(if_any(everything(), ~ !is.na(.x)))  
  ) |>
  bind_rows(.id = "source_file")

#there are wonky dates in here, lets see if we can find where they are coming from

data_upload$DATE <- mdy(data_upload$X6)   # month-day-year
#what dates are there?
range(data_upload$DATE, na.rm = TRUE)

#Remove columns we dont need
data_all <- data_upload[, c(1, 5, 10:16)]

#Name columns 
#1: SITE
#3: NITRATE
#4: NITRITE
#5: PHOSPHATE
# SILICATE
#6: AMMONIUM
#7: NOX

data_all <- data_all |>
  rename(
    FILE = source_file,
    SITE      = X4,
    NITRATE   = X9,
    NITRITE   = X10,
    PHOSPHATE = X11,
    SILICATE  = X12,
    AMMONIUM  = X13,
    NOX  = X14
  )

#Correct SITE names that were entered wrong
data_all <- data_all |>
  mutate(SITE = recode(SITE,
                       "AOF"  = "AOF1",
                       "BCF1F1"  = "BCF1",
                       "ROK11" = "ROK1"
  ))


#Look for sampling events that have more than 3 replicates
many <- data_all |>
  filter(!is.na(DATE)) |>
  group_by(SITE, DATE) |>
  filter(n() > 3) |>
  ungroup() |>
  arrange(SITE, DATE)

many
#address these in the CSVs if needed-check dates against Survey123 data


#Export combined nutrient data w/o QAQC (if new files added)

# write.csv(data_all, file = "I:/Shared drives/Mariculture ReCon/Data/Kelp, oyster, nutrient, chl/Nutrients/Nutrient compiled/nutrient_compiled_noQAQC_24SEPT2026_SG.csv", row.names = FALSE)


# QAQC  -------------------------------------------------------------------
#MDL Limits from UAF
mdl <- c(NITRATE = 0.05, NITRITE = 0.02, PHOSPHATE = 0.02,
         SILICATE = 0.06, AMMONIUM = 0.31, NOX = 0.05)   

#QAQC based on field collected triplicates
#make columns for mean, SD, and N
#Make a new df to save stats to 
df1 <- data_all

vars <-c("NITRATE", "NITRITE", "PHOSPHATE", "SILICATE", "AMMONIUM", "NOX") 

df1 <- df1 |>
  mutate(across(all_of(vars), as.numeric))

#create long form where each nutrient has its own row
df_long <- df1 |>
  pivot_longer(all_of(vars), names_to = "NUTRIENT", values_to = "VALUE")
#remove file location column 
df_long <- df_long[, c(2:5)]

df_long_sum <- df_long |>
  group_by(SITE, DATE, NUTRIENT) |>
  summarise(
    n     = sum(!is.na(VALUE)),
    mean  = mean(VALUE, na.rm = TRUE),
    sd    = sd(VALUE, na.rm = TRUE),
    cv    = if_else(n >= 2 & mean > 0, sd / mean * 100, NA_real_),
    range = if_else(n >= 1, max(VALUE, na.rm = TRUE) - min(VALUE, na.rm = TRUE), NA_real_),
    .groups = "drop"
  )

#Basic summaries 
df_sum <- df1 |>
mutate(across(all_of(vars), as.numeric)) |>
group_by(SITE, DATE) |>
summarise(
 across(all_of(vars),
 list(mean = ~ mean(.x, na.rm = TRUE),
                sd   = ~ sd(.x, na.rm = TRUE),
                n    = ~ sum(!is.na(.x))),
          .names = "{.col}_{.fn}"),
    .groups = "drop"
   )

#Add stats back to sampling df
combined <- full_join(df1, df_sum, by = c("SITE", "DATE"))

#coefficient of variation:
cv_pct  <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 2 || mean(x) <= 0) return(NA_real_)
  sd(x) / mean(x) * 100
}
rng     <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_real_)
  max(x) - min(x)
}

#Summary stats for each sampling event w/cv and range
nut_summary <- df1 |>
  mutate(across(all_of(vars), as.numeric)) |>
  group_by(SITE, DATE) |>
  summarise(
    across(all_of(vars),
           list(mean  = ~ mean(.x, na.rm = TRUE),
                sd    = ~ sd(.x, na.rm = TRUE),
                cv    = ~ cv_pct(.x),
                range = ~ rng(.x),
                n     = ~ sum(!is.na(.x))),
           .names = "{.col}_{.fn}"),
    .groups = "drop"
  )


# Triplicate based QAQC ----------------------------------------------------


#Look to see if 1 of the 3 is odd one out
#This looks at each sampling event, calculates the mean for two of the triplicates and flags if the third sample is >20% of that mean. 
#This is adjusted for MDL so small value differences aren't enhanced. 
#This does not include sampling events with < 3 samples 

vars <- c("NITRATE", "NITRITE", "PHOSPHATE", "SILICATE", "AMMONIUM", "NOX")

ratio <- 3   # how many times the others' spread the deviation must exceed

rep_check <- df1 |>
  pivot_longer(all_of(vars), names_to = "NUTRIENT", values_to = "VALUE") |>
  filter(!is.na(VALUE)) |>
  group_by(SITE, DATE, NUTRIENT) |>
  mutate(n_rep = n()) |>
  filter(n_rep >= 3) |>
  mutate(
    MDL          = mdl[NUTRIENT],
    others_mean  = sapply(seq_along(VALUE), \(i) mean(VALUE[-i])),
    others_range = sapply(seq_along(VALUE), \(i) diff(range(VALUE[-i]))),
    dev          = abs(VALUE - others_mean),
    tol          = pmax(3 * MDL, 0.20 * others_mean),
    SUSPECT_REP  = dev > tol & dev > ratio * pmax(others_range, MDL)
  ) |>
  ungroup()

# Make sure nothing is silently lost
sum(is.na(rep_check$MDL))           # should be 0
sum(is.na(rep_check$SUSPECT_REP))   # should be 0
count(rep_check, n_rep)             # events with n_rep > 3 may be duplicates

suspects <- rep_check |> filter(SUSPECT_REP %in% TRUE)

#remove suspect samples from long df_long, recalculate mean and SD, and then view plots before and after removal per site by year 

#format suspects to match df_long
suspects1 <- suspects[, c(2:5)]

#remove suspects1 from df_long
qaqc_test <- anti_join(df_long, suspects1)

#rename
Nutrient_data <- qaqc_test

#Calculate mean and SD based on qaqc_test

df_qaqc_sum <- qaqc_test |>
  group_by(SITE, DATE, NUTRIENT) |>
  summarise(
    n     = sum(!is.na(VALUE)),
    mean  = mean(VALUE, na.rm = TRUE),
    sd    = sd(VALUE, na.rm = TRUE),
    cv    = if_else(n >= 2 & mean > 0, sd / mean * 100, NA_real_),
    range = if_else(n >= 1, max(VALUE, na.rm = TRUE) - min(VALUE, na.rm = TRUE), NA_real_),
    .groups = "drop"
  )

#Plot by site for QAQC values- one plot for each nutrient facetted


plot_nutrient <- function(data, nutrient, free_y = FALSE, ncol = 3) {
  
  d <- data |>
    filter(NUTRIENT == nutrient) |>
    mutate(lower = pmax(mean - sd, 0),   # keeps error bars from going below zero
           upper = mean + sd)
  
  ggplot(d, aes(x = DATE, y = mean)) +
    geom_errorbar(aes(ymin = lower, ymax = upper),
                  width = 0, color = "grey50", na.rm = TRUE) +
    geom_line(linewidth = 1.0, color = "#1f5fae", na.rm = TRUE) +
    geom_point(size = 1.5, color = "red") +
    facet_wrap(~ SITE, ncol = ncol, scales = if (free_y) "free_y" else "fixed") +
    labs(x = NULL,
         y = paste0(nutrient, " (mean ± SD)"),
         title = nutrient) +
    theme_bw(base_size = 12) +
    scale_x_date(date_breaks = "3 months",
                 date_labels = "%m/%Y") +
    theme(strip.background = element_rect(fill = "grey95"),
          axis.text.x = element_text(angle = 45, hjust = 1))
}

#Plots with outlier samples removed 
plot_nutrient(df_qaqc_sum, "NITRATE")
plot_nutrient(df_qaqc_sum, "PHOSPHATE")
plot_nutrient(df_qaqc_sum, "NITRITE") 
plot_nutrient(df_qaqc_sum, "SILICATE")
plot_nutrient(df_qaqc_sum, "AMMONIUM")
plot_nutrient(df_qaqc_sum, "NOX")

#Original data 
plot_nutrient(df_long_sum, "NITRATE")
plot_nutrient(df_long_sum, "PHOSPHATE")
plot_nutrient(df_long_sum, "NITRITE") 
plot_nutrient(df_long_sum, "SILICATE")
plot_nutrient(df_long_sum, "AMMONIUM")
plot_nutrient(df_long_sum, "NOX")

#Create a column identifying region
region_values <- c(
  AOF1 = "KOD",
  KOB1 = "KOD",
  KIS1 = "KOD",
  SSF1 = "KBY",
  MIO1 = "KBY",
  BCF1 = "KBY",
  ROK1 = "PWS",
  SBO1 = "PWS",
  SBR1 = "PWS"
)


# Export CSVs  ------------------------------------------------------------

#QAQC: Summary stats w/ outliers removed
write.csv(df_qaqc_sum, file = "I:/Shared drives/Mariculture ReCon/Data/Kelp, oyster, nutrient/Nutrients/Nutrient compiled/nutrient_stats_QAQC_08DEC2026_SG.csv", row.names = FALSE)

#QAQC:Individual samples with extreme outliers removed
write.csv(Nutrient_data, file = "I:/Shared drives/Mariculture ReCon/Data/Kelp, oyster, nutrient/Nutrients/Nutrient compiled/nutrient_data_QAQC_08DEC2026_SG.csv", row.names = FALSE)

#No QAQC: compiled data from lab
write.csv(df1, file = "I:/Shared drives/Mariculture ReCon/Data/Kelp, oyster, nutrient/Nutrients/Nutrient compiled/nutrient_data_noQAQC_08DEC2026_SG.csv", row.names = FALSE)

#No QAQC: compiled data from lab in long form (one nutrient per row)
write.csv(df_long, file = "I:/Shared drives/Mariculture ReCon/Data/Kelp, oyster, nutrient/Nutrients/Nutrient compiled/nutrient_data_long_noQAQC_08DEC2026_SG.csv", row.names = FALSE)



#Create a column identifying region
region_values <- c(
  AOF1 = "KOD",
  KOB1 = "KOD",
  KIS1 = "KOD",
  SSF1 = "KBY",
  MIO1 = "KBY",
  BCF1 = "KBY",
  ROK1 = "PWS",
  SBO1 = "PWS",
  SBR1 = "PWS"
)

df1$REGION <- region_values[df1$SITE]
#check that all looks right in the df


# Old code ----------------------------------------------------------------

#Based on min. detection limits (MDL)
# 
# qc_flags <- nut_summary |>
#   pivot_longer(-c(SITE, DATE),
#                names_to = c("NUTRIENT", ".value"),
#                names_pattern = "(.*)_(mean|sd|cv|range|n)") |>
#   mutate(
#     MDL  = mdl[NUTRIENT],
#     FLAG = case_when(
#       n < 3                      ~ "incomplete",
#       is.na(mean)                ~ "no data",
#       mean < 5 * MDL & range <= 2 * MDL ~ "pass",
#       mean < 5 * MDL & range <= 3 * MDL ~ "questionable",
#       mean < 5 * MDL             ~ "fail",
#       cv <= 10                   ~ "pass",
#       cv <= 20                   ~ "questionable",
#       TRUE                       ~ "fail"
#     )
#   )
# 
# #separate out events that meet QAQC or have 1 sample and events that need to be reviewed
# 
# qc_flags <- qc_flags |>
#   mutate(DEST = case_when(
#     n == 1 & !is.na(mean) ~ "pass",    # single values go to pass
#     FLAG == "pass"        ~ "pass",    # passed the replicate check
#     TRUE                  ~ "review"   # everything else, including n = 2 and flagged n = 3
#   ))
# 
# qc_pass   <- qc_flags |> filter(DEST == "pass")
# qc_review <- qc_flags |> filter(DEST == "review")
# 
# nrow(qc_flags) == nrow(qc_pass) + nrow(qc_review) 
# 
# #Look at events where SD was greater than mean
# large_sd <- qc_review |>
#   filter(sd > mean)
# 
# 
# #look at structure of variate
# str(df1)
# # #make DATE Datetime
# # df1$DATE <- mdy(df1$DATE)   # month-day-year
# 
# #Plot what these look like
# 
# plot_nutrient <- function(data, nutrient, date_col = "DATE",
#                           site_col = "SITE", region_col = "REGION",
#                           free_y = FALSE) {
#   
#   # Build column names from the nutrient prefix (e.g., "NITRATE" -> NITRATE_mean, NITRATE_sd)
#   mean_col <- paste0(nutrient, "_mean")
#   sd_col   <- paste0(nutrient, "_sd")
#   
#   # Check that everything exists
#   needed <- c(date_col, site_col, region_col, mean_col, sd_col)
#   missing_cols <- setdiff(needed, names(data))
#   if (length(missing_cols) > 0) {
#     stop("Missing column(s): ", paste(missing_cols, collapse = ", "))
#   }
#   
#   ggplot(data, aes(x = .data[[date_col]], y = .data[[mean_col]])) +
#     geom_errorbar(aes(ymin = .data[[mean_col]] - .data[[sd_col]],
#                       ymax = .data[[mean_col]] + .data[[sd_col]]),
#                   width = 0, colour = "grey40") +
#     geom_point(size = 2) +
#     geom_line(aes(group = 1), alpha = 0.4) +
#     scale_x_date(date_breaks = "3 months",
#                  date_labels = "%m/%d/%Y")+
#     facet_wrap(vars(.data[[region_col]], .data[[site_col]]), scales = if (free_y) "free_y" else "fixed")+
#     labs(x = "Date",
#          y = paste0(tools::toTitleCase(tolower(nutrient)), " (mean \u00b1 SD)"),
#          title = paste(tools::toTitleCase(tolower(nutrient)), "by site and region")) +
#     theme_bw() +
#     theme(strip.background = element_rect(fill = "grey90"),
#           axis.text.x = element_text(angle = 45, hjust = 1))
# }
# 
# plot_nutrient(df1, "NITRATE", free_y = TRUE)
# plot_nutrient(df1, "PHOSPHATE", free_y = TRUE)
# plot_nutrient(df1, "AMMONIUM", free_y = TRUE)
# plot_nutrient(df1, "SILICATE", free_y = TRUE)
# 
# #Export data for SBR1 1/2026  - 6/2026 
# 
# SBR1 <- df1 |>
#   filter (SITE == "SBR1")
# 
# #filter for Jan - Jun 2026 
# SBR12026 <- SBR1 |> filter(DATE >= "2026-01-01" & DATE <= "2026-06-30")
# 
# #Plot to look for outliers 
# #Looks good, only one ammonium value look sodd 
# 
# plot_nutrient(SBR12026, "NITRATE", free_y = TRUE)
# plot_nutrient(SBR12026, "PHOSPHATE", free_y = TRUE)
# plot_nutrient(SBR12026, "AMMONIUM", free_y = TRUE)
# plot_nutrient(SBR12026, "SILICATE", free_y = TRUE)
# 
# #Export SBR1 data triplicates 
# SBR1 <- data_all |>
#   filter (SITE == "SBR1")
# 
# #filter for Jan - Jun 2026 
# SBR12026 <- SBR1 |> filter(DATE >= "2026-01-01" & DATE <= "2026-06-30")
