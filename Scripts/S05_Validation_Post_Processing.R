# ################################################################################
# Title: BirdNET post-validation processing for custom Shiny app
# BirdNet R workflow, Script 6.1
# Author: Will Harrod
# Date Created: 2026-11-16
################################################################################

################################################################################
# 1) Prep ######################################################################
################################################################################

# 1.1) Add packages and data ---------------------------------------------------

# Clear environments
rm(list = ls())

# Install packages 
# install.packages("tidyverse", "fs")

# Load Packages
library(tidyverse)
library(fs)
library(seewave)
library(tuneR)

# Set Seed
set.seed(27606)

# 1.2) File directories (Change these for your device) -------------------------

# Path to the BirdNet validations
valid_dir <- "/home/will/NCSU/Data/BirdNet_Validations/MinConf_025_BN_V3_2026"

# 1.3) Subset the audio summaries ----------------------------------------------

# Read in the BirdNet output
bn_out_raw <-  read_csv("Data/bn_naive_species_summary_3_0.csv")
glimpse(bn_out_raw)

# Read in the validations 
valid_raw <- read_csv(path(valid_dir, "birdnet_validations_2026_v3.csv"))
glimpse(valid_raw)

# Read in the confidence thresholds 
conf_thresh_raw <- read_csv("Data/BirdNet_Thresholds - V3.0.csv")
glimpse(conf_thresh_raw)

################################################################################
# 2) Clean the datasets ########################################################
################################################################################

# 2.1) Clean the validation data -----------------------------------------------
glimpse(valid_raw)
valid_raw |> filter(!is.na(true.positive)) |>  count(common.name, true.positive) |> print(n = Inf)

# File the data to the validated files 
# Note, some files were removed because they were double validated 
valid <- valid_raw |> 
  rename(other.sp0 = common.name) |> 
  select(starts_with("other.sp"),  true.positive, start.sec, audio.file) |> 
  pivot_longer(cols = starts_with("other.sp"), names_to = "sound.id", values_to = "common.name") |> 
  mutate(
    sound.id = as.numeric(str_extract(sound.id, "\\d{1}")) + 1
    ) |> 
  filter(!is.na(common.name)) |>
  mutate(true.positive = case_when(sound.id > 1 ~ 1, TRUE ~ true.positive)) |> 
  filter(!is.na(true.positive)) |>
  select(common.name, true.positive, start.sec, audio.file) 

# View
glimpse(valid)
valid |> count(common.name, true.positive) |> print(n = Inf)

# 2.2) Clean the confidence thresholds -----------------------------------------
glimpse(conf_thresh_raw)

# Quick cleaning 
conf_thresh <-  conf_thresh_raw |> 
  filter(!is.na(threshold)) |> 
  mutate(latin.name = paste(genus, species)) |> 
  select(common.name, threshold)

# View
conf_thresh |>  arrange(-threshold) |> print(n = Inf)

# Anything missing?
valid |> 
  distinct(common.name) |> 
  filter(!common.name %in% conf_thresh$common.name) |> 
  print(n = Inf)

################################################################################
# 3) Combine and filter the full birdnet data ##################################
################################################################################

# Join the other datasets 
bn_joined <- bn_out_raw |> 
  left_join(valid, by = c("common.name", "start.sec", "audio.file")) |> 
  left_join(conf_thresh, by = c("common.name")) |> 
  mutate(
    threshold = replace_na(threshold, 1),
    common.name = str_remove_all(common.name, "'")
         )

# View
glimpse(bn_joined)
bn_joined |> count(common.name, true.positive) |> print(n = Inf)

# Isolate the known true positives 
bn_validated <- bn_joined |> 
  filter(true.positive == 1)
glimpse(bn_validated)

# Filter based on the confidence threshold 
bn_flt <- bn_joined |> 
  filter(
    is.na(true.positive) &   # Removes the true negatives and the known positives to prevent them from being duplicated      
    confidence >= threshold, # Remove the recordings bellow the threshold 
  ) |> 
  bind_rows(bn_validated) |> 
  arrange(date, hour, start.sec, plot, taxonomic.group, common.name)

# View
glimpse(bn_flt)
bn_flt |> count(common.name) |> print(n = Inf)

# Save
write_csv(bn_flt, "Data/birdnet_output_conf_filtered.csv")

################################################################################
# 4) Find if there are plots with few detections for revaldiation ##############
################################################################################

# 4.1) Find the species with few days of detections ----------------------------

# Define the minimum number of acceptable detection at a site 
min_dct <- 3

# Find the species that were detected fewer than that many times at a site 
dct_by_plt_day <- bn_flt |> 
  distinct(common.name, plot, date) |> 
  count(common.name, plot, name = "n.dct") |> 
  mutate(species.plot = paste(common.name, plot)) |> 
  filter(n.dct < min_dct)

# separate the single from the double detection days 
# sp_dct_day_one <- dct_by_plt_day |> filter(n.dct == 1)
sp_dct_day_low <- dct_by_plt_day 
# |> filter(n.dct > 1)

# View
# sp_dct_day_one |> 
#   select(-species.plot) |> 
#   print(n = Inf)
sp_dct_day_low |> 
  select(-species.plot) |> 
  print(n = Inf)

# Remove the detections from species that were only detected on a single day
bct_no_single_days <- bn_flt |> 
  mutate(species.plot = paste(common.name, plot)) |> 
  # filter(!species.plot %in% sp_dct_day_one$species.plot) |> 
  mutate(recheck = case_when(
    species.plot %in% sp_dct_day_low$species.plot & is.na(true.positive) ~ 1,
    TRUE ~ 0
  )) |> 
  select(-species.plot) |> 
  mutate(
    species.file.name = str_replace_all(common.name, " ", "_"),
    species.file.name = str_replace_all(species.file.name, "-", "_")
    )

# View
glimpse(bct_no_single_days)
bct_no_single_days |> count(common.name, plot) |> print(n = Inf)

# Where do I need to recheck? How many?
bct_no_single_days |> filter(recheck == 1) |> count(common.name, plot) |> print(n = Inf)
bct_no_single_days |> filter(recheck == 1) |> nrow()

# 4.2) Pull those files to be manually validated -------------------------------

# Isolate the files that need to be rechecked
bn_revalidate <- bct_no_single_days |> 
  filter(recheck == 1) |> 
  arrange(common.name, plot, confidence, date, start.sec)
glimpse(bn_revalidate)

# Directory to store the new audio files 
out_dir <- "/home/will/NCSU/Data/BirdNet_Validations/MinConf_025_BN_V3_2026_ReValidation"

# Function to pull the audio files 
extract_revalidation_audio <- function(species.file.name, plot, date, hour, start.sec, end.sec, audio.file.path, out_dir, ...) {
  
  # clean the times for naming files 
  start_sec_name <-  str_pad(as.integer(hour), width = 2, side = "left", pad = "0")
  start_sec_name <-  str_pad(as.integer(start.sec), width = 4, side = "left", pad = "0")
  end_sec_name <-  str_pad(as.integer(end.sec), width = 4, side = "left", pad = "0")
  new_date = str_remove_all(as.character(date), "-")
  
  # Paths to the audio training data output
  species_out_dir <- path(out_dir, species.file.name)
  new_file_name <- paste0(species.file.name, "_", plot, "_", new_date, "_H", hour, "_S", start_sec_name, "_E", end_sec_name, ".wav")
  new_audio_file <- path(species_out_dir, new_file_name)  
  
  # Create a folder for each species if it doesn't yet exist
  if (!dir.exists(species_out_dir)) {
    dir_create(species_out_dir)
  }
  
  # Only copy if the file doesn't exist 
  if(!file.exists(new_audio_file)){
    
    # Read in the audio file that contains our sound of interest
    wav_tmp <- readWave(
      filename = audio.file.path,
      from = max(c(as.numeric(start.sec) - 1), 0),
      to = as.numeric(end.sec) + 1,
      units = "seconds"
    )
    
    # Copy it to a new location
    writeWave(
      object = wav_tmp,
      filename = new_audio_file
    )
    
  } # End check for file overwrite
  
} # End function

# Run across all selections 
pwalk(bn_revalidate, extract_revalidation_audio, out_dir = out_dir)

# List the information from those new audio files 
new_audio_dirs <- dir_ls(out_dir, regexp = ".csv", invert = TRUE)
new_audio_files <- tibble(new.audio.file = dir_ls(new_audio_dirs, regexp = ".wav"))
new_audio_files

# Extract info from those files 
bn_new_info <- new_audio_files |> 
  mutate(
    common.name = str_replace_all(basename(dirname(new.audio.file)), "_", " "),
    common.name = str_replace_all(common.name, " ([a-z])", "-\\1"),
    plot = str_extract(new.audio.file, "[A-Z]{2}\\d{2}"),
    date = ymd(str_extract(new.audio.file, "\\d{8}")),
    hour = as.numeric(str_remove_all(str_extract(new.audio.file, "H\\d+"), "H")),
    start.sec = as.numeric(str_remove_all(str_extract(new.audio.file, "S\\d+"), "S"))
  )
glimpse(bn_new_info)

# Join the new file info with the csv
bn_revalidate_new_file_info <- bn_revalidate |> 
  mutate(
    common.name = str_remove_all(common.name, "'"),
    ) |> 
  left_join(bn_new_info, by = c("common.name", "plot", "date", "hour", "start.sec")) |> 
  select(-species.file.name)

# View
glimpse(bn_revalidate_new_file_info)
# Anything missing>
bn_revalidate_new_file_info |> filter(is.na(new.audio.file)) |> print(n = Inf)

# Save the csv
write_csv(bn_revalidate_new_file_info, path(out_dir, "bn_revalidations_2026_v3.csv"))
