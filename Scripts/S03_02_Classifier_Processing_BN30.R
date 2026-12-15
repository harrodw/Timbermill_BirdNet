# ################################################################################
# Title: Cleaning BirdNET output from V3.0
# BirdNet R workflow, Script 3.2
# Author: Will Harrod
# Date Created: 2026-12-14
################################################################################

################################################################################
# 1) Prep and data exploration #################################################
################################################################################

# Add packages
library(tidyverse)
library(fs)

# Set Seed
set.seed(27606)

# Define the working directory as the folder that holds the BirdNET csv's
wd <- "/home/will/NCSU/Data/BirdNet_Output/2026"

# Viw the folders in that working directory
bn_outputs <- dir_ls(wd, regexp = "[A-Z]{2}\\d{2}.csv$")
bn_outputs

# Read in the full results 
bn_results_raw <- read_csv(bn_outputs, id = "file_path")

# View
glimpse(bn_results_raw)

################################################################################
# 2) Clean the outputs #########################################################
################################################################################

# 2.1) rename columns and calculate other useful information -------------------

# Initial cleaning
bn_results <- bn_results_raw |> 
  rename(
    audio.file = file,
    start.sec = start_sec,
    end.sec = end_sec,
    latin.name = scientific_name,
    common.name = common_name
         ) |> 
  mutate(
    plot = str_remove_all(basename(file_path), ".csv"),
    date = ymd(str_extract(basename(audio.file), "\\d{8}")),
    hour = as.numeric(str_sub(str_extract(basename(audio.file), "\\d{6}.wav"), start = 1, end = 2)),
    plot.type = str_extract(plot, "[A-Z]{2}")
    ) |> 
  select(common.name, latin.name, confidence, plot, plot.type, date, hour, start.sec, end.sec, audio.file)

# View the cleaned BirdNet classifier output
glimpse(bn_results)
slice_head(bn_results)

# How many distinct species?
bn_results |> 
  count(common.name) |> 
  print(n = Inf)

# 2.2) Calculate additional information ----------------------------------------

# Add in the possible species list 
psb_species <- read.csv("Data/possible_species.csv") |> 
  tibble() |> 
  rename(
    common.name = common_name,
    latin.name = scientific_name,
    taxonomic.group = taxon_group,
    birdnet.id = birdnet_id
    )
# View
glimpse(psb_species)

# What species weren't detected 
psb_species |> 
  filter(!common.name %in% bn_results$common.name) |> 
  print(n = Inf)

# List of analyzed audio files 
audio_files <- bn_results_raw |> distinct(file) |> arrange(file) |> pull(file)
audio_files

# Find the file size for the audio files (distinguishes day from night)
audio_info_raw <- file_info(audio_files)
# View
glimpse(audio_info_raw)

# Clean the audio file information
audio_info <-  audio_info_raw |> 
  rename(audio.file = path) |> 
  select(audio.file, size)

# View 
audio_info
glimpse(audio_info)
audio_info |> count(size) |> arrange(size) |> print(n = Inf)

# View some small, medium and large audio files audio files
audio_info |> filter(size < fs_bytes("40M")) |> slice_sample(n = 20)
audio_info |> filter(size > fs_bytes("40M") & size < fs_bytes("100M")) |> slice_sample(n = 20)
audio_info |> filter(size > fs_bytes("100M")) |> slice_sample(n = 20)

# Everything over 15M seems to be a morning recording
morning_cutoff <- fs_bytes("20M")

# assign that to the recordings
audio_info_morn <- audio_info |> 
  mutate(rec.type = case_when(
    size >= morning_cutoff ~ "Morning",
    size < morning_cutoff ~ "Evening"
  )) |> 
  select(audio.file, rec.type)
# View
glimpse(audio_info_morn)
audio_info_morn |> count(rec.type)

# Join the species and file info to the recordings 
bn_results_info <-  bn_results |> 
  left_join(psb_species, by = c("common.name", "latin.name")) |> 
  left_join(audio_info_morn, by = "audio.file")
# View
glimpse(bn_results_info)

# 2.3) Filter the results by species, date, and time of day --------------------

# View all species
bn_results_info |> count(common.name) |> arrange(common.name) |> print(n = Inf)
bn_results_info |> count(taxonomic.group)

# List of night birds and daytime taxa
night_birds <- c(
  "Chuck-will's-widow",
  "Eastern Whip-poor-will",
  "Eastern "
)
day_taxa <-  c(
  "Aves", 
  "Anthropogenic", 
  "Mammalia"
               )

# Start date for recording birds
bird_start_date <- ymd("20260501")

# Only keep birds in the morning after the date cutoff and only keep frogs at night 
bn_results_flt <- bn_results_info |> 
  mutate(activity.time = case_when(
    taxonomic.group %in% day_taxa & !common.name %in% night_birds ~ "Morning",
    TRUE ~ "Full Recording Period"
      ))

# Pull the daytime recordings after may 1st
bn_results_morn <- bn_results_flt |> filter(activity.time == "Morning" & rec.type == "Morning" & date >= bird_start_date)
glimpse(bn_results_morn)
bn_results_morn |> count(common.name, rec.type) |> print(n = Inf)

# Pull rest of the results
bn_results_evening <- bn_results_flt |> filter(activity.time == "Full Recording Period")
glimpse(bn_results_evening)
bn_results_evening |> count(common.name, rec.type) |> print(n = Inf)

# Combine 
bn_results_flt <- bn_results_morn |> 
  bind_rows(bn_results_evening) |> 
  select(-activity.time) |> 
  relocate(taxonomic.group, birdnet.id, .before = confidence) |> 
  relocate(rec.type, .before = start.sec)
glimpse(bn_results_flt)
bn_results_flt |> count(common.name) |> print(n = Inf)

# 2.4) Save the results  -------------------------------------------------------

# Clear unnessesary things from the session
rm(list = setdiff(ls(), "bn_results_flt"))

# Save the summary
# WARNING! Close other applications before running this line
write_csv(bn_results_flt, "Data/bn_naive_species_summary_3_0.csv")
