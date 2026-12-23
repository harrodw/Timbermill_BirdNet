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

# 2.4) (OPTIONAL) COmbine with the BirdNet V2.4 results for the species that were missed -------------------

# Path to the 2.4 results 
bn_v24_path <- "/home/will/NCSU/R_Code/Timbermill_BirdNet/Data/bn_naive_species_summary_2_4.csv"

# Read in the data 
bn_v24_raw <-  read_csv(bn_v24_path)

# View 
glimpse(bn_v24_raw)
bn_v24_raw |> count(Species) |> print(n = Inf)
bn_v24_raw |> pull(File)

# View V3.0 for comparison
glimpse(bn_results_flt)

# Isolate the latin names and birdnet info
bn_info <- bn_results_flt |> 
  select(common.name, latin.name, birdnet.id) |> 
  distinct()
bn_info |> print(n = Inf)

# List of species that I need from the V2.4 results
v24_sp <- c(
  "Blue_gray Gnatcatcher",
  "Eastern Wood_Pewee",
  "Gray Catbird"
)

# Pull out those recordings and clean the data to match the V3.0 output
# Note that some of this is redundant but I'm keeping it duplicated for additional flexibility 
# NOTE: All missed tspecies were bid so I didn't have to do n a separate version for the night taxa.
# If frogs were missing, I would have to do this twice 
dct_2026_v24 <- bn_v24_raw |> 
  # Filter to the species we need 
  filter(Species %in% v24_sp) |> 
  # Add new comuns unqiue to V3.0
  mutate(Species = case_when(
    Species == "Blue_gray Gnatcatcher" ~ "Blue-grey Gnatcatcher",
    Species == "Eastern Wood_Pewee" ~ "Eastern Wood Pewee",
    Species == "Gray Catbird" ~ "Grey Catbird",
    TRUE ~ Species
  ),
  Species = sstr_replace_all(Species, "_", "-"),
  latin.name = case_when(
    Species == "Blue-grey Gnatcatcher" ~ "Polioptila caerulea",
    Species == "Eastern Wood Pewee" ~ "Contopus virens",
    Species == "Grey Catbird" ~ "Dumetella carolinensis",
    TRUE ~ Species
  ),
  birdnet.id = case_when(
    Species == "Blue-grey Gnatcatcher" ~ "BN08039",
    Species == "Eastern Wood Pewee" ~ "BN02542",
    Species == "Grey Catbird" ~ "BN03380",
    TRUE ~ Species
  ),
  birdnet.model = "V2.4"
  ) |> 
  # Rename exisiting columns
  rename(
    common.name = Species,
    taxonomic.group = Class,
    confidence = Confidence,
    plot = Plot,
    plot.type = Plot.Type,
    start.sec = Start.Sec,
    end.sec = End.Sec,
    date = Date,
    hour = Rec.Hour,
    audio.file = File
  ) |> 
  # Add the morning information
  left_join(audio_info_morn, by = "audio.file")  |> 
  # Remove unnessesary columns
  select(-Rec.Min)

# Filter the bird detections to only the morning
dct_2026_v24_morn <- dct_2026_v24 |> 
  filter(taxonomic.group %in% day_taxa & rec.type == "Morning" & date >= bird_start_date)

# View
glimpse(dct_2026_v24_morn)
dct_2026_v24_morn |> count(common.name) |> print(n = Inf)

# Combine with the V3.0 Detections 
bn_2026_full <- bn_results_flt |> 
  mutate(birdnet.model = "V3.0") |> 
  bind_rows(dct_2026_v24_morn)

# View
glimpse(bn_2026_full)
bn_2026_full |> count(common.name) |> print(n = Inf)

# 2.5) Save the results  -------------------------------------------------------

# Clear unnessesary things from the session
rm(list = setdiff(ls(), "bn_2026_full"))

# Save the summary
# WARNING! Close other applications before running this line
write_csv(bn_2026_full, "Data/bn_naive_species_summary_3_0.csv")
