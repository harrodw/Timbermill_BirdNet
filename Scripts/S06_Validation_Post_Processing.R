# ################################################################################
# Title: BirdNET post-validation processing
# BirdNet R workflow, Script 5 
# Author: Will Harrod
# Date Created: 2026-05-29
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
library(duckdb)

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
# 2) Clean the three datasets ##################################################
################################################################################



################################################################################
# 3) Merge with validation metadata ############################################
################################################################################

# Read in the metadata
valid_meta_dat <- read_csv(path(bn_dir, "birdnet_validations.csv")) 
# View
glimpse(valid_meta_dat)

# View the validation summaries
glimpse(bn_validation_prejoin)

# Combine
bn_valid_meta <- valid_meta_dat |> 
  select(-Confidence, -True.Positive, -Other.Species) |> 
  left_join(bn_validation_prejoin, 
            by = c("Species", "Audio.File", "Start.Sec", "End.Sec"))
# View
glimpse(bn_valid_meta)

# All there?
bn_valid_meta |> 
  select(Species, Audio.File, Confidence, True.Positive) |> 
  filter(is.na(True.Positive))

# Not too bad, remove those
bn_valid_real <- bn_valid_meta |> 
  filter(!is.na(True.Positive)) |> 
  mutate(Validated = TRUE) |> 
  select(Species, Audio.File, Start.Sec, End.Sec, Validated, True.Positive)
# View
glimpse(bn_valid_real)

################################################################################
# 4) Merge with the full data  #################################################
################################################################################

# Read back in the full dataset
bn_full <- read_csv(path(dat_dir, "birdnet_subsetted_data.csv"))
  
# View
glimpse(bn_full)

# Combine the data
bn_dat_valid <- bn_full |>
  mutate(Species = str_replace_all(Species, "-", "_")) |> 
  left_join(bn_valid_real, by = c("Species", "Audio.File", "Start.Sec", "End.Sec")) |> 
  # Fix a few things
  mutate(
    Validated = replace_na(Validated, FALSE),
    Plot = str_extract(File.Path, "[A-Z]{2}\\d{2}"),
    Date = ymd(str_extract(Audio.File, "\\d{8}")),
    Rec.Time = str_extract(Audio.File, "\\d{6}.wav"),
    Rec.Time = str_remove(Rec.Time, ".wav"),
    Rec.Hour = as.integer(str_sub(Rec.Time, start = 1, end = 2)),
    Rec.Min = as.integer(str_sub(Rec.Time, start = 3, end = 4)),
    Species = str_replace(Species, "-", "_")
         )
# View
glimpse(bn_dat_valid)
bn_dat_valid |> count(Species, True.Positive)
bn_dat_valid |> count(Species, Validated)

# What is the spread of confidence scores?
bn_dat_valid |>
  count(Species, True.Positive) |>
  print(n = Inf)

# Save the data
write_csv(bn_dat_valid, path(dat_dir, "bn_no_threshold_validated_dat.csv"))
