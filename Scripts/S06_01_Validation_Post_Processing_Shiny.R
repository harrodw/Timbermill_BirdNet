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
  select(latin.name, threshold)

# View
conf_thresh |>  arrange(-threshold) |> print(n = Inf)

################################################################################
# 3) Combine and filter the full birdnet data ##################################
################################################################################

# Join the other datasets 
bn_joined <- bn_out_raw |> 
  left_join(valid, by = c("common.name", "start.sec", "audio.file")) |> 
  left_join(conf_thresh, by = c("latin.name")) |> 
  mutate(
    threshold = replace_na(threshold, 1)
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

################################################################################
# 4) Find if there are plots with few detections for revaldiation ##############
################################################################################

# 4.1) Find the species with few days of detections ----------------------------

# Define the minimum number of acceptable detection at a site 
min_dct <- 2

# Find the species that were detected fewer than that many times at a site 
dct_by_plt_day <- bn_flt |> 
  distinct(common.name, plot, date) |> 
  count(common.name, plot, name = "n.dct") |> 
  mutate(species.plot = paste(common.name, plot)) |> 
  filter(n.dct <= min_dct)

# separate the single from the double detection days 
sp_dct_day_one <- dct_by_plt_day |> filter(n.dct == 1)
sp_dct_day_low <- dct_by_plt_day |> filter(n.dct > 1)

# View
sp_dct_day_one |> 
  select(-species.plot) |> 
  print(n = Inf)
sp_dct_day_low |> 
  select(-species.plot) |> 
  print(n = Inf)

# Remove the detections from species that were only detected on a single day
bct_no_single_days <- bn_flt |> 
  mutate(species.plot = paste(common.name, plot)) |> 
  filter(!species.plot %in% sp_dct_day_one$species.plot) |> 
  mutate(recheck = case_when(
    species.plot %in% sp_dct_day_low$species.plot ~ 1,
    TRUE ~ 0
  )) |> 
  select(-species.plot)

# View
glimpse(bct_no_single_days)
bct_no_single_days |> count(common.name, plot) |> print(n = Inf)

# Where do I need to recheck? How many?
bct_no_single_days |> filter(recheck == 1) |> count(common.name, plot) |> print(n = Inf)
bct_no_single_days |> filter(recheck == 1) |> nrow()

# 4.2) Pull those files to be manually validated -------------------------------

