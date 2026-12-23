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

# File the data to the validated files 
bn_validated <- valid_raw |> 
  rename(other.sp0 = common.name) |> 
  mutate(
    across(.cols = starts_with("other.sp"), .fns = ~ str_replace_all(., " ", "_")),
    start.sec = str_pad(start.sec, width = "4", side = "left", pad = "0"),
    end.sec = str_pad(end.sec, width = "4", side = "left", pad = "0")
    ) |> 
  select(audio.file, plot, date, start.sec, end.sec, true.positive, confidence, starts_with("other.sp")) |> 
  pivot_longer(cols = starts_with("other.sp"), names_to = "sound.id", values_to = "common.name") |> 
  mutate(
    sound.id = as.numeric(str_extract(sound.id, "\\d{1}")) + 1,
    confidence = str_pad(str_remove_all(as.character(confidence), "\\."), width = 3, side = "left", pad = "0") 
    ) |> 
  filter(!is.na(common.name)) |> 
  filter(sound.id > 1 | true.positive == 1) 
# View
glimpse(bn_validated)

# List of validated species
bn_validated |> count(common.name) |> arrange(-n) |> print(n = Inf)
  
# Make a list of species that we want to use for training data 
training_sp <-  c(
  # Frogs
  "Pine_Woods_Treefrog",
  "Squirrel_Treefrog",
  "Green_Treefrog",
  "Eastern_Narrow_mouthed_Toad",
  "Southern_Leopard_Frog",
  # "Carpenter_Frog",
  "Southern_Cricket_Frog",
  # Birds
  # Anthrophony
  "Turbine_Woosh",
  "Turbine_Mechanical",
  # Geophony
  "Rain"
)

# Filter the data to only those species
bn_training <-  bn_validated |> 
  filter(Species %in% training_sp)
# View
glimpse(bn_training)

# Count of species for training data 
bn_training |> count(Species) |> arrange(-n) |> print(n = Inf)

# Function to pull the audio files 
extract_training_audio <- function(File, Hour, Start.Sec, End.Sec, Plot, Date, Confidence, Species, out_dir, ...) {
  
  # Paths to the audio training data output
  species_out_dir <- path(out_dir, Species)
  new_file_name <- paste0(Species, "_", Confidence, "_", Plot, "_", Date, "_H", Hour, "_S", Start.Sec, "_E", End.Sec, ".wav")
  new_audio_file <- path(species_out_dir, new_file_name)  
  
  # Create a folder for each species if it doesn't yet exist
  if (!dir.exists(species_out_dir)) {
    dir_create(species_out_dir)
  }
  
  # Only copy if the file doesn't exist 
  if(!file.exists(new_audio_file)){
  
  # Read in the audio file that contains our sound of interest
  wav_tmp <- readWave(
    filename = File,
    from = as.numeric(Start.Sec),
    to = as.numeric(End.Sec),
    units = "seconds"
  )
  
  # Copy it to a new location
    writeWave(
      object = wav_tmp,
      filename = new_audio_file
    )
    
  } # End check for file overwrite
  
} # End function

# Run across all rows
pwalk(bn_training, extract_training_audio, out_dir = out_dir)

################################################################################
# 3) View when and where additional training data can be found for these species 
################################################################################

# Training audio directory
train_dir <- "/home/will/NCSU/Data/BirdNet_Training/MinConf_025_Shiny"

# Individual species training directoryies
sp_train_dirs <- dir_ls(train_dir)

# All training files
train_snips  <-  dir_ls(sp_train_dirs)
head(train_snips)

# Extract the relevant info
train_snips_dat <-  tibble(
  file = train_snips,
  species = str_replace_all(basename(dirname(file)), "_", " "),
  plot = str_extract(file, "[A-Z]{2}\\d{2}"),
  date = ymd(str_extract(file, "\\d{8}")),
  hour = as.numeric(str_remove(str_extract(file, "H\\d{2}"), "H"))
)
glimpse(train_snips_dat)

# List of species to keep 
keep_sp <-  c("Eastern Narrow mouthed Toad", 
              "Green Treefrog", 
              "Pine Woods Treefrog", 
              "Southern Cricket Frog", 
              "Southern Leopard Frog", 
              "Squirrel Treefrog")

train_dat_keep <- train_snips_dat |> 
  filter(species %in% keep_sp)

# View counts by plot 
train_dat_keep |> 
  count(species, plot) |> 
  arrange(species, -n) |> 
  filter(n > 1) |> 
  print(n = Inf)

# View counts by date 
train_dat_keep |> 
  count(species, date) |> 
  arrange(species, -n) |> 
  filter(n > 1) |> 
  print(n = Inf)

# View counts by both 
train_dat_keep |> 
  count(species, date, plot) |> 
  arrange(species, -n) |> 
  filter(n > 1) |> 
  print(n = Inf)

# View counts by hour 
train_dat_keep |> 
  count(species, hour) |> 
  arrange(species, hour) |> 
  filter(n > 1) |> 
  print(n = Inf)

# Plot counts by date 
train_dat_keep |>
  count(species, date) |> 
  ggplot() +
  geom_col(aes(x = date, y = n)) +
  theme_classic() +
  facet_wrap(~species)

