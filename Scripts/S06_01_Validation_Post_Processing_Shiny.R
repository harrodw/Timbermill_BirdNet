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

# Directory where the BirdNet validations are housed
bn_dir <- "/media/will/Timbermill/Bird_Anuran_ARUs"

# Directory where the validation summaries are held
dat_dir <-  "/home/will/NCSU/Data/BirdNet_Validations/MinConf_025_Shiny_Frogs_Round2"

# Output for the new training Data 
# out_dir <- "/home/will/NCSU/Data/BirdNet_Training/MinConf_025_Shiny"
out_dir <- "/home/will/NCSU/Data/BirdNet_Training/MinConf_025_Shin"

# See what files are in the data directory
dir_ls(dat_dir)

# Read in the validations .csv
bn_valid <- read_csv(path(dat_dir, "birdnet_validations.csv"))
# View
glimpse(bn_valid)

################################################################################
# 2) Read in the audio files ###################################################
################################################################################

# File the data to the validated files 
bn_validated <- bn_valid |> 
  rename(Other.Sp0 = Species) |> 
  mutate(
    across(.cols = starts_with("Other.Sp"), .fns = ~ str_replace_all(., " ", "_")),
    Hour = str_pad(Rec.Hour, width = "2", side = "left", pad = "0"),
    Start.Sec = str_pad(Start.Sec, width = "4", side = "left", pad = "0"),
    End.Sec = str_pad(End.Sec, width = "4", side = "left", pad = "0")
    ) |> 
  select(File, Plot, Date, Hour, Start.Sec, End.Sec, True.Positive, Confidence, starts_with("Other.sp")) |> 
  pivot_longer(cols = starts_with("Other.Sp"), names_to = "Sound.ID", values_to = "Species") |> 
  mutate(
    Sound.ID = as.numeric(str_extract(Sound.ID, "\\d{1}")) + 1,
    Confidence = str_pad(str_remove_all(as.character(Confidence), "\\."), width = 3, side = "left", pad = "0") 
    ) |> 
  filter(!is.na(Species)) |> 
  filter(Sound.ID > 1 | True.Positive == 1) |> 
  # OPTIONAL: change L. palustris to L. sphenocephalus
  mutate(Species = case_when(
    Species == "Pickerel_Frog" ~ "Southern_Leopard_Frog", 
    TRUE ~ Species
    ))

# View
glimpse(bn_validated)

# List of validated species
bn_validated |> count(Species) |> arrange(-n) |> print(n = Inf)
  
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
  arrange(species, -n) |> 
  filter(n > 1) |> 
  print(n = Inf)

# Plot counts by date 
train_dat_keep |>
  count(species, date) |> 
  ggplot() +
  geom_col(aes(x = date, y = n)) +
  theme_classic() +
  facet_wrap(~species)

