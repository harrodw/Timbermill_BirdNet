# ################################################################################
# Title: Collecting training data from Raven 
# Author: Will Harrod
# Date Created: 2026-12-03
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
dat_dir <-  "/home/will/NCSU/Data/BirdNet_Training/Raven_Selection_Tables"

# Output for the new training Data 
# out_dir <- "/home/will/NCSU/Data/BirdNet_Training/MinConf_025_Shiny"
out_dir <- "/home/will/NCSU/Data/BirdNet_Training/MinConf_025_Shiny"

################################################################################
# 2) Data processing ###########################################################
################################################################################

# See the rraven selection_tables
slct_files <- dir_ls(dat_dir)
slct_files

# Number of selection files 
n_files <- length(slct_files)

# Startage object to hold the selection tables
sclt_tbls <- tibble()

# Loop over the selection tables to read them in and combine them'
for(i in 1:n_files){

  # Define the file path
slct_tbl_path <- slct_files[i]

# Name of the 
wav_name <-  str_replace_all(basename(slct_tbl_path), ".Table.1.selections.txt", ".wav")

# Read in the selection tables
sclt_tbl_raw <- read_tsv(slct_tbl_path, show_col_types = FALSE) 

# Clean the selection tables
sclt_tbl <- sclt_tbl_raw |> 
  filter(View == "Waveform 1") |> 
  mutate(wav.file = wav_name) |> 
  rename(
    selection = Selection,
    start.sec = `Begin Time (s)`,
    end.sec = `End Time (s)`, 
    species = Annotation
  ) |> 
  select(wav.file, selection, species, start.sec, end.sec) |> 
  mutate(end.sec = case_when(
    end.sec - start.sec > 3 ~ start.sec + 3,
    TRUE ~ end.sec
  )) |> 
  filter(!is.na(species))

# Combine with the others
sclt_tbls <- bind_rows(sclt_tbls, sclt_tbl)

# Message
message("extracted file ", i, " of ", n_files)

}

# View
glimpse(sclt_tbls)

################################################################################
# 3) Find those audio files ####################################################
################################################################################

# View again
glimpse(sclt_tbls)

# How many recordings were tagged for each species?
sclt_tbls |> count(species) |> print(n = Inf)

# Clean the names 
sclt_tbls_cleaned <- sclt_tbls |> 
  mutate(species = case_when(
    species %in% c("DREF", "DRFE") ~ "Pine_Woods_Treefrog",
    species %in% c("DRSQ") ~ "Squirrel_Treefrog",
    species %in% c("GACA", "DRCA", "Eastern_Narrow_Mouthed_Toad") ~ "Eastern_Narrow_mouthed_Toad",
    species %in% c("DRCI") ~ "Green_Treefrog",
    TRUE ~ species
  ),
  date = str_extract(wav.file, "\\d{8}"),
  hour = str_extract(wav.file, "\\d{6}.wav"),
  hour = str_sub(hour, start = 1, end = 2),
  hour = str_pad(hour, width = 2, side = "left", pad = "0")
  )
  
# View after the cleaning 
glimpse(sclt_tbls_cleaned)
sclt_tbls_cleaned |> count(species) |> print(n = Inf)

# List of all filepaths in the full audio directory
plot_audio_dirs <-  dir_ls(bn_dir)
all_audio_dirs <- dir_ls(plot_audio_dirs)
head(all_audio_dirs)

# When were ARUs active?
tibble(
  audio.file.path = all_audio_dirs,
  plot = basename(dirname(audio.file.path)),
  wav.file = basename(audio.file.path),
  date = ymd(str_extract(wav.file, "\\d{8}"))
 ) |> 
  group_by(plot) |> 
  summarise(date = max(date)) |> 
  arrange(plot, date) |> 
  print(n = Inf)

# Turn those into a tibble
audio_dirs_tbl <- tibble(
  audio.file.path = all_audio_dirs,
  plot = basename(dirname(audio.file.path)),
  wav.file = basename(audio.file.path)
  ) |> 
  filter(wav.file %in% sclt_tbls_cleaned$wav.file)
glimpse(audio_dirs_tbl)


# Join the full file paths 
sclt_tbls_pathed <- sclt_tbls_cleaned |>  
  left_join(audio_dirs_tbl, by = "wav.file")
glimpse(sclt_tbls_pathed)

# Function to pull the audio files 
extract_raven_training_audio <- function(species, plot, date, hour, start.sec, end.sec, audio.file.path, out_dir, ...) {
  
  # clean the seconds for naming files 
  start_sec_name <-  str_pad(as.integer(start.sec), width = 4, side = "left", pad = "0")
  end_sec_name <-  str_pad(as.integer(end.sec), width = 4, side = "left", pad = "0")
  
  # Paths to the audio training data output
  species_out_dir <- path(out_dir, species)
  new_file_name <- paste0(species, "_", plot, "_", date, "_H", hour, "_S", start_sec_name, "_E", end_sec_name, ".wav")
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
      from = as.numeric(start.sec),
      to = as.numeric(end.sec),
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
pwalk(sclt_tbls_pathed, extract_raven_training_audio, out_dir = out_dir)

