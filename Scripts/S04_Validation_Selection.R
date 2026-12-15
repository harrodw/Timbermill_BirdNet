# ################################################################################
# Title: Seleting a subset of BirdNet classifications to manually validate 
# BirdNet R workflow, Script 4 
# Author: Will Harrod
# date Created: 2026-05-25. Adapted for BirdNet V3.0 on 2026-12-14
################################################################################

################################################################################
# 1) Prep ######################################################################
################################################################################

# 1.1) Add packages and data ---------------------------------------------------

# Clear environments
rm(list = ls())

# Load Packages
library(tidyverse)
library(fs)
library(seewave)
library(tuneR)

# Set Seed
set.seed(27606)

# File directories (Change these for your device) ------------------------------

# Name of the directory that holds your audio Data 
bn_dir <- "/media/will/Timbermill/Bird_Anuran_ARUs"

# Path to save your new .wav output files 
output_dir <- "/home/will/Downloads/MinConf_020_BN_V3_2026"

# Directory for the summary
csv_dir <- "/home/will/NCSU/R_Code/Timbermill_BirdNet/Data"

# File names (Change these for your device) -----------------------------------

# Name of your output validation file 
output_summary_file <- "birdnet_validations_2026_v3.csv"

# Birdnet classification csv (output from previous script) 
birdnet_file <- "bn_naive_species_summary_3_0.csv"

# # ARU metadata (locations and other info for your ARUs)
# metadata_file <- "aru_locations.csv"

# ------------------------------------------------------------------------------

# set a minimum confidence threshold (can change or keep ar BirdNET Minimum) ----
min_conf <- 0.25

# Add the classif data
classif <- read_csv(path(csv_dir, birdnet_file))
# write_csv(classif, path(csv_dir, birdnet_file))

# View
glimpse(classif)

# How many common.name?
classif |>
  count(common.name) |> 
  # arrange(-n) |> 
  print(n = Inf)

# What dates have been surveyed?
classif |> 
  distinct(common.name, date) |> 
  count(date) |> 
  arrange(date) |> 
  print(n = Inf)

# Other sounds to add
add_sp <-  c(
  "Turbine Woosh",
  "Turbine Mechanical",
  "Turbine Boom",
  "Rain"
)

# Select the number of common.name with at least that many recordings (can comment out) ----
species_list <- classif |> 
  count(common.name) |>
  arrange(common.name) |> 
  pull(common.name) |> 
  c(add_sp) |> 
  sort()

# View
print(species_list)

# (Optional) shorter list of common.name to include
species_list <- c(
  "Chuck-will's-widow",
  "Eastern Whip-poor-will"
)

# (Optional) List of common.name to remove
drop_sp <- c(
  "American Crow",
  "Barred Owl",
  "Eastern Meadowlark",
  "Eastern Phoebe",
  "Fish Crow",
  "Killdeer",
  "Red_winged Blackbird",
  "Scarlet Tanager",
  "Song Sparrow"
)

# Filter the whole dataset to only include those common.name 
classif_common <- classif |> 
  filter(common.name %in% species_list) |> 
  # (Optional) Remove specific common.name
  filter(!common.name %in% drop_sp) 
# View
glimpse(classif_common)
classif_common |> count(common.name) |> arrange(-n) |> print(n = Inf)
# Add in the ARU metadata 
# aru_info <- read.csv(path("Data", metadata_file))
# glimpse(aru_info)

# 1.2) Prepare data for stratified random sampling -----------------------------

# # View confidence scores by common.name (comment out since this plot takes a while to make)
# classif_common |>
#   ggplot() +
#   geom_histogram(aes(x = confidence), col = "lightblue", fill = "lightblue") +
#   scale_x_continuous(limits = c(min_conf, 1)) +
#   theme_classic() +
#   facet_wrap(~common.name)

# Define confidence bin breaks
conf_breaks <- c(0.2, 0.5, 0.75)

# Define weights for each break
break_weights <- c(0.2, 0.3, 0.5)
sum(break_weights)

# Number of breaks
nbreaks <- length(conf_breaks)
nbreaks 

# add a column for confidence breaks 
classif_weighted <- classif_common |> 
  # Break weights
  mutate(Weight = case_when(confidence <= conf_breaks[2] ~ break_weights[1],
                            confidence > conf_breaks[2] & confidence <= conf_breaks[3] ~ break_weights[2],
                            confidence > conf_breaks[3] ~ break_weights[3],
                            TRUE ~ NA)) |> 
  # Remove Bird detecctions over the minimum confidence
  filter(taxonomic.group == "Amphibia" | confidence >= min_conf)

# View
count(classif_weighted, common.name, Weight) |> print(n = Inf)
classif_weighted |> filter(is.na(Weight)) |> select(common.name, confidence)
glimpse(classif_weighted)

################################################################################################
# 2) Select random stratified rows to validate from across difference confidence levels
################################################################################################

# 2.1) Make folders to store the recordings to validate ------------------------

# Create directories for each common.name ----
# NOTE: This will erase all audio files currently in the there ----
for(s in 1:length(species_list)){

  # Define a common.name
  sp_file <- species_list[s]
  
  # Transform the common.name name into a file name
  sp_file <- str_remove_all(sp_file, "'")
  sp_file <- str_replace_all(sp_file, " ", "_")
  sp_file <- str_replace_all(sp_file, "-", "_")
  
  # Path to the folder containing that common.name audio
  sp_folder <- paste0(output_dir, "/", sp_file)
  
  # Clear the previous version of the folder 
  if (dir.exists(sp_folder)) {
    unlink(sp_folder, recursive = TRUE)
  }
  
  # Create a new folder for each common.name
  dir.create(path = sp_folder, recursive = TRUE)
}

# 2.2) Prepare to subsample ----------------------------------------------------

# Define how many sounds I want to validate 
n_sample <- 75

# Define the rows to validate
class_to_valid <- classif_weighted |>
  # Arrange in a useful order
  arrange(plot, date, start.sec) |> 
  # Add a column for whether or not each row is a true positive
  mutate(
    true.positive = NA,
    new.audio.file = NA,
    other.sp1 = NA,
    other.sp2 = NA,
    other.sp3 = NA,
    other.sp4 = NA,
    other.sp5 = NA
         ) |>
  # Prepare date and time for the file reader
  mutate(date = str_remove_all(string =  as.character(date), pattern = "-")) |>
  # Group  by common.name and site
  group_by(common.name) |>
  # Select random classifications to validate
  slice_sample(n = n_sample, replace = FALSE, weight_by = Weight) |>
  ungroup() |> 
  # Resample down to the same number for each species
  group_by(common.name) |> 
  slice_sample(n = n_sample, replace = FALSE) |> 
  ungroup() |> 
  select(-Weight)

# Number of validations per species and ARU
class_to_valid |>
  count(common.name, plot) |>
  arrange(common.name, plot) |>
  print(n = Inf)

# Number of validations by species 
class_to_valid |>
  count(common.name) |>
  print(n = Inf)

# Total number to validate
nrow(class_to_valid)

# Number of sites with at least one validations by species
class_to_valid |>
  count(plot, common.name) |>
  count(common.name) |>
  print(n = Inf)

# Start a common.name counter
common.name_count <- 0

#Define the number of common.name 
n_common.name <- length(species_list)

#View
glimpse(class_to_valid)
# Historgrams of confidence scores by species
# class_to_valid |> 
#   ggplot()+
#   geom_histogram(aes(x = confidence), fill = "lightblue") +
#   theme_classic() +
#   facet_wrap(~common.name)

# 2.3) Subsampling loop --------------------------------------------------------
  
# Loop over the files I need to validate and convert them to wav
for(i in 1:nrow(class_to_valid)){

  # Define and reset a counter for numbered files from the same recording 
  rec_count <- 1
  rec_count_pad <- str_pad(rec_count, width = 2, pad = "0")
  
  # pull out some information from the recording
  aru_id <- class_to_valid$plot[i]
  aru_file <- class_to_valid$audio.file[i]
  date <- class_to_valid$date[i]
  conf_val_tmp1 <- as.character(round(class_to_valid$confidence[i], 2))
  conf_val_tmp2 <- ifelse(conf_val_tmp1 == "1", "0.99", conf_val_tmp1)
  conf_val <- str_pad(conf_val_tmp2, , width = 4, pad = "0", side = "right")
  plot_id <- class_to_valid$plot[i]

  # Start time 
  start_sec_tmp <- class_to_valid$start.sec[i]
  start_sec <- ifelse(start_sec_tmp == 0, 0, start_sec_tmp - 1)
  # End time (note the 5 second length)
  end_sec_tmp <- start_sec + 5
  end_sec <- ifelse(end_sec_tmp >= 3600, 3600, end_sec_tmp)
  sp_file <- class_to_valid$common.name[i]
  
  # Transform the common.name name into a file name
  sp_file <- str_remove_all(sp_file, "'")
  sp_file <- str_replace_all(sp_file, " ", "_")
  sp_file <- str_replace_all(sp_file, "-", "_")

 # Read in the audio file
  wav <- readWave(
    aru_file,
    from = start_sec,
    to = end_sec,
    units = "seconds",
    header = FALSE
    )
  
  # Rename the file 
  new_wav_name <- paste0(
    conf_val, "_",
    plot_id, 
    "_S", start_sec+1,
    "_E", end_sec-1,
    "_R", rec_count_pad,
    ".wav"
    )
  
  # Output destination for the new wav
  new_wav_path <- path(output_dir, sp_file, new_wav_name)
  
  # Check if that file exists 
  while(file.exists(new_wav_path)) {
    # Increase the recording counter until it's a new file name
    rec_count <- rec_count + 1
    rec_count_pad <- str_pad(rec_count, width = 2, pad = "0")
    # Rename the file
    new_wav_path <- path(output_dir, sp_file, 
                         paste0(
                           conf_val, "_",
                           plot_id, "_",
                           date,
                           "_S", start_sec+1,
                           "_E", end_sec-1,
                           "_R", rec_count_pad,
                           ".wav"
                         ))
  }       
  
  # Save the new wav
  writeWave(wav, new_wav_path)
  
  # Link the name of the new file to the data
  class_to_valid$new.audio.file[i] <- new_wav_path
  
  # After finishing each common.name 
  if(i %% n_sample == 0){
    # Increase the common.name counter 
    common.name_count <- common.name_count + 1
    # Reset the recording counter 
    # Let me know
    message("Created 5s recordings to validate for ", class_to_valid$common.name[i], 
            " 🐦🐸. common.name ", common.name_count, " out of ", n_common.name)
  }
  
}

# 2.5) View and save results --------------------------------------------------

# View 
glimpse(class_to_valid)
class_to_valid |> count(common.name)
  
# Save as a .csv
class_to_valid |>
  arrange(common.name) |>
  rowid_to_column() |>
  # Save as a csv
  write_csv(path(output_dir, output_summary_file))
# Done :)


