# ################################################################################
# Title: Making a BirdNET species list
# BirdNet R workflow, Script 2 of 5
# Author: Will Harrod
# Date Created: 2026-05-01
# Credit to  the species list creator: 
# https://github.com/conormcmahon/birdnet_species_list_processing/blob/main/all_species_metadata.csv
################################################################################

################################################################################
# 1) Preparation ###############################################################
################################################################################

# Clear environments
rm(list = ls())

# Install packages 
# install.packages("tidyverse")

# Load packages
library(tidyverse)
library(birdnetR)
library(fs)

# Set Seed
set.seed(27606)

# Data directory
dat_dir <-  "/home/will/NCSU/R_Code/Timbermill_BirdNet/Data"

# Read in the total list of species
all_species <- read_csv(path(dat_dir, "BirdNET_V3_full_specieslist.csv")) |> 
  select(-ix)

# View the structure
glimpse(all_species)

# How many classes?
all_species %>% 
  count(taxon_group)

################################################################################
# 2) Decide on possible species ################################################
################################################################################

# 2.1) Odball sounds ----------------------------------------------------
all_other <- all_species %>% 
  filter(taxon_group %in% c("Anthropogenic", "Music", "Geophony", "Reptilia"))
print(all_other, n = Inf)

# List of possible weird sounds
psb_other_codes <- c(
  "Chainsaw", 
  "Motor vehicle", 
  "Gun", 
  "Sawing", 
  "Engine",
  "Power tools"
)

# filter to those values
psb_other <- all_other %>% 
  filter(common_name %in% psb_other_codes)
slice_head(psb_other, n = Inf)

# 2.2) Mammals -----------------------------------------------------------------

# View all the mammals?
all_mammals <- all_species %>% 
  filter(taxon_group == "Mammalia") 
all_mammals |> arrange(common_name) |> print(n = Inf)

# Define the possible mammals 
psb_mammal_codes <- c(
  "Domestic Dog",
  "Human"
)

# Filter the mammals to that list
psb_mammals <- all_mammals %>% 
  filter(common_name %in% psb_mammal_codes) %>% 
  arrange(common_name)
# View
slice_head(psb_mammals, n = length(psb_mammal_codes))

# 2.3) Anurans -----------------------------------------------------------------

# View all of the amphibians
all_frogs <- all_species %>% 
  filter(taxon_group == "Amphibia") %>% 
  arrange(common_name) 
print(all_frogs, n = Inf)
all_frogs |> arrange(scientific_name) |> print(n = Inf)

# List of possible frogs
psb_frog_codes <- c(
  "Southern Cricket Frog",
  "Fowler's Toad",
  "Oak Toad",
  "Southern Toad",
  "Cope's Gray Tree Frog",
  "Green Treefrog",
  "Pine Woods Tree Frog",
  "Squirrel Tree Frog",               
  "Eastern Narrow-mouthed Toad",
  "American Bullfrog", 
  "North American Green Frog", 
  "Pickerel Frog", 
  "Southern Leopard Frog",
  "Brimley's Chorus Frog", 
  "Spring Peeper", 
  "Upland Chorus Frog",
  "Little Grass Frog"
)

# Filter the data frame to only those frogs
psb_frogs <- all_frogs %>% 
  filter(common_name %in% psb_frog_codes) %>% 
  arrange(scientific_name)

# Anything missing?
psb_frog_codes[!psb_frog_codes %in% psb_frogs$common_name]

# View
slice_head(psb_frogs, n = Inf)

# 2.4) Birds -------------------------------------------------------------------

# How many birds?
all_birds <- all_species %>% 
  filter(taxon_group == "Aves") 
nrow(all_birds)
all_birds |>  arrange(common_name) |> print(n = Inf)

# Coords for timbermill
lat <- 36.159651
long <- -76.598058

# define a week (April 22nd)
week <- 20

########################### Comment out ########################################
# # load the meta model
# meta_model <- birdnet_model_meta("v2.4")
# 
# # What bird species are possible?
# # Predict species occurrence during the average week of the audio recording
# pred_birds <- predict_species_at_location_and_time(meta_model,
#                                                          latitude = lat,
#                                                          longitude = long,
#                                                           week = week) %>%
#   arrange(-confidence)
# 
# # View
# pred_birds
# pred_birds$label
########################### Comment out ########################################

# List of possible birds 
psb_bird_codes <- c(
  "Acadian Flycatcher",
  "American Goldfinch",
  "American Robin",
  "Black-and-white Warbler",
  "Blue Grosbeak",
  "Blue Jay",
  "Blue-grey Gnatcatcher",
  "Brown Thrasher",
  "Brown-headed Cowbird",
  "Brown-headed Nuthatch",
  "Carolina Chickadee",
  "Carolina Wren",
  "Chipping Sparrow",
  "Chuck-will's-widow",
  "Common Yellowthroat",
  "Downy Woodpecker",
  "Eastern Bluebird",
  "Eastern Kingbird",
  "Eastern Phoebe",
  "Eastern Towhee",
  "Eastern Whip-poor-will",
  "Eastern Wood Pewee",
  "Field Sparrow",
  "Grey Catbird",
  "Great Crested Flycatcher",
  "Hairy Woodpecker",
  "Hooded Warbler",
  "House Finch",
  "Indigo Bunting",
  "Louisiana Waterthrush",
  "Mourning Dove",
  "Northern Bobwhite",
  "Northern Cardinal",
  "Northern Flicker",
  "Northern House Wren",
  "Northern Mockingbird",
  "Northern Parula",
  "Orchard Oriole",
  "Ovenbird",
  "Pileated Woodpecker",
  "Pine Warbler",
  "Prairie Warbler",
  "Prothonotary Warbler",
  "Red-bellied Woodpecker",
  "Red-eyed Vireo",
  "Red-headed Woodpecker",
  "Ruby-throated Hummingbird",
  "Summer Tanager",
  "Swainson's Warbler",
  "Tufted Titmouse",
  "White-breasted Nuthatch",
  "White-eyed Vireo",
  "Wild Turkey",
  "Wood Thrush",
  "Yellow-billed Cuckoo",
  "Yellow-breasted Chat",
  "Yellow-throated Vireo",
  "Yellow-throated Warbler"
)

# Filter the full list 
psb_birds <- all_birds %>% 
  filter(common_name %in% psb_bird_codes) %>% 
  arrange(common_name)

# Anything missing?
psb_bird_codes[!psb_bird_codes %in% psb_birds$common_name]

# View
print(psb_birds, n = Inf)

# How many birds?
nrow(psb_birds)

################################################################################
# 3) Combine and save the data #################################################
################################################################################

# Combine the lists
psb_species <- bind_rows(psb_birds, psb_frogs, psb_mammals, psb_other)
# View
glimpse(psb_species)
psb_species %>% print(, n = Inf)

# Save the full list
write_csv(psb_species, path(dat_dir, "possible_species.csv"))

# Save the full codes
writeLines(psb_species$scientific_name, path(dat_dir, "possible_species.txt"))
