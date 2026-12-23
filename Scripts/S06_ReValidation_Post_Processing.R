# ################################################################################
# Title: BirdNET post secondary validation processing for custom Shiny app
# BirdNet R workflow, Script 6
# Author: Will Harrod
# Date Created: 2026-12-23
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

# Set Seed and working directory
set.seed(27606)

# 1.2) File directories (Change these for your device) -------------------------

# Path to the BirdNet validations
valid_dir <- "/home/will/NCSU/Data/BirdNet_Validations/MinConf_025_BN_V3_2026_ReValidation"

# 1.3) Subset the audio summaries ----------------------------------------------

# Read in the BirdNet output
bn_post_val <-  read_csv("Data/birdnet_output_conf_filtered.csv")
glimpse(bn_post_val)

# Read in the validations 
revalid_raw <- read_csv(path(valid_dir, "bn_revalidations_2026_v3.csv"))
glimpse(revalid_raw)

################################################################################
# 2) Clean and combine datasets ################################################
################################################################################

# Find the species, plot, date combinations that were false positives
fp_combos <- revalid_raw |>
  filter(true.positive == 0) |> 
  select(common.name, plot, date, hour, start.sec) |> 
  mutate(drop = TRUE)
fp_combos |> print(n = Inf)

# Combine these
bn_final <- bn_post_val |> 
  left_join(fp_combos, by = c("common.name", "plot", "date", "hour", "start.sec")) |> 
  filter(is.na(drop)) |> 
  select(-drop)
glimpse(bn_final)

# Save
write_csv(bn_final, "Data/bn_output_final_2026.csv")

################################################################################
# 3) Prepare the data for spOccupancy ##########################################
################################################################################

# Make the final species list
sp_ls <- bn_final |> 
  distinct(Species) |> 
  arrange(Species) |> 
  pull(Species)
sp_ls

# 2.1) prepare detection matrix framework --------------------------------------
# Survey window: 1 day

# View the detection Data
glimpse(bn_final)

# Find the missing surveys
vst_dates <- bn_final |> 
  filter(Plot != "IF10" & Date >= start_date) |> 
  group_by(Plot) |> 
  reframe(
    Plot, 
    Plot.Type,
    Date,
    Start.Date = min(Date),
    End.Date = max(Date)
  ) |> 
  distinct() |> 
  mutate(Surveyed = 1)
# View
glimpse(vst_dates)

# All dates in order at a specific plot
check_plot <- "IF01"
vst_dates |> 
  filter(Plot == check_plot) |> 
  arrange(Date) |> 
  print(n = Inf)

# Make a dataframe of all dates where each ARU was in the field (including those where it was turned off)
all_dpy_dts <- vst_dates |> 
  distinct(Plot, Plot.Type, Start.Date, End.Date) |> 
  rowwise() |>
  mutate(Date = list(seq(Start.Date, End.Date, by = "1 day"))) |> 
  unnest(Date) |> 
  mutate(Date.Index = as.numeric(as.factor(Date))) 
# View
glimpse(all_dpy_dts)

# Combine the data frames and see how many days each site was surveyed for 
date_idnx <- all_dpy_dts |> 
  left_join(vst_dates, by =c("Plot", "Plot.Type", "Date", "Start.Date", "End.Date")) |> 
  mutate(Surveyed = replace_na(Surveyed, 0)) |> 
  select(-Start.Date, - End.Date) |> 
  arrange(Plot, Date)

# View
glimpse(date_idnx)

# All dates in order at a specific site again
date_idnx |> 
  filter(Plot == check_plot) |> 
  arrange(Date) |> 
  print(n = Inf)

# Widen the detection data
dct_wide <-  dct_mod |>
  mutate(Occupied = 1,
         Species = str_remove_all(Species, "'"),
         Species = str_replace_all(Species, " ", "."),
         Species = str_replace_all(Species, "-", ".")) |>
  select(Plot, Date, Species, Occupied) |>
  distinct() |>
  pivot_wider(names_from = Species, values_from = Occupied) |>
  mutate(Plot = factor(Plot)) |> 
  arrange(Plot, Date)

# View
glimpse(dct_wide)

# Combine to see whether each species was at that plot during that visit
dct_vst_na <- date_idnx |>
  # Switch categories to factors
  mutate(Plot = factor(Plot),
         Plot.Index = as.numeric(Plot),
         Plot.Type = factor(Plot.Type, levels = c("IF", "RE", "TO"))) |>
  select(Plot, Plot.Type, Plot.Index, Date, Date.Index, Surveyed) |> 
  left_join(dct_wide, by = c("Plot", "Date"))
glimpse(dct_vst_na)

# Turn zeros to NA's after the maximum number of recordings
dct_vst <-  dct_vst_na |>
  mutate(across(.cols = 5:ncol(dct_vst_na), .fns = ~ case_when(Surveyed == 1 ~ replace_na(., 0), TRUE ~ NA))) |>
  select(1:6, sort(names(dct_vst_na)[7:ncol(dct_vst_na)]))
# View
glimpse(dct_vst)
# View all species_detected at a specific site again
dct_vst |>
  select(Plot, Date, Surveyed, Eastern.Towhee, Hooded.Warbler, Field.Sparrow) |>
  filter(Plot == check_plot) |>
  arrange(Date) |>
  print(n = Inf)

# 2.2) Set up detection matrix dimensions ----------------------------------------------

# List the plots
plts <- vst_dates |> distinct(Plot) |> pull(Plot)
plts

# List the number of sites
n_plts <- length(plts)
n_plts

# List thle number of visits by plot
vst_count <- dct_vst |> 
  filter(Surveyed == 1) |> 
  group_by(Plot) |> 
  reframe(Plot, n.Visits = length(unique(Date))) |> 
  distinct() 
vst_count |> print(n = Inf)

# List the maximum number of dates
n_dates_max <- max(vst_count$n.Visits)
n_dates_max

# List the number of species 
n_sp <- length(sp_ls)
n_sp

# Plot level information 
plt_info <- vst_dates |> 
  distinct(Plot, Plot.Type) |> 
  left_join(vst_count, by = "Plot") |> # effort
  mutate(
    Plot.Type = factor(Plot.Type, levels = c("IF", "RE", "TO")),
    Plot.Index = as.numeric(factor(Plot))
  )  
plt_info

# List of plot types
plt_trts <- plt_info |> 
  mutate(Effort = scale(n.Visits)[,1]) |>  
  select(Plot.Type, Plot, Effort, n.Visits)
plt_trts

# Scaled date
dates_scl <- dct_vst |> 
  select(Plot, Date.Index, Surveyed) |> 
  mutate(Date.Index.scl = scale(Date.Index)[,1]) 
# View
glimpse(dates_scl)

# Number of plot types
n_trts <- length(unique(plt_trts))
n_trts

# Detection array storage object
dct_mtx <- array(data = NA, dim = c(n_sp, n_plts, n_dates_max))
str(dct_mtx)

# Date storage object
day_mtx <- matrix(data = NA_integer_, nrow = n_plts, ncol = n_dates_max)
str(day_mtx)

# 2.3) Fill in detection ----------------------------------------------

# View again
glimpse(dct_vst)

# Loop over the matrix and fill in for each species
for(s in 1:n_sp){
  
  # Pick a single species
  sp <- sp_ls[s]
  
  # Loop over plots 
  for(i in 1:n_plts){
    
    # Pick a plot
    plt <-  plts[i]
    
    # Find out how long that plot was surveyed
    svy_cnt_plt <- plt_info |> 
      filter(Plot.Index == i) |> 
      pull(n.Visits)
    
    # Filter detentions to a single species at a single plot
    dct_sp_plt <- dct_vst |> 
      filter(Plot.Index == i & Surveyed == 1) |> 
      select(any_of(sp)) |> 
      pull(1)
    
    # Assign them to the appropriate portion of the detection matrix
    dct_mtx[s, i, 1:svy_cnt_plt] <- dct_sp_plt
    
    # Pull out the dates
    day_plt <- dates_scl |> 
      filter(Plot == plt & !is.na(Date.Index.scl) & Surveyed == 1) |> 
      pull(Date.Index.scl)
    
    # Assign these to a covatiate matrix
    day_mtx[i, 1:svy_cnt_plt] <- day_plt
    
  }
  
  # Message after each species
  message("Finsihed converting ", sp, " audio data into a detection matrix")
}

# Add row names
dimnames(dct_mtx)[[1]] <- sp_ls

# View
dct_mtx[1, ,]
str(dct_mtx)
day_mtx

# Collapse detection histories for occupancy priors
occupied <- apply(dct_mtx, c(1, 2), function(x) {
  if (all(is.na(x))) 0 else max(x, na.rm = TRUE)
})
occupied

# Combine site covs as a matrix 
occ_covs <- plt_info |> 
  mutate(Effort = scale(n.Visits)[, 1]) |> 
  select(Plot.Type, Effort) |> 
  as.data.frame()

# Combine detection covs as a list
det_covs <- list(
  date = day_mtx
)
det_covs

# 2.4) Save the datasets -------------------------------------------------------