# ################################################################################
# Title: BirdNET post secondary validation processing for custom Shiny app
# BirdNet R workflow, Script 6
# Author: Will Harrod
# date Created: 2026-12-23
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

# Set Seed and working directory
set.seed(27606)

# 1.2) File directories (Change these for your device) -------------------------

# Path to the BirdNet validations
valid_dir <- "/home/will/NCSU/Data/BirdNet_Validations/MinConf_025_BN_V3_2026_ReValidation"

# 1.3) Subset the audio summaries ----------------------------------------------

# read in the raw birdnet output
bn_raw <- read_csv("Data/bn_naive_species_summary_3_0.csv")
glimpse(bn_raw)

# Read in the cleaned BirdNet output
bn_post_val <-  read_csv("Data/birdnet_output_conf_filtered.csv")
glimpse(bn_post_val)

# Read in the validations 
revalid_raw <- read_csv(path(valid_dir, "bn_revalidations_2026_v3.csv"))
glimpse(revalid_raw)

################################################################################
# 2) Clean and combine datasets ################################################
################################################################################

# List of species to remove
drop_sp <- c(
  "Domestic Dog",
  "Eastern Whip-poor-will"
)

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
  select(-drop) |> 
  filter(!common.name %in% drop_sp) 
glimpse(bn_final)

# Save
write_csv(bn_final, "Data/bn_output_final_2026.csv")

################################################################################
# 3) Prepare the data for spOccupancy ##########################################
################################################################################

# Make the final species list
sp_ls <- bn_final |> 
  distinct(common.name) |> 
  arrange(common.name) |> 
  pull(common.name)
sp_ls

# 2.1) initial prep ------------------------------------------------------------
# Survey window: 1 day

# View the raw detection Data
glimpse(bn_raw)

# Start date for the birds
bird_start_date <- ymd("20260501")

# Find the missing surveys
vst_dates <- bn_raw |> 
  filter(plot != "IF10") |> 
  group_by(plot) |> 
  reframe(
    plot, 
    plot.type,
    date,
    start.date = min(date),
    end.date = max(date)
  ) |> 
  distinct() |> 
  mutate(anuran.surveyed = 1)
# View
glimpse(vst_dates)

# All dates in order at a specific plot
check_plot <- "IF01"
vst_dates |> 
  filter(plot == check_plot) |> 
  arrange(date) |> 
  print(n = Inf)

# 2.2) deployment dates -----------------------------------------------------------

# Make a dataframe of all dates where each ARU was in the field (including those where it was turned off)
all_dpy_dts <- vst_dates |> 
  distinct(plot, plot.type, start.date, end.date) |> 
  rowwise() |>
  mutate(date = list(seq(start.date, end.date, by = "1 day"))) |> 
  unnest(date) |> 
  mutate(date.index = as.numeric(as.factor(date))) 
# View
glimpse(all_dpy_dts)

# What index do the bird surveys start at?
bird_survey_date_index <- all_dpy_dts |> 
  filter(date == bird_start_date) |> 
  distinct(date.index) |> 
  pull(date.index)
bird_survey_date_index

# Combine the data frames and see how many days each site was surveyed for 
date_idnx <- all_dpy_dts |> 
  left_join(vst_dates, by = c("plot", "plot.type", "date", "start.date", "end.date")) |> 
  mutate(
      anuran.survyed = replace_na(anuran.surveyed, 0),
      bird.surveyed = case_when(
      date >= bird_start_date ~ anuran.surveyed,
      date < bird_start_date ~ 0
                            )) |> 
  select(-start.date, - end.date) |> 
  arrange(plot, date)

# View
glimpse(date_idnx)

# All dates in order at a specific site again
date_idnx |> 
  filter(plot == check_plot) |> 
  arrange(date) |> 
  print(n = Inf)

# 2.3) detection matrices ------------------------------------------------------

# Widen the detection data
dct_wide <- bn_final |>
  arrange(taxonomic.group, common.name) |> 
  mutate(occupied = 1,
         common.name = str_replace_all(common.name, " ", "."),
         common.name = str_replace_all(common.name, "-", ".")) |>
  select(plot, date, common.name, occupied) |>
  distinct() |>
  pivot_wider(names_from = common.name, values_from = occupied) |>
  mutate(plot = factor(plot)) |> 
  arrange(plot, date)

# View
glimpse(dct_wide)

# Combine to see whether each species was at that plot during that visit
dct_vst_na <- date_idnx |>
  # Switch categories to factors
  mutate(plot = factor(plot),
         plot.Index = as.numeric(plot),
         plot.type = factor(plot.type, levels = c("IF", "RE", "TO"))) |>
  select(plot, plot.type, plot.Index, date, date.index, anuran.surveyed, bird.surveyed) |> 
  left_join(dct_wide, by = c("plot", "date"))
glimpse(dct_vst_na)

# renamed list of all species to filter the recordings
sp_info <- bn_final |> 
  distinct(common.name, taxonomic.group) |> 
  arrange(taxonomic.group, common.name) |> 
  mutate(
    sp.col.name = str_replace_all(common.name, " ", "."),
    sp.col.name = str_replace_all(sp.col.name, "-", ".")
  ) |> 
  mutate(taxonomic.group.fct = as.numeric(as.factor(taxonomic.group))) |> 
  select(common.name, sp.col.name, taxonomic.group, taxonomic.group.fct)
sp_info

# lists of birds and frogs 
anurans_ls <- sp_info |> filter(taxonomic.group == "Amphibia") |> pull(sp.col.name)
birds_ls <- sp_info |> filter(taxonomic.group == "Aves") |> pull(sp.col.name)
anurans_ls
birds_ls

# Turn zeros to NA's after the maximum number of recordings
dct_vst <-  dct_vst_na |>
  mutate(
    across(.cols = all_of(anurans_ls), .fns = ~ case_when(
    anuran.surveyed == 1 ~ replace_na(., 0), 
    TRUE ~ NA)),
    across(.cols = all_of(birds_ls), .fns = ~ case_when(
      bird.surveyed == 1 ~ replace_na(., 0), 
      TRUE ~ NA)),
    )
glimpse(dct_vst)

# View all species_detected at a specific site again
dct_vst |>
  select(plot, date, Eastern.Towhee, Hooded.Warbler, Field.Sparrow) |>
  filter(plot == check_plot) |>
  arrange(date) |>
  print(n = Inf)

# 2.4) Set up detection matrix dimensions ----------------------------------------------

# List the plots
plts <- vst_dates |> distinct(plot) |> pull(plot)
plts

# List the number of sites
n_plts <- length(plts)
n_plts

# List thle number of visits by plot
anuran_vst_count <- dct_vst |> 
  filter(anuran.surveyed == 1) |> 
  group_by(plot) |> 
  reframe(plot, n.anuran.visits = length(unique(date))) |> 
  distinct() 
vst_count <- dct_vst |> 
  filter(bird.surveyed == 1) |> 
  group_by(plot) |> 
  reframe(plot, n.bird.visits = length(unique(date))) |> 
  distinct() |> 
  right_join(anuran_vst_count, by = "plot")
vst_count |> print(n = Inf)

# List the maximum number of dates
n_dates_max <- max(vst_count$n.anuran.visits)
n_dates_max

# List the number of species 
n_sp <- length(sp_ls)
n_sp

# plot level information 
plt_info <- vst_dates |> 
  distinct(plot, plot.type) |> 
  left_join(vst_count, by = "plot") |>
  mutate(
    plot.type = factor(plot.type, levels = c("IF", "RE", "TO")),
    plot.Index = as.numeric(factor(plot))
  )  
plt_info

# List of plot types
plt_trts <- plt_info |> 
  mutate(
    anuran.effort = scale(n.anuran.visits)[,1],
    bird.effort = scale(n.bird.visits)[,1]
         ) |>  
  select(plot.type, plot, n.anuran.visits, n.bird.visits, anuran.effort, bird.effort)
plt_trts

# Scaled date
dates_scl <- dct_vst |> 
  select(plot, date.index, anuran.surveyed, bird.surveyed) |> 
  mutate(date.index.scl = scale(date.index)[,1]) 
# View
glimpse(dates_scl)

# Number of plot types
n_trts <- length(unique(plt_trts))
n_trts

# Detection array storage object
dct_mtx <- array(data = NA, dim = c(n_sp, n_plts, n_dates_max))
str(dct_mtx)

# date storage object
day_mtx <- matrix(data = NA_integer_, nrow = n_plts, ncol = n_dates_max)
str(day_mtx)

# 2.3) Fill in detection histories _--------------------------------------------

# View again
glimpse(dct_vst)

# Loop over the matrix and fill in for each species
for(s in 1:n_sp){

  # Pick a single species
  sp <- sp_info$common.name[s]
  sp_col <- sp_info$sp.col.name[s]
  
  # Loop over plots 
  for(i in 1:n_plts){

    # Pick a plot
    plt <-  plts[i]
    
    # Filter detentions to a single species at a single plot
    dct_sp_info <- dct_vst |> 
      filter(plot.Index == i) |> 
      select(any_of(sp_col), date.index) |> 
      drop_na(any_of(sp_col))
    
    # Pull the detection history and date info
    dct_sp_plt <- dct_sp_info |>  pull(any_of(sp_col))
    day_sp_plt <- dct_sp_info |>  pull(date.index)
    
    # How many surveys fir that species at that plot?
    n_vst_plt <- length(dct_sp_plt)
    
    # Assign them to the appropriate portion of the detection matrix
    dct_mtx[s, i, 1:n_vst_plt] <- dct_sp_plt
    
    # Pull out the dates
    day_plt <- dates_scl |> 
      filter(plot == plt & date.index %in% day_sp_plt) |> 
      pull(date.index.scl)
    
    # Assign these to a covatiate matrix
    day_mtx[i, 1:n_vst_plt] <- day_plt
    
  }
  
  # Message after each species
  message("Finsihed converting ", sp, " audio data into a detection matrix")
}

# Add row names
dimnames(dct_mtx)[[1]] <- sp_info$sp.col.name

# View
dct_mtx[1, ,]
str(dct_mtx)
day_mtx

# Collapse detection histories for occupancy priors
occupied <- apply(dct_mtx, c(1, 2), function(x) {
  if (all(is.na(x))) 0 else max(x, na.rm = TRUE)
})
occupied

# Species level covariates
spc_covs <- list(
  taxon.group = sp_info$taxonomic.group.fct
)
spc_covs

# Combine site covs as a matrix 
occ_covs <- plt_info |> 
  mutate(
    anuran.effort = scale(n.anuran.visits)[, 1],
    bird.effort = scale(n.bird.visits)[, 1]
    ) |> 
  select(plot.type, anuran.effort, bird.effort) |> 
  as.data.frame()
occ_covs

# Combine detection covs as a list
det_covs <- list(
  date = day_mtx
)
det_covs

# 2.4) Save the datasets -------------------------------------------------------

# Save eberything I'll need
write_rds(dct_mtx, "Data/bird_anuran_detection_history_2026.rds")
write_rds(occupied, "Data/occu_priors_2026.rds")
write_rds(spc_covs, "Data/spc_covs_2026.rds")
write_rds(occ_covs, "Data/occ_covs_2026.rds")
write_rds(det_covs, "Data/det_covs_2026.rds")
