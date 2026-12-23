# ##############################################################################
# Title: Occupancy modeling using spOccupancy
# BirdNet R workflow, Script 6 
# Author: Will Harrod
# Date Created: 2026-05-29
################################################################################

################################################################################
# 1) Prep ######################################################################
################################################################################

# 1.1) Add packages and data ---------------------------------------------------

# Clear environments
rm(list = ls())

# Load Packages
library(tidyverse)
library(spOccupancy)
library(fs)

# Set Seed
set.seed(27606)

# 1.2) File directories (Change these for your device) -------------------------

# Directory where the validation summaries are held
csv_dir <-  "/home/will/NCSU/R_Code/BirdNet_GUI/Data"

# Start Date for the bird surveys
start_date <- ymd("2026-05-01")

# 1.3) Add the filtered BirdNET detections and other data ----------------------

# Add the birdnet validation summary data 
dct_raw <-  read_csv(path(csv_dir, "preliminary_BirdNET_Results.csv"))
# View
glimpse(dct_raw)
#counts by species
dct_raw |> count(Species)


################################################################################
# 2) Last round of data cleaning ##################################
################################################################################

# 2.1) Bundle Data -------------------------------------------------------------

# Bundle the data 
dat_lst <- list(
  y = dct_mtx,
  occ.covs = occ_covs,
  det.covs = det_covs
)
dat_lst

# Define inits 
inits <- list(
  alpha.comm = 0,
  beta.comm = 0,
  alpha = 0,
  beta = 0, 
  tau.sq.beta = 1, 
  tau.sq.alpha = 1,
  z = occupied
)
inits

# Define priors
priors <- list(
  beta.comm.normal = list(mean = 0, var = 2.72),
  alpha.comm.normal = list(mean = 0, var = 2.72), 
  tau.sq.beta.ig = list(a = 0.1, b = 0.1), 
  tau.sq.alpha.ig = list(a = 0.1, b = 0.1)
)

# MCMC parameters
n_sample <- 20000
n_rprt <- n_sample/2
n_burn <- n_sample/2
n_thin <-  125
n_chains <- 3

# How many samples per chain?
(n_sample - n_burn) / n_thin

# Model formulas 
occ_formu <- ~ factor(Plot.Type) 
det_formu <- ~ date + I(date^2)


################################################################################
# 3) run spOccupancy ###########################################################
################################################################################

# Directory for the model output
mcmc_dir <- "/home/will/NCSU/Model_Outputs"

# 3.2) Run the model -----------------------------------------------------------

# Run the model
aru_occ_mod1 <- msPGOcc(
  occ.formula = occ_formu,  # Occupancy Formula
  det.formula = det_formu,  # Detection formula
  data = dat_lst,           # Data
  inits = inits,            # Initial Values
  priors = priors,          # Priors
  verbose = TRUE,           # Display messages
  n.samples = n_sample,
  n.report = n_rprt,
  n.burn = n_burn,
  n.thin = n_thin,
  n.chains = n_chains,
  n.omp.threads = 4
)

# Make sure all is good
summary(aru_occ_mod1)

# Save the Model summary
saveRDS(aru_occ_mod1, path(mcmc_dir, "aru_occ_mod1.rds"))
