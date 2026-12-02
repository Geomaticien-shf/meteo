###################################################################
###################### CHELSA data extraction #####################
###################################################################


## function ####

Extraction_POP_CHELSA <- function(POP_obs_completed, POP_sites){


  ##################
  # Description ####
  ##################

  # This function extracts daily meteorological conditions from the CHELSA database.


  ################
  ## Arguments ###
  ################

  # POP_obs_completed: a dataframe obtained from Geonature containing observations made as part of POP protocols.
    # Must contain at least two columns:
      # - "id" which indicates the place of observation
      # - "date_passage" which provides the date of the observation at the YYYY-MM-DD format.

  # POP_sites : a dataframe compiling all POP sites.
  # Must contain at least three columns:
      # - "id" (that match with the id format of POP_obs_completed argument)
      # - "x_wgs" (in WGS84)
      # - "y_wgs" (in WGS84)


  ############
  # Value ####
  ############

  # The object returned with this function is a dataframe containing Daily Mean Near-Surface Air Temperature (tas, in K),
  # Daily Maximum Near-Surface Air Temperature (tasmax, in K),  Daily Minimum Near-Surface Air Temperature (tasmin, in K),
  # Precipitation (prec, in kg m-2 day-1), and Surface Downwelling Shortwave Flux in Air (rsds, in W m-2).
  # Please note that although "pr" is biais corrected and seems more suitable, this variable is not available after 2019 so we used here "prec".


  ############
  # Warnings #
  ############

  # Prerequisites for Windows :
  # To install the package Rchelsa R need GIT.
  # Please first install git.exe from https://git-scm.com/install/windows
  # Then provide the path in R options:
  #   “Tools” -> “Global Options” -> “Git / SVN” -> Provide Git executable directory


  # Packages ####
  requiredPackages <-  c('devtools','terra','cli', 'lubridate')
  for(p in requiredPackages){
    if(!require(p,character.only = TRUE)) install.packages(p)
    library(p,character.only = TRUE)
  }

  if(!require("Rchelsa",character.only = TRUE)) install_git("https://gitlabext.wsl.ch/karger/rchelsa.git")
  library("Rchelsa",character.only = TRUE)

  # Prerequisites for Linux :
  # Prefer the use of these packages
  #install.packages("remotes")
  #remotes::install_gitlab("karger/rchelsa", host = "https://gitlabext.wsl.ch")
  #library("Rchelsa",character.only = TRUE)
  #requiredPackages <-  c('terra','cli', 'lubridate')
  #for(p in requiredPackages){
  #  if(!require(p,character.only = TRUE)) install.packages(p)
  # library(p,character.only = TRUE)
  #}


  # Data manipulation ####
  POP_obs_completed <- merge(POP_obs_completed,  POP_sites, by = "id")


  # Loop CHELSA extraction ####
  cli_progress_bar(name = "CHELSA data extraction",
                   total = nrow(POP_obs_completed),
                   clear = F,
                   format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} [{cli::pb_elapsed_clock}] | ETA: {cli::pb_eta}")

  for(i in 1:nrow(POP_obs_completed)){
    cli_progress_update()

    POP_obs_completed$tas_chelsa[i] <- getChelsa("tas", coords = data.frame(lon = c(POP_obs_completed$x_wgs[i]),
                                                                            lat = c(POP_obs_completed$y_wgs[i])),
                                                 date = as_date(POP_obs_completed$date_passage[i]),
                                                 dataset = "chelsa-daily")[[2]]

    POP_obs_completed$tasmax_chelsa[i] <- getChelsa("tasmax", coords = data.frame(lon = c(POP_obs_completed$x_wgs[i]),
                                                                                  lat = c(POP_obs_completed$y_wgs[i])),
                                                    date = as_date(POP_obs_completed$date_passage[i]),
                                                    dataset = "chelsa-daily")[[2]]

    POP_obs_completed$tasmin_chelsa[i] <- getChelsa("tasmin", coords = data.frame(lon = c(POP_obs_completed$x_wgs[i]),
                                                                                  lat = c(POP_obs_completed$y_wgs[i])),
                                                    date = as_date(POP_obs_completed$date_passage[i]),
                                                    dataset = "chelsa-daily")[[2]]

    POP_obs_completed$prec_chelsa[i] <- getChelsa("prec", coords = data.frame(lon = c(POP_obs_completed$x_wgs[i]),
                                                                              lat = c(POP_obs_completed$y_wgs[i])),
                                                  date = as_date(POP_obs_completed$date_passage[i]),
                                                  dataset = "chelsa-daily")[[2]]

    POP_obs_completed$rsds_chelsa[i] <- getChelsa("rsds", coords = data.frame(lon = c(POP_obs_completed$x_wgs[i]),
                                                                              lat = c(POP_obs_completed$y_wgs[i])),
                                                  date = as_date(POP_obs_completed$date_passage[i]),
                                                  dataset = "chelsa-daily")[[2]]

    POP_obs_completed$tas_chelsa <- as.numeric(POP_obs_completed$tas_chelsa)
    POP_obs_completed$tasmax_chelsa <- as.numeric(POP_obs_completed$tasmax_chelsa)
    POP_obs_completed$tasmin_chelsa <- as.numeric(POP_obs_completed$tasmin_chelsa)
    POP_obs_completed$prec_chelsa <- as.numeric(POP_obs_completed$prec_chelsa)
    POP_obs_completed$rsds_chelsa <- as.numeric(POP_obs_completed$rsds_chelsa)
  }
  POP_obs_completed
  }



###############
## Example ####
###############
#
#setwd("~/")
#
## Loading data
#POP_obs_completed <- read.csv("20251215_donnees_hdf.csv", sep =";")[,c("id", "date_passage")]
#
#
#POP_sites <- read.csv("20251215_sites_hdf.csv", sep = ";")[,c("id", "x_wgs", "y_wgs")]
#
## run
#tb_CHELSA <- Extraction_POP_CHELSA(POP_obs_completed, POP_sites)
#tb_CHELSA
