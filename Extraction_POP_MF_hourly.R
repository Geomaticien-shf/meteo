###################################################################
############### Extraction of hourly weather data #################
###################################################################




## function ####

Extraction_POP_MF_hourly <- function(URL_data_hourly, POP_sites_MF, POP_obs){
  
  
  ##################
  # Description ####
  ##################
  
  # This function extracts the closest hourly weather data available from each POP observation provided. Only run for observations made after 2019.
  
  # This function return a dataframe combining POP_obs and weather data. 
  
  
  ################
  # Arguments ####
  ################
  
  # URL_data_hourly : a dataframe providing IDs of the hourly weather data used to call APIs requests
  
  # POP_sites_MF : a dataframe returned by the CORR_POP_sites_MF_MF function. It contain information about the POP sites and the nearest MF stations. 
     # Must contain at least :
      # - "id" that indicate the place of observation
      # - "code_dep" which provides the department number where the site is located
      # the ids, names and distance of the first three nearest stations ("id_1", "nom_1", "dist_1" etc.)
  
  # POP_obs : A dataframe obtained from Geonature containing observations made under POP protocols. 
     # will be cleaned with this function to only keep observations made since 2020
     # Must contain at least three columns named :
      # - "id" which indicates the place of observation
      # - "date_passage" which provides the date of the observation in YYYY-MM-DD format
      # - "heure_debut" which provides the hour of the beginning of the observation in HH-MM
  
  
  ############
  # Value ####
  ############
  
  # A dataframe compiling daily weather data for each observation provided. 
   # All temperature-related variables (beginning with "T") are converted in °K.
   # For details about returned weather variables see: https://www.data.gouv.fr/datasets/donnees-climatologiques-de-base-horaires
   # "Dist" is the distance from the weather station used for data extraction (in m)
   # "Station" corresponds to the station used for extraction
  
  
  # Packages ####
  requiredPackages <-  c('lubridate', 'httr', 'cli')
  for(p in requiredPackages){
    if(!require(p,character.only = TRUE)) install.packages(p)
    library(p,character.only = TRUE)
  }
  
  
  # Data manipulation ####
  POP_obs <- POP_obs[POP_obs$date_passage >= 2020,]
  col_POP_obs <- ncol(POP_obs)
  POP_obs <- merge(POP_obs,  
                   POP_sites_MF[,c("id", "code_dep", "id_1", "nom_1", "dist_1", "id_2", "nom_2", "dist_2", "id_3", "nom_3", "dist_3")], 
                   by = "id")
  
  POP_obs$code_dep <- sprintf("%02d", POP_obs$code_dep)
  
  POP_obs$datetime <- as.POSIXct(strptime(paste(POP_obs$date_passage, POP_obs$heure_debut),"%Y-%m-%d %H:%M"))   
  POP_obs <- POP_obs[!is.na(POP_obs$datetime),] # only keep observations with hour
  
  # Loop to merge IDs with the API request URLs ####
  period <- NA
  
  cli_progress_bar("Building APIs", 
                   total = nrow(POP_obs),  
                   clear = F, 
                   format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} [{cli::pb_elapsed_clock}] | ETA: {cli::pb_eta}")
  
  for (i in 1:nrow(POP_obs)){
    cli_progress_update()
    if(year(POP_obs$datetime)[i] <= year(Sys.Date())-2){
      period[i] <- "2020-2024"
    }
    else{
      period[i] <- "2025-2026"
    }
    POP_obs$code_URL_1[i] <- paste("HOR_departement_", substr(POP_obs$id_1[i], 1, 2), 
                                   "_periode_", period, sep = "")[i]
    POP_obs$code_URL_2[i] <- paste("HOR_departement_", substr(POP_obs$id_2[i], 1, 2), 
                                   "_periode_", period, sep = "")[i]
    POP_obs$code_URL_3[i] <- paste("HOR_departement_", substr(POP_obs$id_3[i], 1, 2), 
                                   "_periode_", period, sep = "")[i]
    POP_obs$URL_1[i] <- URL_data[URL_data$title == POP_obs$code_URL_1[i], 1]
    POP_obs$URL_2[i] <- URL_data[URL_data$title == POP_obs$code_URL_2[i], 1]
    POP_obs$URL_3[i] <- URL_data[URL_data$title == POP_obs$code_URL_3[i], 1]
    
  }
  

  
  # Formating for extractions ####
  list_extraction <- list()
  
  for (i in 1:1){
    list_extraction[[i]] <- GET(url =
                                  paste("https://tabular-api.data.gouv.fr/api/resources/",
                                        POP_obs$URL_1,
                                        "/data/csv/?page=1&page_size=20&AAAAMMJJHH__exact=", format(POP_obs$datetime, format = "%Y%m%d%H"),
                                        "&NUM_POSTE__exact=", POP_obs$id_1,
                                        sep = "")[i])
  }  
  
  POP_obs_completed <- data.frame(matrix(ncol = ncol(POP_obs)+ ncol(read.csv(text = content(list_extraction[[1]], 
                                                                                            'text',
                                                                                            encoding = "UTF-8"))[c(1:9, 44:45, 48:57, 174:177)]),
                                         nrow = nrow(POP_obs)))
  
  colnames(POP_obs_completed) <- c(colnames(POP_obs),
                                   colnames(read.csv(text = content(list_extraction[[i]], 
                                                                    'text',
                                                                    encoding = "UTF-8")))[c(1:9, 44:45, 48:57, 174:177)])
  
  remove(list_extraction)
  
  
  # Loop to extract the MF data ####
  list_extraction <- list()
  
  cli_progress_bar("Extraction of MF hourly data", 
                   clear = F, 
                   total = nrow(POP_obs_completed),  format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} [{cli::pb_elapsed_clock}] | ETA: {cli::pb_eta}")
  
  for (i in 1:nrow(POP_obs_completed)){
    try({
      if ((i %% 100) == 0) {
        Sys.sleep(1)
      }
      cli_progress_update()
      list_extraction[[i]] <- content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/",
                                                      POP_obs$URL_1,
                                                      "/data/csv/?page=1&page_size=20&AAAAMMJJHH__exact=",
                                                      format(POP_obs$datetime,
                                                             format = "%Y%m%d%H"),
                                                      "&NUM_POSTE__exact=",
                                                      POP_obs$id_1,
                                                      sep = "")[i]), 'text', encoding = "UTF-8")
      
      if (list_extraction[[i]] == "\n\n"){
        list_extraction[[i]] <- content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/",
                                                        POP_obs$URL_2,
                                                        "/data/csv/?page=1&page_size=20&AAAAMMJJHH__exact=",
                                                        format(POP_obs$datetime,
                                                               format = "%Y%m%d%H"),
                                                        "&NUM_POSTE__exact=",
                                                        POP_obs$id_2,
                                                        sep = "")[i]), 'text', encoding = "UTF-8")
      }
      POP_obs_completed[i,] <- cbind(POP_obs[i,], read.csv(text = list_extraction[[i]])[c(1:9, 44:45, 48:57, 174:177)])
      
      if(is.na(POP_obs_completed$TN[i])){
        POP_obs_completed[i,] <- cbind(POP_obs[i,], read.csv(text = content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/", 
                                                                                            POP_obs$URL_3, 
                                                                                            "/data/csv/?page=1&page_size=20&AAAAMMJJHH__exact=", 
                                                                                            format(POP_obs$datetime, format = "%Y%m%d%H"), 
                                                                                            "&NUM_POSTE__exact=", POP_obs$id_3, sep = "")[i]), 
                                                                            'text', encoding = "UTF-8"))[c(1:9, 44:45, 48:57, 174:177)])
      }
    }, silent = TRUE)
    # 
    POP_obs_completed[i,ncol(POP_obs)+10] <- as.numeric(POP_obs_completed[i,ncol(POP_obs)+10])+273.15       
    POP_obs_completed[i,ncol(POP_obs)+12] <- as.numeric(POP_obs_completed[i,ncol(POP_obs)+12])+273.15       
    POP_obs_completed[i,ncol(POP_obs)+16] <- as.numeric(POP_obs_completed[i,ncol(POP_obs)+16])+273.15       
    # 
  } 
  
  
  # Loop to extract station informations ####
  cli_progress_bar("Nearest MF station", 
                   clear = F, 
                   total = nrow(POP_obs_completed),
                   format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} [{cli::pb_elapsed_clock}] | ETA: {cli::pb_eta}")
  
  for (i in 1:nrow(POP_obs_completed)){
    try({
      if ((i %% 100) == 0) {
        Sys.sleep(1)
      }
      cli_progress_update()
      POP_obs_completed$Dist[i] <- c(POP_obs_completed$dist_1[i][isTRUE(POP_obs_completed$NUM_POSTE[i] == as.numeric(POP_obs_completed$id_1[i]))], 
                                     POP_obs_completed$dist_2[i][isTRUE(POP_obs_completed$NUM_POSTE[i] == as.numeric(POP_obs_completed$id_2[i]))], 
                                     POP_obs_completed$dist_3[i][isTRUE(POP_obs_completed$NUM_POSTE[i] == as.numeric(POP_obs_completed$id_3[i]))])
      
      
      
      POP_obs_completed$station[i] <- c("Station_1"[isTRUE(POP_obs_completed$NUM_POSTE[i] == as.numeric(POP_obs_completed$id_1[i]))],
                                        "Station_2"[isTRUE(POP_obs_completed$NUM_POSTE[i] == as.numeric(POP_obs_completed$id_2[i]))],
                                        "Station_3"[isTRUE(POP_obs_completed$NUM_POSTE[i] == as.numeric(POP_obs_completed$id_3[i]))])
    }, silent = TRUE)
  }
  
  POP_obs_completed <- POP_obs_completed[,-c((ncol(POP_obs)-5): ncol(POP_obs))]   
  POP_obs_completed <- POP_obs_completed[,c(1:col_POP_obs, (ncol(POP_obs_completed)-16):ncol(POP_obs_completed))]   
  
}



##############
# Example ####
##############
# 
# setwd("~/")
# 
# 
# # Loading data  
# URL_data <- read.csv("liens-datagouv-meteo_horaire.csv", sep = ",")[,c("id", "title")]
# 
# POP_sites_MF <- read.csv("POP_sites_MF.csv", 
#                          colClasses = c(id_1 = "character", 
#                                         id_2 = "character", 
#                                         id_3 = "character"))[,c("id", "code_dep", "id_1", "nom_1", "dist_1", "id_2", "nom_2", "dist_2", "id_3", "nom_3", "dist_3")] # the object return by the function "CORR_POP_sites_MF_MF"
# 
# POP_obs<- read.csv("20251215_donnees_hdf.csv", sep =";")[,c("id", "uuid_observation","date_passage", "heure_debut")]
# 
# 
# 
# # run
# MF_hourly <- Extraction_POP_MF_hourly(URL_data = URL_data, POP_sites_MF = POP_sites_MF, POP_obs = POP_obs)
# MF_hourly
