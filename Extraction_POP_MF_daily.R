###################################################################
############### Extraction of daily weather data ##################
###################################################################


## function ####

Extraction_POP_MF_daily <- function(URL_data, POP_sites_MF, POP_obs){
  
  
  ##################
  # Description ####
  ##################
  
  # This function extracts the closest daily weather data available from each POP observation provided.
  
  # This function return a dataframe combining POP_obs and weather data. 
  
  
  ################
  # Arguments ####
  ################
  
  # URL_data : a dataframe which provides the IDs of the weather data, used to call APIs requests. 
    # Available here : https://www.data.gouv.fr/datasets/donnees-climatologiques-de-base-quotidiennes/community-resources
    # Be careful, this table contains some incorrect IDs, leading to the function to be interrupted. Prefer the repaired file in the Github.
    # Please contact us if there is any trouble. 
      # Must contain at least 2 columns :
      # - "id" 
      # - "title"
  
  # POP_sites_MF : a dataframe returned by the CORR_POP_sites_MF function. It contains information on the nearest MF stations and POP sites. 
    # Must contain at least 10 columns:
    # - "id" which provides the id of the observation site
    # - "code_dep" which provides the department number where the site is located
    # the ids, names and distance of the first three nearest stations ("id_1", "nom_1", "dist_1" etc.). These columns correspond to those created with CORR_POP_sites_MF.
  
  # POP_obs : A dataframe obtained from Geonature containing observations made under POP protocols. 
    # Must contain at least two columns named :
    # - "id" which provides the id of the observation site. Used to bind this argument to the previous one (in POP_sites_MF).
    # - "date_passage" which provides the date of the observation in YYYY-MM-DD format
  
  
  ############
  # Value ####
  ############
  
  # A dataframe compiling daily weather data for each observation provided. 
   # All temperature-related variables (beginning with "T") are converted in °K.
   # For details about returned weather variables see: https://www.data.gouv.fr/datasets/donnees-climatologiques-de-base-quotidiennes
   # "Dist" is the distance from the weather station used for data extraction (in m)
   # "Station" corresponds to the station used for extraction
  
  
  
  
  # Packages ####
  requiredPackages <-  c('lubridate', 'httr', 'cli')
  for(p in requiredPackages){
    if(!require(p,character.only = TRUE)) install.packages(p)
    library(p,character.only = TRUE)
  }
  
  # Data manipulation ####
  POP_obs <- merge(POP_obs,  
                   POP_sites_MF[,c("id", "code_dep", "id_1", "nom_1", "dist_1", "id_2", "nom_2", "dist_2", "id_3", "nom_3", "dist_3")], 
                   by = "id")
  
  POP_obs$code_dep <- sprintf("%02d", POP_obs$code_dep)
  
  POP_obs$date_passage <-  as_date(POP_obs$date_passage)
  
  
  # Loop to build the API request URLs ####
  period <- NA
  
  cli_progress_bar("Building APIs", 
                   total = nrow(POP_obs),  
                   clear = F, 
                   format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} [{cli::pb_elapsed_clock}] | ETA: {cli::pb_eta}")
  
  for (i in 1:nrow(POP_obs)){
    cli_progress_update()
    if(year(POP_obs$date_passage)[i] <= year(Sys.Date())-2){
      period[i] <- "1950-2024"
    }
    else{
      period[i] <- "2025-2026"
    }
    POP_obs$code_URL_1[i] <- paste("QUOT_departement_", substr(POP_obs$id_1[i], 1, 2), 
                                 "_periode_", period, "_RR-T-Vent", sep = "")[i]
    POP_obs$code_URL_2[i] <- paste("QUOT_departement_", substr(POP_obs$id_2[i], 1, 2), 
                                   "_periode_", period, "_RR-T-Vent", sep = "")[i]
    POP_obs$code_URL_3[i] <- paste("QUOT_departement_", substr(POP_obs$id_3[i], 1, 2), 
                                   "_periode_", period, "_RR-T-Vent", sep = "")[i]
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
                                        "/data/csv/?page=1&page_size=20&AAAAMMJJ__exact=", format(POP_obs$date_passage, format = "%Y%m%d"),
                                        "&NUM_POSTE__exact=", POP_obs$id_1,
                                        sep = "")[i])
  }  
  
  POP_obs_completed <- data.frame(matrix(ncol = ncol(POP_obs)+ ncol(read.csv(text = content(list_extraction[[1]], 
                                                                                            'text',
                                                                                            encoding = "UTF-8"))[c(1:21, 58:59)]),
                                         nrow = nrow(POP_obs)))
  
  colnames(POP_obs_completed) <- c(colnames(POP_obs),
                                   colnames(read.csv(text = content(list_extraction[[i]], 
                                                                    'text',
                                                                    encoding = "UTF-8"))[c(1:21, 58:59)]))
  
  remove(list_extraction)
  
  
  # Loop to extract the MF data ####
  list_extraction <- list()
  
  cli_progress_bar("MF data extraction RR-T-Vent", 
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
                                                      "/data/csv/?page=1&page_size=20&AAAAMMJJ__exact=",
                                                      format(POP_obs$date_passage,
                                                             format = "%Y%m%d"),
                                                      "&NUM_POSTE__exact=",
                                                      POP_obs$id_1,
                                                      sep = "")[i]), 'text', encoding = "UTF-8")
      
      if (list_extraction[[i]] == "\n\n"){
        list_extraction[[i]] <- content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/",
                                                        POP_obs$URL_2,
                                                        "/data/csv/?page=1&page_size=20&AAAAMMJJ__exact=",
                                                        format(POP_obs$date_passage,
                                                               format = "%Y%m%d"),
                                                        "&NUM_POSTE__exact=",
                                                        POP_obs$id_2,
                                                        sep = "")[i]), 'text', encoding = "UTF-8")
      }
      POP_obs_completed[i,] <- cbind(POP_obs[i,], read.csv(text = list_extraction[[i]])[c(1:21, 58:59)])
      
      if(is.na(POP_obs_completed$TN[i])){
        POP_obs_completed[i,] <- cbind(POP_obs[i,], read.csv(text = content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/", 
                                                                                            POP_obs$URL_3, 
                                                                                            "/data/csv/?page=1&page_size=20&AAAAMMJJ__exact=", 
                                                                                            format(POP_obs$date_passage, format = "%Y%m%d"), 
                                                                                            "&NUM_POSTE__exact=", POP_obs$id_3, sep = "")[i]), 
                                                                            'text', encoding = "UTF-8"))[c(1:21, 58:59)])
      }
      }, silent = TRUE)
    
    POP_obs_completed[i,ncol(POP_obs)+10] <- as.numeric(POP_obs_completed[i,ncol(POP_obs)+10])+273.15       
    POP_obs_completed[i,ncol(POP_obs)+14] <- as.numeric(POP_obs_completed[i,ncol(POP_obs)+14])+273.15       
    POP_obs_completed[i,ncol(POP_obs)+18] <- as.numeric(POP_obs_completed[i,ncol(POP_obs)+18])+273.15       
    POP_obs_completed[i,ncol(POP_obs)+20] <- as.numeric(POP_obs_completed[i,ncol(POP_obs)+20])+273.15 
    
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
  
  # Loop to complete with GLO ####
  
  list_extraction <- list()
  ##
  POP_obs_completed_GLO <- POP_obs_completed

  POP_obs_completed_GLO$GLOT <- NA
  POP_obs_completed_GLO$QGLOT <- NA
  
  cli_progress_bar("MF data extraction GLO", 
                   clear = F, 
                   total = nrow(POP_obs_completed_GLO),  
                   format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} [{cli::pb_elapsed_clock}] | ETA: {cli::pb_eta}")
  
  
  
  for(i in 1:nrow(POP_obs_completed_GLO)){
    try({
      if ((i %% 100) == 0) {
        Sys.sleep(1)
      }
      cli_progress_update()
      if (POP_obs_completed$station[i] == "Station_1"){
        POP_obs_completed_GLO[i,] <- cbind(POP_obs_completed[i,], read.csv(text = content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/",
                                                                                                          URL_data[URL_data$title == paste("QUOT_departement_", 
                                                                                                                                           substr(POP_obs_completed$id_1[i], 1, 2),
                                                                                                                                           "_periode_", period, "_autres-parametres", sep = "")[i], 1],
                                                                                                          "/data/csv/?page=1&page_size=20&AAAAMMJJ__exact=", 
                                                                                                          format(POP_obs$date_passage, format = "%Y%m%d"), 
                                                                                                          "&NUM_POSTE__exact=", POP_obs_completed$NUM_POSTE[i], sep = "")[1]), 
                                                                                          'text', encoding = "UTF-8"))[,c(16:17)])
      } else if (POP_obs_completed$station[i] == "Station_2"){
        POP_obs_completed_GLO[i,] <- cbind(POP_obs_completed[i,], read.csv(text = content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/", 
                                                                                                          URL_data[URL_data$title == paste("QUOT_departement_", 
                                                                                                                                           substr(POP_obs_completed$id_2[i], 1, 2),
                                                                                                                                           "_periode_", period, "_autres-parametres", sep = "")[i], 1],
                                                                                                          "/data/csv/?page=1&page_size=20&AAAAMMJJ__exact=", 
                                                                                                          format(POP_obs$date_passage, format = "%Y%m%d"), 
                                                                                                          "&NUM_POSTE__exact=", POP_obs_completed$NUM_POSTE[i], sep = "")[1]),
                                                                                          'text', encoding = "UTF-8"))[,c(16:17)])
      } else {
        POP_obs_completed_GLO[i,] <- cbind(POP_obs_completed[i,], read.csv(text = content(GET(url = paste("https://tabular-api.data.gouv.fr/api/resources/", 
                                                                                                          URL_data[URL_data$title == paste("QUOT_departement_", substr(POP_obs_completed$id_3[i], 1, 2),
                                                                                                                                           "_periode_", period, "_autres-parametres", sep = "")[i], 1],
                                                                                                          "/data/csv/?page=1&page_size=20&AAAAMMJJ__exact=", 
                                                                                                          format(POP_obs$date_passage, format = "%Y%m%d"), 
                                                                                                          "&NUM_POSTE__exact=", POP_obs_completed$NUM_POSTE[i], sep = "")[1]),
                                                                                          'text', encoding = "UTF-8"))[,c(16:17)])}
    }, silent = TRUE)
  }
  
  POP_obs_completed_GLO <- POP_obs_completed_GLO[,c(1:(ncol(POP_obs_completed_GLO)-4),
                                                    ncol(POP_obs_completed_GLO)-1,
                                                    ncol(POP_obs_completed_GLO),
                                                    ncol(POP_obs_completed_GLO)-3,
                                                    ncol(POP_obs_completed_GLO)-2)]
  POP_obs_completed_GLO
  }



##############
# Example ####
##############
# 
# setwd("~/")
# 
# # Loading data  
# URL_data <- read.csv("liens-datagouv-meteo_quot.csv")[,c("id", "title")]
# 
# POP_sites_MF <- read.csv("POP_sites_MF.csv", 
#                      colClasses = c(id_1 = "character", 
#                                     id_2 = "character", 
#                                     id_3 = "character"))[,c("id", "code_dep", "id_1", "nom_1", "dist_1", "id_2", "nom_2", "dist_2", "id_3", "nom_3", "dist_3")] # the object return by the function "CORR_POP_sites_MF_MF"
# 
# 
# POP_obs <- read.csv("20251215_donnees_hdf.csv", sep =";")[,c("uuid_observation", "id", "date_passage")]
# 
# # run
# MF_daily <- Extraction_POP_MF_daily(URL_data = URL_data, POP_sites_MF = POP_sites_MF, POP_obs = POP_obs)
# MF_daily
