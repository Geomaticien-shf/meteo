###################################################################
######### Correspondance des sites POP aux stations MF ############
###################################################################


## function ####

CORR_POP_sites_MF <- function(stations_MF, POP_sites){
  
  ##################
  # Description ####
  ##################
  
  # This function calculates the distance between each POP sites and the three nearest MF weather stations. 
  
  # The object returned with this function is one of the arguments used in Extraction_POP_MF_quot and Extraction_POP_MF_hor.  
  
  
  ################
  ## Arguments ###
  ################
  
  # stations_MF : a dataframe containing information about MF station locations. Obtained from https://meteo.data.gouv.fr/
    # Must contain at least 4 columns named: 
      # - "id"
      # - "nom" 
      # - "lon" (in WGS 84)
      # - "lat" (in WGS 84)
  
  # POP_sites : a dataframe compiling all POP sites. 
   # Must contain at least 2 columns, named:
      # - "x_wgs" (in WGS84)
      # - "y_wgs" (in WGS84)
  
  
  ############
  # Value ####
  ############
  
  # A dataframe combining POP sites and information relating to the three MF weather stations closest to each site.

  
  ############
  # Warnings #
  ############
  
  # Be careful when running this function on Linux distributions: 
   # The "sf" package needs GDAL (>= 2.0.1), GEOS (>= 3.4.0) and PROJ (>= 4.8.0) as dependency. 
   # Please install them with the appropriate functions on the terminal first.
    # For Ubuntu : sudo apt -y update && apt install -y libudunits2-dev libgdal-dev libgeos-dev libproj-dev libsqlite3-dev
   # For more details, please refer to the sf repository: https://r-spatial.github.io/sf/
  

  
  # Packages ####
  requiredPackages <-  c('sf','matrixStats','cli')
  for(p in requiredPackages){
    if(!require(p,character.only = TRUE)) install.packages(p)
    library(p,character.only = TRUE)
  }
  
  # Data manipulation ####
  POP_sites_coords <- st_as_sf(POP_sites, 
                              coords = c("x_wgs", "y_wgs"))
  
  st_crs(POP_sites_coords) <- 4326
  
  stations_MF_coords <- st_as_sf(stations_MF, 
                                 coords = c("lon", "lat"))
  
  st_crs(stations_MF_coords) <- 4326 
  
  # loop to extract the three closest MF stations for each POP site ####
  dist_matrix <- list()
  
  cli_progress_bar(name = "Calculating distance matrix", 
                   total = nrow(POP_sites_coords), 
                   clear = F, 
                   format = "{cli::pb_name} {cli::pb_bar} {cli::pb_percent} [{cli::pb_elapsed_clock}] | ETA: {cli::pb_eta}")
  
  for (i in 1:nrow(POP_sites_coords)){
    cli_progress_update()
    
    dist_matrix[[i]]  <- st_distance(POP_sites_coords[i,], 
                                     stations_MF_coords) 
    
    vec_col <- c((ncol(POP_sites)):(ncol(POP_sites)+8))
    
    POP_sites_coords[i,vec_col[1]] <- stations_MF_coords[,]$id[order(dist_matrix[[i]])[1]]
    POP_sites_coords[i,vec_col[2]] <- stations_MF_coords[,]$nom[order(dist_matrix[[i]])[1]]
    POP_sites_coords[i,vec_col[3]] <- dist_matrix[[i]][order(dist_matrix[[i]])[[1]]]
    
    POP_sites_coords[i,vec_col[4]] <- stations_MF_coords[,]$id[order(dist_matrix[[i]])[2]]
    POP_sites_coords[i,vec_col[5]] <- stations_MF_coords[,]$nom[order(dist_matrix[[i]])[2]]
    POP_sites_coords[i,vec_col[6]] <- dist_matrix[[i]][order(dist_matrix[[i]])[[2]]]
    
    POP_sites_coords[i,vec_col[7]] <- stations_MF_coords[,]$id[order(dist_matrix[[i]])[3]]
    POP_sites_coords[i,vec_col[8]] <- stations_MF_coords[,]$nom[order(dist_matrix[[i]])[3]]
    POP_sites_coords[i,vec_col[9]] <- dist_matrix[[i]][order(dist_matrix[[i]])[[3]]]
    
    
  }
  
  colnames(POP_sites_coords)[(ncol(POP_sites_coords)-8):ncol(POP_sites_coords)] <- c(paste("id", 1, sep = "_"), 
                                                                                  paste("nom", 1, sep = "_"),
                                                                                  paste("dist", 1, sep = "_"),
                                                                                  paste("id", 2, sep = "_"),
                                                                                  paste("nom", 2, sep = "_"),
                                                                                  paste("dist", 2, sep = "_"),
                                                                                  paste("id", 3, sep = "_"),
                                                                                  paste("nom", 3, sep = "_"),
                                                                                  paste("dist", 3, sep = "_")
  )
  
  POP_sites_coords <- as.data.frame(POP_sites_coords)
  POP_sites_coords$id_1 <- paste(POP_sites_coords$id_1)
  POP_sites_coords <- cbind(POP_sites_coords, POP_sites$x_wgs, POP_sites$y_wgs)
  
  return(POP_sites_coords)
}



# ##############
# # Example ####
# ##############
# 
# setwd("~/")
# 
# # Loading data  
# stations_MF <- read.csv("liste-stations_ouvertes.csv", colClasses = c(id= "character"))[,c("id", "nom", "lon", "lat")]
# 
# POP_sites <- read.csv("Modélisaction/SHF/Data/20251215_sites_hdf.csv", sep =";")[,c("id", "code_dep", "x_wgs", "y_wgs")]
# 
# # run
# POP_sites_MF <- CORR_POP_sites_MF(stations_MF, POP_sites) 
# POP_sites_MF
# 
# write.csv(POP_sites_MF[,c("id", "code_dep", "id_1", "nom_1", "dist_1", "id_2", "nom_2", "dist_2", "id_3", "nom_3", "dist_3")],
#           "Modélisaction/SHF/Scripts/Functions/Cleaned/POP_sites_MF.csv", row.names = F)
