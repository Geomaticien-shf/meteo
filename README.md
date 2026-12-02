# Weather data extraction

## Introduction
This deposit gathers scripts (and dependencies) allowing the extraction of weather data from (inter)national databases from occurrence data made under POPReptile and POPAmphibien protocols.

More precisely, these functions allow the user to extract weather data from the Météo France (MF) and CHELSA databases.

## Usage
### Overview
For now, four functions are available:

* `CORR_POP_sites_MF()` - calculates the distance between each POP site and the three nearest MF weather stations
* `Extraction_POP_MF_daily()` - extracts the closest available daily weather data in the MF database from each POP observation provided (use the `CORR_POP_sites_MF()` returned object)
* `Extraction_POP_MF_hourly()`- extracts the closest available hourly weather data in the MF from each POP observation provided (use the CORR_POP_sites_MF returned object)
* `Extraction_POP_CHELSA()` - extracts daily meteorological data from the CHELSA database



## Getting Started
### Example 1: Extract daily weather data from the MF database
This example explains how to use the `Extraction_POP_MF_daily()`function to extract weather data from occurrence data.

By following this tutorial, the user will obtain a merged dataframe containing its occurrences and MF weather variables.

Note that all temperature-related variables (beginning with "T") are converted in °K.
*For details about the returned weather variables please see: https://www.data.gouv.fr/datasets/donnees-climatologiques-de-base-quotidiennes*


#### Step 1: use `CORR_POP_sites_MF()`
This function needs two arguments:

* *stations_MF*: a dataframe containing information about MF station locations. The CSV file *liste_stations_ouvertes.csv*, available in the deposit, can be used for this purpose. *Obtained from https://meteo.data.gouv.fr/*
  - Must contain at least 4 columns:
    - "id"
    - "nom"
    - "lon" (in WGS 84)
    - "lat" (in WGS 84)
* *POP_sites*: a dataframe compiling all POP sites (or more generally occurrence data).
  - Must contain at least 3 columns:
      - "id"
      - "x_wgs" (in WGS84)
      - "y_wgs" (in WGS84)

> ⚠️ Be careful when running this function on Linux distributions:
> the *sf* package needs GDAL (>= 2.0.1), GEOS (>= 3.4.0) and PROJ (>= 4.8.0) as dependencies. ⚠️

* *Please install them with the appropriate functions on the terminal first*
    - *For Ubuntu: sudo apt -y update && sudo apt install -y libudunits2-dev libgdal-dev libgeos-dev libproj-dev libsqlite3-dev*
  - *For more details, please refer to the SF repository: https://r-spatial.github.io/sf/*
    - *The package cmake is also needed: sudo apt install cmake*

```
setwd("~/")
 
# Loading data
stations_MF <- read.csv("liste-stations_ouvertes.csv", colClasses = c(id= "character"))[,c("id", "nom", "lon", "lat")]

POP_sites <- read.csv("20251215_sites_hdf.csv", sep =";")[,c("x_wgs", "y_wgs")]

# Run CORR_POP_sites_MF
POP_sites_MF <- CORR_POP_sites_MF(stations_MF, POP_sites)
POP_sites_MF
```
##### What it does

* This function calculates the distance between each observation site and MF weather stations and rank them.
* Returns a dataframe combining the two arguments. This object is needed for `Extraction_POP_MF_daily()` and `Extraction_POP_MF_hourly()`.


#### Step 2: use `Extraction_POP_MF_daily()`
This function needs three arguments:

* *URL_data*: a dataframe providing the IDs of the weather data, used to call APIs requests
  - Available here: https://www.data.gouv.fr/datasets/donnees-climatologiques-de-base-quotidiennes/community-resources
    - Be careful, this table contains some incorrect IDs, leading to the function to be interrupted. Prefer the repaired file in the Github (*liens-datagouv-meteo_quot.csv*). *Please contact us if there is any issues.*
      - Must contain at least 2 columns:
        - "id" providing the unique id of each weather data
        - "title" providing the name of each weather data
* *POP_obs*: a dataframe obtained from Geonature containing observations made under POP protocols
  - Must contain at least 2 columns:
    - "id" providing the id of the observation sites
    - "date_passage" providing the date of the observation in YYYY-MM-DD format
* *POP_sites_MF*: a dataframe returned by the `CORR_POP_sites_MF()` function. It contains information on the nearest MF stations for each POP site (or occurrence data)
  - Must contain at least 10 columns:
    - "id" providing the id of the observation site (must match with the "id" of the *POP_obs* argument)
    - the ids, names and distances of the first three nearest stations ("id_1", "nom_1", "dist_1" etc.)

```
# Loading data
URL_data <- read.csv("liens-datagouv-meteo_quot.csv")[,c("id", "title")]

POP_sites_MF <- read.csv("POP_sites_MF.csv",
                     colClasses = c(id_1 = "character",
                                    id_2 = "character",
                                    id_3 = "character"))[,c("id", "id_1", "nom_1", "dist_1", "id_2", "nom_2", "dist_2", "id_3", "nom_3", "dist_3")]

POP_obs <- read.csv("20251215_donnees_hdf.csv", sep =";")[,c("id", "date_passage")]

# Run Extraction_POP_MF_daily
MF_daily <- Extraction_POP_MF_daily(URL_data = URL_data, POP_sites_MF = POP_sites_MF, POP_obs = POP_obs)
MF_daily
```
##### What it does

* This function extracts the closest daily weather data available from MF for each POP observation provided.
* Returns a dataframe combining POP_obs and daily weather data from MF. The dataframe also indicates the distance (in m) between the occurrence data and the extracted weather data. The "Station" column corresponds to the station rank number used for extraction (e.g. "Station_1" corresponds to the closest weather station, "Station_2" to the second closest, etc.).

### Example 2: Extract hourly weather data from the MF database
The step 1 is identical to the previous example. Note that the function `Extraction_POP_MF_hourly()` is similar to `Extraction_POP_MF_daily()` but returns hourly data. Consequently, arguments slightly change:

* *URL_data_hourly*: a dataframe providing the IDs of the hourly weather data, used to call APIs requests
  - Must contain at least 2 columns:
    - "id" providing the unique id of each weather data
    - "title" providing the name of each weather data
* *POP_obs* : A dataframe obtained from Geonature containing observations made under POP protocols
  - *Automatically cleaned with this function to only keep observations made since 2020*
    - Must contain at least 3 columns:
      - "id" providing the id of the observation sites
      - "date_passage" providing the date of the observation in YYYY-MM-DD format
      - "heure_debut" providing the hour of the beginning of the observation in HH-MM format
* *POP_sites_MF*: a dataframe returned by the CORR_POP_sites_MF_MF function. It contains information about the POP sites and the nearest MF stations
    - Must contain at least 10 columns:
      - "id" providing the id of the observation site
      - the ids, names and distance of the first three nearest stations ("id_1", "nom_1", "dist_1", etc.)

```
# Loading data
URL_data <- read.csv("liens-datagouv-meteo_horaire.csv", sep = ",")[,c("id", "title")]

POP_sites_MF <- read.csv("POP_sites_MF.csv",
                         colClasses = c(id_1 = "character",
                                        id_2 = "character",
                                        id_3 = "character"))[,c("id", "id_1",
                                        "nom_1", "dist_1", "id_2", "nom_2",
                                        "dist_2", "id_3", "nom_3", "dist_3")]

POP_obs<- read.csv("20251215_donnees_hdf.csv", sep =";")[,c("id","date_passage", "heure_debut")]



# Run Extraction_POP_MF_hourly
MF_hourly <- Extraction_POP_MF_hourly(URL_data = URL_data, POP_sites_MF = POP_sites_MF, POP_obs = POP_obs)
MF_hourly
```
##### What it does

* This function extracts the closest hourly weather data available from MF for each POP observation provided.
* Returns a dataframe combining POP_obs and hourly weather data from MF. The dataframe also indicate the distance (in m) between the occurrence data and the extracted weather data. The "Station" column corresponds to the station rank number used for extraction.

### Example 3: Extract daily weather data from CHELSA database
This example explains how to use the `Extraction_POP_CHELSA()`function to extract weather data from occurrence data.

By following this tutorial, the user will obtain a merged dataframe copntaining its occurrences and CHELSA weather variables.


#### Use `Extraction_POP_CHELSA()`
This function needs two arguments:

* *POP_obs_completed*: a dataframe obtained from Geonature containing observations made as part of POP protocols
  - Must contain at least 2 columns:
    - "id" providing the id of the place of observation
    - "date_passage"  providing the date of the observation at the YYYY-MM-DD format
* *POP_sites*: a dataframe compiling all POP sites
  - Must contain at least 3 columns:
    - "id" (that match with the id format of POP_obs_completed argument)
    - "x_wgs" (in WGS84)
    - "y_wgs" (in WGS84)

> ⚠️ To install the package *Rchelsa*, R need GIT. Please first install git.exe from https://git-scm.com/install/windows (or sudo apt-get install git for Ubuntu).
> Then provide the path in R options: "Tools" -> "Global Options" -> "Git / SVN" -> *Provide Git executable directory* ⚠️

```
setwd("~/")

# Loading data
POP_obs_completed <- read.csv("20251215_donnees_hdf.csv", sep =";")[,c("id", "date_passage")]

POP_sites <- read.csv("20251215_sites_hdf.csv", sep = ";")[,c("id", "x_wgs", "y_wgs")]

# Run Extraction_POP_CHELSA
tb_CHELSA <- Extraction_POP_CHELSA(POP_obs_completed, POP_sites)
tb_CHELSA
```
##### What it does

* This function extracts daily weather data from the CHELSA database.
* The object returned with this function is a dataframe containing the following variables: Daily Mean Near-Surface Air Temperature (tas, in K), Daily Maximum Near-Surface Air Temperature (tasmax, in K),  Daily Minimum Near-Surface Air Temperature (tasmin, in K), Precipitation (prec, in kg m-2 day-1), and Surface Downwelling Shortwave Flux in Air (rsds, in W m-2). *Please note that although "pr" is bias-corrected and seems more suitable, this variable is unavailable after 2019. Thus, we prefer "prec" here.*

# Licence

Shield: [![CC BY-SA 4.0][cc-by-sa-shield]][cc-by-sa]

This work is licensed under a [Creative Commons Attribution-ShareAlike 4.0 International License][cc-by-sa].

[![CC BY-SA 4.0][cc-by-sa-image]][cc-by-sa]

[cc-by-sa]: http://creativecommons.org/licenses/by-sa/4.0/
[cc-by-sa-image]: https://licensebuttons.net/l/by-sa/4.0/88x31.png
[cc-by-sa-shield]: https://img.shields.io/badge/License-CC%20BY--SA%204.0-lightgrey.svg

Main developer : [Igor Boyer](https://github.com/i-boyer)

Contributors : [Adèle Hurabielle](https://github.com/ahurabielle) and Audrey Trochet

Without the use of Articial Intelligence: ![Static Badge](https://img.shields.io/badge/no_AI-%E2%98%BA-darkgreen)

With the financial support of [Office Français de la Biodiversité](https://ofb.gouv.fr/)

<img width="256" height="162" alt="image" src="https://github.com/user-attachments/assets/a379dfd2-5144-4a6c-95d2-ecf4749115eb" />
<img width="197" height="166" alt="image" src="https://github.com/user-attachments/assets/fbbb5c68-a714-42fd-b5e8-3ffdc7f63e17" />
<img width="175" height="164" alt="image" src="https://github.com/user-attachments/assets/b611c0ce-be28-47ad-9532-4232bec0a01d" />
