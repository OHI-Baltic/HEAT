## Abbreviations:
## ES: indicator data; or once aggregated, indicator state/status
## ESQ: quality flag for indicator data
## CI: confidence interval associated with state ES
## ET: indicator-spatial area specific target (threshold)
## GTC: general temporal confidence, from number of annual observations
## STC: specific temporal confidence, from number of annual missing months
## SSC: specific spatial confidence, from area of sampled grid units as a percentage to the total unit area
## TC: temporal confidence
## TC_Class: temporal confidence classification/level
## SC: spatial confidence
## SC_Class: spatial confidence classification/level
## ACC: accuracy confidence
## ACC_Class: accuracy confidence classification/level
## C: confidence
## C_Class: confidence classification/level
## ES: ecological status
## ER: eutrophication ratio
## EQR_XX: ecological quality ratio boundaries
#####  HG: high-to-good
#####  GM: good-to-moderate
#####  MP: moderate-to-poor
#####  PB: poor-to-bad
## ACDEV: acceptable deviation from target (?)
## EQR: ecological quality ratio (status)
## EQRS: ecological quality ratio, scaled (status) 
## EQRS_Class: ecological quality ratio (status) classification/level
## N: number of grouped rows in each step of aggregating the data
## NM: the number of months in the period with data
## wk3: Annual Indicator
## wk5: Assessment Indicator
## wk9: Assessment


## FOR BHI REFACTORING
## don't use data saved to dropbox files; will pull in and harmonize data from original sources (see BHI-v2024 repo)
## refactoring HEAT code into functions, to be sourced and used in data prep scripts of BHIv2024 repository

##### (0) 'stationSamples' datasets created in data prep doc
##### (1) 'eut_gridunits' function used in data prep doc 
##### (2) 'stations' table made and used in data prep doc to filter out stations not in spatial units
##### (3) 'eut_monthly_station_means' function used in data prep doc to make bhi data layers
##### (4) '


# # Install and load R packages ---------------------------------------------
# ipak <- function(pkg){
#   new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
#   if (length(new.pkg)) 
#     install.packages(new.pkg, dependencies = TRUE)
#   sapply(pkg, require, character.only = TRUE)
# }
# packages <- c("sf", "data.table", "tidyverse", "readxl", "ggplot2", "ggmap", "mapview", "httr", "R.utils")
# ipak(packages)
# 
# # Define assessment period i.e. uncomment the period you want to run the assessment for!
# #assessmentPeriod <- "1877-9999"
# #assessmentPeriod <- "2011-2016" # HOLAS II
# assessmentPeriod <- "2016-2021" # HOLAS III
# 
# # Set flag to determined if the combined chlorophyll a in-situ/satellite indicator is a simple mean or a weighted mean based on confidence measures
# combined_Chlorophylla_IsWeighted <- TRUE
# 
# # Define paths
# inputPath <- file.path("Input", assessmentPeriod)
# outputPath <- file.path("Output", assessmentPeriod)
# 
# # Create paths
# dir.create(inputPath, showWarnings = FALSE, recursive = TRUE)
# dir.create(outputPath, showWarnings = FALSE, recursive = TRUE)
# 
# # Download and unpack files needed for the assessment --------------------------
# download.file.unzip.maybe <- function(url, refetch = FALSE, path = ".") {
#   dest <- file.path(path, sub("\\?.+", "", basename(url)))
#   if (refetch || !file.exists(dest)) {
#     download.file(url, dest, mode = "wb")
#     if (tools::file_ext(dest) == "zip") {
#       unzip(dest, exdir = path)
#     }
#   }
# }
# 
# urls <- c()
# unitsFile <- file.path(inputPath, "")
# configurationFile <- file.path(inputPath, "")
# stationSamplesBOTFile <- file.path(inputPath, "")
# stationSamplesCTDFile <- file.path(inputPath, "")
# stationSamplesPMPFile <- file.path(inputPath, "")
# 
# if (assessmentPeriod == "1877-9999"){
#   urls <- c("https://icesoceanography.blob.core.windows.net/heat/HELCOM_subbasin_with_coastal_WFD_waterbodies_or_watertypes_2022_eutro.zip",
#             "https://icesoceanography.blob.core.windows.net/heat/Configuration1877-9999.xlsx",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples1877-9999BOT_2022-12-09.txt.gz",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples1877-9999CTD_2022-12-09.txt.gz",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples1877-9999PMP_2022-12-09.txt.gz")
#   unitsFile <- file.path(inputPath, "HELCOM_subbasin_with_coastal_WFD_waterbodies_or_watertypes_2022_eutro.shp")
#   configurationFile <- file.path(inputPath, "Configuration1877-9999.xlsx")
#   stationSamplesBOTFile <- file.path(inputPath, "StationSamples1877-9999BOT_2022-12-09.txt.gz")
#   stationSamplesCTDFile <- file.path(inputPath, "StationSamples1877-9999CTD_2022-12-09.txt.gz")
#   stationSamplesPMPFile <- file.path(inputPath, "StationSamples1877-9999PMP_2022-12-09.txt.gz")
# } else if (assessmentPeriod == "2011-2016"){
#   urls <- c("https://icesoceanography.blob.core.windows.net/heat/AssessmentUnits.zip",
#             "https://icesoceanography.blob.core.windows.net/heat/Configuration2011-2016.xlsx",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples2011-2016BOT_2022-12-09.txt.gz",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples2011-2016CTD_2022-12-09.txt.gz",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples2011-2016PMP_2022-12-09.txt.gz")
#   unitsFile <- file.path(inputPath, "AssessmentUnits.shp")
#   configurationFile <- file.path(inputPath, "Configuration2011-2016.xlsx")
#   stationSamplesBOTFile <- file.path(inputPath, "StationSamples2011-2016BOT_2022-12-09.txt.gz")
#   stationSamplesCTDFile <- file.path(inputPath, "StationSamples2011-2016CTD_2022-12-09.txt.gz")
#   stationSamplesPMPFile <- file.path(inputPath, "StationSamples2011-2016PMP_2022-12-09.txt.gz")
# } else if (assessmentPeriod == "2016-2021") {
#   urls <- c("https://icesoceanography.blob.core.windows.net/heat/HELCOM_subbasin_with_coastal_WFD_waterbodies_or_watertypes_2022_eutro.zip",
#             "https://icesoceanography.blob.core.windows.net/heat/Configuration2016-2021.xlsx",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples2016-2021BOT_2022-12-09.txt.gz",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples2016-2021CTD_2022-12-09.txt.gz",
#             "https://icesoceanography.blob.core.windows.net/heat/StationSamples2016-2021PMP_2022-12-09.txt.gz")
#   unitsFile <- file.path(inputPath, "HELCOM_subbasin_with_coastal_WFD_waterbodies_or_watertypes_2022_eutro.shp")
#   configurationFile <- file.path(inputPath, "Configuration2016-2021.xlsx")
#   stationSamplesBOTFile <- file.path(inputPath, "StationSamples2016-2021BOT_2022-12-09.txt.gz")
#   stationSamplesCTDFile <- file.path(inputPath, "StationSamples2016-2021CTD_2022-12-09.txt.gz")
#   stationSamplesPMPFile <- file.path(inputPath, "StationSamples2016-2021PMP_2022-12-09.txt.gz")
# }
# 
# files <- sapply(urls, download.file.unzip.maybe, path = inputPath)

# Assessment Units + Grid Units-------------------------------------------------

eut_gridunits <- function(unitsFile, dtUnitGridSize){
  require(data.table)
  require(dplyr)
  require(sf)
  
  # Read assessment unit from shape file
  units <- st_read(unitsFile)
  if(!is.null(st_z_range(units))){
    units <- st_zm(units, drop = TRUE)
  }
  
  # Filter for open sea assessment units
  units <- units[units$HELCOM_ID %like% 'SEA',]
  
  ## confirm crs or transform, epsg 3035 ETRS89 / LAEA Europe
  units <- st_transform(units, crs = 3035)
  
  # Include stations from position 55.86667+-0.01667 12.75+-0.01667 
  ## which will include the Danish station KBH/DMU 431 and 
  ## the Swedish station Wlandskrona into assessment unit 3/SEA-003
  units[which(units$HELCOM_ID %like% "003"),] <- st_union(
    units[which(units$HELCOM_ID %like% "003"),],
    st_transform(st_as_sfc("POLYGON((12.73333 55.85,12.73333 55.88334,12.76667 55.88334,12.76667 55.85,12.73333 55.85))", crs = 4326), crs = 3035)
  )
  
  # Order, Rename and Remove columns
  units <- as.data.table(units)[order(HELCOM_ID), .(Code = HELCOM_ID, Description = Name, GEOM = geometry)] %>%
    st_sf()
  
  # Assign IDs
  units$UnitID = 1:nrow(units)

  # Calculate area
  units$UnitArea <- st_area(units)

  # Identify invalid geometries
  message(sprintf(
    "%s invalid geometries out of %s units", 
    sum(!st_is_valid(units)), 
    nrow(units)
  ))
  
  # Make geometries valid by doing the buffer of nothing trick
  if(any(!st_is_valid(units))){
    units <- st_buffer(units, 0.0)
  }

# Identify overlapping assessment units
#st_overlaps(units)

# Make grid units
make.gridunits <- function(units, gridSize) {
  units <- st_transform(units, crs = 3035)
  
  bbox <- st_bbox(units)
  
  xmin <- floor(bbox$xmin / gridSize) * gridSize
  ymin <- floor(bbox$ymin / gridSize) * gridSize
  xmax <- ceiling(bbox$xmax / gridSize) * gridSize
  ymax <- ceiling(bbox$ymax / gridSize) * gridSize
  
  xn <- (xmax - xmin) / gridSize
  yn <- (ymax - ymin) / gridSize
  
  grid <- st_make_grid(units, cellsize = gridSize, c(xmin, ymin), n = c(xn, yn), crs = 3035) %>%
    st_sf()
  
  grid$GridID = 1:nrow(grid)
  
  gridunits <- st_intersection(grid, units)
  
  gridunits$Area <- st_area(gridunits)
  
  return(gridunits)
}

# gridunits10 <- make.gridunits(units, 10000)
# gridunits30 <- make.gridunits(units, 30000)
# gridunits60 <- make.gridunits(units, 60000)
# 
# unitGridSize <- as.data.table(read_excel(configurationFile, sheet = "UnitGridSize")) %>% setkey(UnitID)
# 
# a <- merge(unitGridSize[GridSize == 10000], gridunits10 %>% select(UnitID, GridID, GridArea = Area))
# b <- merge(unitGridSize[GridSize == 30000], gridunits30 %>% select(UnitID, GridID, GridArea = Area))
# c <- merge(unitGridSize[GridSize == 60000], gridunits60 %>% select(UnitID, GridID, GridArea = Area))
# gridunits <- st_as_sf(rbindlist(list(a,b,c)))
# rm(a,b,c)

unitGridSize <- dtUnitGridSize |> 
  mutate(GridSize = GridSize*1e4) |> 
  filter(!is.na(GridSize)) |> 
  data.table() |> 
  setkey(Code)

gridunits <- unique(unitGridSize$GridSize) |> 
  lapply(function(x){
    tmp <- make.gridunits(units, x) |> 
      select(Code, GridID, GridArea = Area)
    m <- merge(unitGridSize[GridSize == x], tmp)
    return(m)
  }) |> 
  rbindlist() |>
  st_as_sf()

## plots of units/gridunits moved
## see plots in BHIv2024 data prep Rmarkdown

gridunits <- st_cast(gridunits)
return(list(grid = gridunits, opensea = units))
}


## don't read in station sample data
## just make into a set of functions used in BHIv2024

# # Read station sample data -----------------------------------------------------
# 
# # Ocean hydro chemistry - Bottle and low resolution CTD data
# stationSamplesBOT <- fread(input = stationSamplesBOTFile, sep = "\t", na.strings = "NULL", stringsAsFactors = FALSE, header = TRUE, check.names = TRUE)
# stationSamplesBOT[, Type := "B"]
# 
# # Ocean hydro chemistry - High resolution CTD data
# stationSamplesCTD <- fread(input = stationSamplesCTDFile, sep = "\t", na.strings = "NULL", stringsAsFactors = FALSE, header = TRUE, check.names = TRUE)
# stationSamplesCTD[, Type := "C"]
# 
# # Ocean hydro chemistry - Pump data
# stationSamplesPMP <- fread(input = stationSamplesPMPFile, sep = "\t", na.strings = "NULL", stringsAsFactors = FALSE, header = TRUE, check.names = TRUE)
# stationSamplesPMP[, Type := "P"]
# 
# # Combine station samples
# stationSamples <- rbindlist(list(stationSamplesBOT, stationSamplesCTD, stationSamplesPMP), use.names = TRUE, fill = TRUE)
# 
# # Remove original data tables
# rm(stationSamplesBOT, stationSamplesCTD, stationSamplesPMP)
# 
# # Unique stations by natural key
# uniqueN(stationSamples, by = c("Cruise", "Station", "Type", "Year", "Month", "Day", "Hour", "Minute", "Longitude..degrees_east.", "Latitude..degrees_north."))

eut_add_stations <- function(stationSamples, gridunits){
  require(data.table)
  require(sf)
  
# Assign station ID by natural key
stationSamples[, StationID := .GRP, by = .(Cruise, Station, Type, Year, Month, Day, Hour, Minute, Longitude..degrees_east., Latitude..degrees_north.)]

# Classify station samples into grid units -------------------------------------

# Extract unique stations i.e. longitude/latitude pairs
stations <- unique(stationSamples[, .(Longitude..degrees_east., Latitude..degrees_north.)])

# Make stations spatial keeping original latitude/longitude
stations <- st_as_sf(stations, coords = c("Longitude..degrees_east.", "Latitude..degrees_north."), remove = FALSE, crs = 4326)

# Transform projection into ETRS_1989_LAEA
stations <- st_transform(stations, crs = 3035)

# Classify stations into grid units
stations <- st_join(stations, gridunits, join = st_intersects)

# Delete stations not classified
stations <- na.omit(stations)

# Remove spatial column and nake into data table
stations <- st_set_geometry(stations, NULL) %>% as.data.table()

# Merge stations back into station samples - getting rid of station samples not classified into assessment units
stationSamples <- stations[stationSamples, on = .(Longitude..degrees_east., Latitude..degrees_north.), nomatch = 0]

# # Output station samples mapped to assessment units for contracting parties to check i.e. acceptance level 1
# fwrite(stationSamples[Type == 'B'], file.path(outputPath, "StationSamplesBOT.csv"))
# fwrite(stationSamples[Type == 'C'], file.path(outputPath, "StationSamplesCTD.csv"))
# fwrite(stationSamples[Type == 'P'], file.path(outputPath, "StationSamplesPMP.csv"))
# 
# # Read indicator configs -------------------------------------------------------
# indicators <- as.data.table(read_excel(configurationFile, sheet = "Indicators", col_types = c("numeric", "numeric", "text", "text", "text", "text", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric", "text", "numeric", "numeric", "text", "numeric", "numeric", "numeric", "numeric", "numeric", "numeric"))) %>% setkey(IndicatorID)
# indicatorUnits <- as.data.table(read_excel(configurationFile, sheet = "IndicatorUnits", col_types = "numeric")) %>% setkey(IndicatorID, UnitID)
# indicatorUnitResults <- as.data.table(read_excel(configurationFile, sheet = "IndicatorUnitResults", col_types = "numeric")) %>% setkey(IndicatorID, UnitID, Period)

return(stationSamples)
}

eut_monthly_station_means <- function(stationSamples, dtIndicatorsConfiguration){
  require(data.table)
  require(sf)
  
  wk1list = list()
  
  ## indicators table given as a function argument
  indicators <- dtIndicatorsConfiguration |> 
    data.table() |> 
    setkey(IndicatorID)

# Loop indicators --------------------------------------------------------------
for(i in 1:nrow(indicators[IndicatorID < 1000,])){
  indicatorID <- indicators[i, IndicatorID]
  criteriaID <- indicators[i, CriteriaID]
  name <- indicators[i, Name]
  year.min <- indicators[i, YearMin]
  year.max <- indicators[i, YearMax]
  month.min <- indicators[i, MonthMin]
  month.max <- indicators[i, MonthMax]
  depth.min <- indicators[i, DepthMin]
  depth.max <- indicators[i, DepthMax]
  metric <- indicators[i, Metric]
  response <- indicators[i, Response]

  # Copy data
  if (name == 'Chlorophyll a (FB)') {
    wk <- as.data.table(stationSamples[Type == 'P'])     
  } else {
    wk <- as.data.table(stationSamples[Type != 'P'])     
  }
  
  # Create Period
  wk[, Period := ifelse(month.min > month.max & Month >= month.min, Year + 1, Year)]
  
  # Create Indicator
  if (name == 'Dissolved Inorganic Nitrogen') {
    wk$ES <- apply(wk[, list(Nitrate.Nitrogen..NO3.N...umol.l., Nitrite.Nitrogen..NO2.N...umol.l., Ammonium.Nitrogen..NH4.N...umol.l.)], 1, function(x) {
      if (all(is.na(x)) | is.na(x[1])) {
        NA
      }
      else {
        sum(x, na.rm = TRUE)
      }
    })
    wk$ESQ <- apply(wk[, .(QV.ODV.Nitrate.Nitrogen..NO3.N...umol.l., QV.ODV.Nitrite.Nitrogen..NO2.N...umol.l., QV.ODV.Ammonium.Nitrogen..NH4.N...umol.l.)], 1, function(x){
      max(x, na.rm = TRUE)
    })
  } else if (name == 'Dissolved Inorganic Phosphorus') {
    wk[, ES := Phosphate.Phosphorus..PO4.P...umol.l.]
    wk[, ESQ := QV.ODV.Phosphate.Phosphorus..PO4.P...umol.l.]
  } else if (name == 'Chlorophyll a (In-Situ)' | name == 'Chlorophyll a (FB)') {
    wk[, ES := Chlorophyll.a..ug.l.]
    wk[, ESQ := QV.ODV.Chlorophyll.a..ug.l.]
  } else if (name == "Total Nitrogen") {
    wk[, ES := Total.Nitrogen..N...umol.l.]
    wk[, ESQ := QV.ODV.Total.Nitrogen..N...umol.l.]
  } else if (name == "Total Phosphorus") {
    wk[, ES := Total.Phosphorus..P...umol.l.]
    wk[, ESQ := QV.ODV.Total.Phosphorus..P...umol.l.]
  } else if (name == 'Secchi Depth') {
    wk[, ES := Secchi.Depth..m..METAVAR.FLOAT]
    wk[, ESQ := QV.ODV.Secchi.Depth..m.]
  } else {
    next
  }

  # Filter stations rows and columns --> UnitID, GridID, GridArea, Period, Month, StationID, Depth, Temperature, Salinity, ES
  if (month.min > month.max) {
    wk0 <- wk[
      (Period >= year.min & Period <= year.max) &
        (Month >= month.min | Month <= month.max) &
        (Depth..m. >= depth.min & Depth..m. <= depth.max) &
        !is.na(ES) &
        ESQ <= 1 &
        !is.na(UnitID),
      .(IndicatorID = indicatorID, UnitID, GridSize, GridID, GridArea, Period, Month, StationID, Depth = Depth..m., Temperature = Temperature..degC., Salinity = Practical.Salinity..dmnless., ES)]
  } else {
    wk0 <- wk[
      (Period >= year.min & Period <= year.max) &
        (Month >= month.min & Month <= month.max) &
        (Depth..m. >= depth.min & Depth..m. <= depth.max) &
        !is.na(ES) &
        ESQ <= 1 &
        !is.na(UnitID),
      .(IndicatorID = indicatorID, UnitID, GridSize, GridID, GridArea, Period, Month, StationID, Depth = Depth..m., Temperature = Temperature..degC., Salinity = Practical.Salinity..dmnless., ES)]
  }

  # Calculate station depth mean
  wk0 <- wk0[, .(ES = mean(ES), SD = sd(ES), N = .N), keyby = .(IndicatorID, UnitID, GridID, GridArea, Period, Month, StationID, Depth)]
  
  # Calculate station mean --> UnitID, GridID, GridArea, Period, Month, ES, SD, N
  wk1 <- wk0[, .(ES = mean(ES), SD = sd(ES), N = .N), keyby = .(IndicatorID, UnitID, GridID, GridArea, Period, Month, StationID)]
  wk1list[[name]] <- wk1
}
  message("returning station monthly means")
  return(wk1list)
}

eut_annual_unit_means <- function(wk1list, dtIndicatorsConfiguration){
  require(data.table)
  
  wk2list = list()
  
  # Loop indicators --------------------------------------------------------------
  for(i in names(wk1list)){
    wk1 <- wk1list[[IndicatorID == i]]

  ## N is number of points per assessment unit / period, 
  ## NM is number of distinct months in the assessment unit / period
    
  ## wk1 are grouped by StationID, identified not just by time-stamp and coordinates, but also 'station' and 'cruise'...
  ## Why are measurements at same time-stamp and coordinates not averaged before taking assessment unit annual means??
  ## Wouldn't this effectively weight certain points within the assessment unit more, if there are more measurements in that area/point?
    
    
  # Calculate annual mean --> UnitID, Period, ES, SD, N, NM
  wk2 <- wk1[, .(ES = mean(ES), SD = sd(ES), N = .N, NM = uniqueN(Month)), keyby = .(IndicatorID, UnitID, Period)]
  
  # Calculate grid area --> UnitID, Period, ES, SD, N, NM, GridArea
  a <- wk1[, .N, keyby = .(IndicatorID, UnitID, Period, GridID, GridArea)] # UnitGrids
  b <- a[, .(GridArea = sum(as.numeric(GridArea))), keyby = .(IndicatorID, UnitID, Period)] #GridAreas
  wk2 <- merge(wk2, b, by = c("IndicatorID", "UnitID", "Period"), all.x = TRUE)
  rm(a,b)

  wk2list[[i]] <- wk2
}

# # Combine annual indicator results
# wk2 <- rbindlist(wk2list)
# 
# # Combine with indicator results reported
# wk2 <- rbindlist(list(wk2, indicatorUnitResults), fill = TRUE)
# 
# # Combine with indicator and indicator unit configuration tables
# wk3 <- indicators[indicatorUnits[wk2]]
  
  wk3 <- wk2list |> 
    rbindlist() |> 
    merge(dtIndicatorsConfiguration, by = "IndicatorID", all.x = TRUE)

  message("returning annual means for assessment units")
  return(wk3)
}

eut_confidence <- function(wk3, units, gridunits, dtConfCriteria){
  require(data.table)
  
  wk3 <- wk3 |>
    merge(dtConfCriteria, by = "IndicatorID", all.x = TRUE)
  
# Calculate General Temporal Confidence (GTC) - Confidence in number of annual observations
wk3[is.na(GTC), GTC := ifelse(N > GTC_HM, 100, ifelse(N < GTC_ML, 0, 50))]

# Calculate Number of Months Potential
wk3[, NMP := ifelse(MonthMin > MonthMax, 12 - MonthMin + 1 + MonthMax, MonthMax - MonthMin + 1)]

# Calculate Specific Temporal Confidence (STC) - Confidence in number of annual missing months
wk3[is.na(STC), STC := ifelse(NMP - NM <= STC_HM, 100, ifelse(NMP - NM >= STC_ML, 0, 50))]

# Calculate General Spatial Confidence (GSC) - Confidence in number of annual observations per number of grids
#wk3 <- wk3[as.data.table(gridunits)[, .(NG = as.numeric(sum(GridArea) / mean(GridSize^2))), .(UnitID)], on = .(UnitID = UnitID), nomatch=0]
#wk3[, GSC := ifelse(N / NG > GSC_HM, 100, ifelse(N / NG < GSC_ML, 0, 50))]

# Calculate Specific Spatial Confidence (SSC) - Confidence in area of sampled grid units as a percentage to the total unit area
wk3 <- merge(wk3, as.data.table(units)[, .(UnitArea = as.numeric(UnitArea)), keyby = .(UnitID)], by = c("UnitID"), all.x = TRUE)
wk3[is.na(SSC), SSC := ifelse(GridArea / UnitArea * 100 > SSC_HM, 100, ifelse(GridArea / UnitArea * 100 < SSC_ML, 0, 50))]

# Calculate Standard Error
wk3[, SE := SD / sqrt(N)]

# Calculate 95 % Confidence Interval
wk3[, CI := qnorm(0.975) * SE]

  return(wk3)
}

eut_status <- function(){
  
  ## add acceptable deviation column
  ## value from indicatorUnits table of the configuration file
  wk3[, ACDEV := ifelse(IndicatorID %in% c("DIN","DIP","TN","TP","CHLA"), 50,
                        ifelse(IndicatorID %in% c("SECCHI"), 25, NA))]
  wk3[, ACDEV := ifelse(IndicatorID == "SECCHI" & UnitID == "SEA-001", 24, 
                        ifelse(IndicatorID == "SECCHI" & UnitID == "SEA-017", 33, ACDEV))]

# Calculate Eutrophication Ratio (ER)
wk3[, ER := ifelse(Response == 1, ES / ET, ET / ES)]

# Calculate (BEST)
wk3[, BEST := ifelse(Response == 1, ET / (1 + ACDEV / 100), ET / (1 - ACDEV / 100))]

# Calculate Ecological Quality Ratio (EQR)
wk3[is.na(EQR), EQR := ifelse(Response == 1, ifelse(BEST > ES, 1, BEST / ES), ifelse(ES > BEST, 1, ES / BEST))]

# Calculate Ecological Quality Ratio Boundaries (ERQ_HG/GM/MP/PB)
wk3[is.na(EQR_GM), EQR_GM := ifelse(Response == 1, 1 / (1 + ACDEV / 100), 1 - ACDEV / 100)]
wk3[is.na(EQR_HG), EQR_HG := 0.5 * 0.95 + 0.5 * EQR_GM]
wk3[is.na(EQR_PB), EQR_PB := 2 * EQR_GM - 0.95]
wk3[is.na(EQR_MP), EQR_MP := 0.5 * EQR_GM + 0.5 * EQR_PB]

# Calculate Ecological Quality Ratio Scaled (EQRS)
wk3[is.na(EQRS), EQRS := ifelse(EQR <= EQR_PB, (EQR - 0) * (0.2 - 0) / (EQR_PB - 0) + 0,
                                ifelse(EQR <= EQR_MP, (EQR - EQR_PB) * (0.4 - 0.2) / (EQR_MP - EQR_PB) + 0.2,
                                       ifelse(EQR <= EQR_GM, (EQR - EQR_MP) * (0.6 - 0.4) / (EQR_GM - EQR_MP) + 0.4,
                                              ifelse(EQR <= EQR_HG, (EQR - EQR_GM) * (0.8 - 0.6) / (EQR_HG - EQR_GM) + 0.6,
                                                     (EQR - EQR_HG) * (1 - 0.8) / (1 - EQR_HG) + 0.8))))]

# Calculate and add combined annual Chlorophyll a (In-Situ/EO/FB) indicator
if(combined_Chlorophylla_IsWeighted) {
  # Calculate combined chlorophyll a indicator as a weighted average
  wk3[IndicatorID == 501, W := ifelse(UnitID %in% c(12), 0.70, ifelse(UnitID %in% c(13, 14), 0.40, 0.55))]
  wk3[IndicatorID == 502, W := ifelse(UnitID %in% c(12, 13, 14), 0.30, 0.45)]
  wk3[IndicatorID == 503, W := ifelse(UnitID %in% c(13, 14), 0.30, 0.00)]
  wk3_CPHL <- wk3[IndicatorID %in% c(501, 502, 503), .(IndicatorID = 5, ES = weighted.mean(ES, W, na.rm = TRUE), SD = NA, N = sum(N, na.rm = TRUE), NM = max(NM, na.rm = TRUE), ER = weighted.mean(ER, W, na.rm = TRUE), EQR = weighted.mean(EQR, W, na.rm = TRUE), EQRS = weighted.mean(EQRS, W, na.rm = TRUE), GTC = weighted.mean(GTC, W, na.rm = TRUE), NMP = max(NMP, na.rm = TRUE), STC = weighted.mean(STC, W, na.rm = TRUE), SSC = weighted.mean(SSC, W, na.rm = TRUE)), by = .(UnitID, Period)]
  wk3 <- rbindlist(list(wk3, wk3_CPHL), fill = TRUE)
} else {
  # Calculate combined chlorophyll a indicator as a simple average
  wk3_CPHL <- wk3[IndicatorID %in% c(501, 502, 503), .(IndicatorID = 5, ES = mean(ES, na.rm = TRUE), SD = NA, N = sum(N, na.rm = TRUE), NM = max(NM, na.rm = TRUE), ER = mean(ER, na.rm = TRUE), EQR = mean(EQR, na.rm = TRUE), EQRS = mean(EQRS, na.rm = TRUE), GTC = mean(GTC, na.rm = TRUE), NMP = max(NMP, na.rm = TRUE), STC = mean(STC, na.rm = TRUE), SSC = mean(SSC, na.rm = TRUE)), by = .(UnitID, Period)]
  wk3 <- rbindlist(list(wk3, wk3_CPHL), fill = TRUE)
}

# Calculate and add combined annual Cyanobacteria Bloom Index (BM/CSA) indicator
wk3_CBI <- wk3[IndicatorID %in% c(601, 602), .(IndicatorID = 6, ES = mean(ES, na.rm = TRUE), SD = NA, N = sum(N, na.rm = TRUE), NM = max(NM, na.rm = TRUE), ER = mean(ER, na.rm = TRUE), EQR = mean(EQR, na.rm = TRUE), EQRS = mean(EQRS, na.rm = TRUE), GTC = mean(GTC, na.rm = TRUE), NMP = max(NMP, na.rm = TRUE), STC = mean(STC, na.rm = TRUE), SSC = mean(SSC, na.rm = TRUE)), by = .(UnitID, Period)]
wk3 <- rbindlist(list(wk3, wk3_CBI), fill = TRUE)

setkey(wk3, IndicatorID, UnitID, Period)

# Classify Ecological Quality Ratio Scaled (EQRS_Class)
wk3[, EQRS_Class := ifelse(EQRS >= 0.8, "High",
                           ifelse(EQRS >= 0.6, "Good",
                                  ifelse(EQRS >= 0.4, "Moderate",
                                         ifelse(EQRS >= 0.2, "Poor","Bad"))))]

# ------------------------------------------------------------------------------

eut_assessment <- function(){
  
# Calculate assessment means --> UnitID, Period, ES, SD, N, N_OBS, EQR, EQRS GTC, STC, SSC
wk4 <- wk3[, .(Period = ifelse(min(Period) > 9999, min(Period), min(Period) * 10000 + max(Period)), ES = mean(ES), SD = sd(ES), ER = mean(ER), EQR = mean(EQR), EQRS = mean(EQRS), N = .N, N_OBS = sum(N), GTC = mean(GTC), STC = mean(STC), SSC = mean(SSC)), .(IndicatorID, UnitID)]

wk4[, EQRS_Class := ifelse(EQRS >= 0.8, "High",
                           ifelse(EQRS >= 0.6, "Good",
                                  ifelse(EQRS >= 0.4, "Moderate",
                                         ifelse(EQRS >= 0.2, "Poor","Bad"))))]

# Add Year Count where STC = 100 --> NSTC100
wk4 <- wk3[STC == 100, .(NSTC100 = .N), .(IndicatorID, UnitID)][wk4, on = .(IndicatorID, UnitID)]

# Adjust Specific Spatial Confidence if number of years where STC = 100 is at least half of the number of years with meassurements
wk4[, STC := ifelse(!is.na(NSTC100) & NSTC100 >= N/2, 100, STC)]

# Combine with indicator and indicator unit configuration tables
wk5 <- indicators[indicatorUnits[wk4]]

# Confidence Assessment---------------------------------------------------------

# Calculate Temporal Confidence averaging General and Specific Temporal Confidence 
wk5 <- wk5[, TC := (GTC + STC) / 2]

wk5[, TC_Class := ifelse(TC >= 75, "High", ifelse(TC >= 50, "Moderate", "Low"))]

# Calculate Spatial Confidence as the Specific Spatial Confidence 
wk5 <- wk5[, SC := SSC]

wk5[, SC_Class := ifelse(SC >= 75, "High", ifelse(SC >= 50, "Moderate", "Low"))]

# Standard Error - using number of years in the assessment period and the associated standard deviation
#wk5[, SE := SD / sqrt(N)]

# Accuracy Confidence for Non-Problem Area
#wk5[, AC_NPA := ifelse(Response == 1, pnorm(ET, ES, SD), pnorm(ES, ET, SD))]

# Standard Error - using number of observations behind the annual mean - to be used in Accuracy Confidence Calculation!!!
wk5[, AC_SE := SD / sqrt(N_OBS)]

# Accuracy Confidence for Non-Problem Area
wk5[, AC_NPA := ifelse(Response == 1, pnorm(ET, ES, AC_SE), pnorm(ES, ET, AC_SE))]

# Accuracy Confidence for Problem Area
wk5[, AC_PA := 1 - AC_NPA]

# Accuracy Confidence Area Class - Not sure what this should be used for?
#wk5[, ACAC := ifelse(AC_NPA > 0.5, "NPA", ifelse(AC_NPA < 0.5, "PA", "PPA"))]

# Accuracy Confidence
wk5[, AC := ifelse(AC_NPA > AC_PA, AC_NPA, AC_PA)]

# Accuracy Confidence Class
wk5[, ACC := ifelse(AC > 0.9, 100, ifelse(AC < 0.7, 0, 50))]

wk5[, ACC_Class := ifelse(ACC >= 75, "High", ifelse(ACC >= 50, "Moderate", "Low"))]

# Calculate Overall Confidence
wk5 <- wk5[, C := (TC + SC + ACC) / 3]

wk5[, C_Class := ifelse(C >= 75, "High", ifelse(C >= 50, "Moderate", "Low"))]

# Criteria ---------------------------------------------------------------------

# Check indicator weights
indicators[indicatorUnits][!is.na(CriteriaID), .(IWs = sum(IW, na.rm = TRUE)), .(CriteriaID, UnitID)]

# Criteria result as a simple average of the indicators in each category per unit - CategoryID, UnitID, N, ER, EQR, EQRS, C
wk6 <- wk5[!is.na(CriteriaID) & !is.na(EQRS), .(.N, ER = mean(ER), EQR = mean(EQR), EQRS = mean(EQRS), C = mean(C)), .(CriteriaID, UnitID)]

# Criteria result as a weighted average of the indicators in each category per unit - CategoryID, UnitID, N, ER, EQR, EQRS, C
#wk6 <- wk5[!is.na(CriteriaID) & !is.na(EQR), .(.N, ER = weighted.mean(ER, IW, na.rm = TRUE), EQR = weighted.mean(EQR, IW, na.rm = TRUE), EQRS = weighted.mean(EQRS, IW, na.rm = TRUE), C = weighted.mean(C, IW, na.rm = TRUE)), .(CriteriaID, UnitID)]

wk7 <- dcast(wk6, UnitID ~ CriteriaID, value.var = c("N","ER","EQR","EQRS","C"))

# Assessment -------------------------------------------------------------------

# Assessment result - UnitID, N, ER, EQR, EQRS, C
wk8 <- wk6[, .(.N, ER = max(ER), EQR = min(EQR), EQRS = min(EQRS), C = mean(C)), (UnitID)] %>% setkey(UnitID)

wk9 <- wk7[wk8, on = .(UnitID = UnitID), nomatch=0]

# Assign Status and Confidence Classes
wk9[, EQRS_Class := ifelse(EQRS >= 0.8, "High",
                           ifelse(EQRS >= 0.6, "Good",
                                  ifelse(EQRS >= 0.4, "Moderate",
                                         ifelse(EQRS >= 0.2, "Poor","Bad"))))]
wk9[, EQRS_1_Class := ifelse(EQRS_1 >= 0.8, "High",
                           ifelse(EQRS_1 >= 0.6, "Good",
                                  ifelse(EQRS_1 >= 0.4, "Moderate",
                                         ifelse(EQRS_1 >= 0.2, "Poor","Bad"))))]
wk9[, EQRS_2_Class := ifelse(EQRS_2 >= 0.8, "High",
                           ifelse(EQRS_2 >= 0.6, "Good",
                                  ifelse(EQRS_2 >= 0.4, "Moderate",
                                         ifelse(EQRS_2 >= 0.2, "Poor","Bad"))))]
wk9[, EQRS_3_Class := ifelse(EQRS_3 >= 0.8, "High",
                           ifelse(EQRS_3 >= 0.6, "Good",
                                  ifelse(EQRS_3 >= 0.4, "Moderate",
                                         ifelse(EQRS_3 >= 0.2, "Poor","Bad"))))]

wk9[, C_Class := ifelse(C >= 75, "High",
                        ifelse(C >= 50, "Moderate", "Low"))]
wk9[, C_1_Class := ifelse(C_1 >= 75, "High",
                        ifelse(C_1 >= 50, "Moderate", "Low"))]
wk9[, C_2_Class := ifelse(C_2 >= 75, "High",
                        ifelse(C_2 >= 50, "Moderate", "Low"))]
wk9[, C_3_Class := ifelse(C_3 >= 75, "High",
                        ifelse(C_3 >= 50, "Moderate", "Low"))]

# Write results
# fwrite(wk3, file = file.path(outputPath, "Annual_Indicator.csv"))
# fwrite(wk5, file = file.path(outputPath, "Assessment_Indicator.csv"))
# fwrite(wk9, file = file.path(outputPath, "Assessment.csv"))

  ## Return assessment results
  ## BHI scores table needs to be formatted with specific columns and names

  bhiscores <- wk9 |> 
    
  message("returning assessment results")
  return(wk9)
}

# Status maps
## will be created with BHI viz functions
## standardized to be used across all goals/indicators


# Create Assessment Indicator maps
## will be created with BHI viz functions
## standardized to be used across all goals/indicators


# Create Annual Indicator bar charts
## will be created with BHI viz functions
## standardized to be used across all goals/indicators

