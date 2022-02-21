# Install and load R packages ---------------------------------------------
ipak <- function(pkg){
  new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
  if (length(new.pkg)) 
    install.packages(new.pkg, dependencies = TRUE)
  sapply(pkg, require, character.only = TRUE)
}
packages <- c("sf", "data.table", "tidyverse", "readxl" ,"ggplot2", "ggmap", "mapview", "httr")
ipak(packages)

# Define paths and assessment period
assessmentPeriod <- "2016-2021"
inputPath <- file.path("Input", assessmentPeriod)
outputPath <- file.path("Output", assessmentPeriod)


# Create paths
dir.create(inputPath, showWarnings = FALSE, recursive = TRUE)
dir.create(outputPath, showWarnings = FALSE, recursive = TRUE)

# Download and unpack files needed for the assessment --------------------------
download.file.unzip.maybe <- function(url, refetch = FALSE, path = ".") {
  dest <- file.path(path, sub("\\?.+", "", basename(url)))
  if (refetch || !file.exists(dest)) {
    download.file(url, dest, mode = "wb")
    if (tools::file_ext(dest) == "zip") {
      unzip(dest, exdir = path)
    }
  }
}

urls <- c()
unitsFile <- file.path(inputPath, "")
configurationFile <- file.path(inputPath, "")
stationSamplesBOTFile <- file.path(inputPath, "")
stationSamplesCTDFile <- file.path(inputPath, "")

if(assessmentPeriod == "2011-2016"){
  urls <- c("https://www.dropbox.com/s/rub2x8k4d2qy8cu/AssessmentUnits.zip?dl=1",
            "https://www.dropbox.com/s/nzcllbb1vf7plvq/Configuration2011-2016.xlsx?dl=1",
            "https://www.dropbox.com/s/3eqvdr9b95oo4iw/StationSamplesBOT2011-2016.txt.gz?dl=1",
            "https://www.dropbox.com/s/ttccw0dc2yfj6ar/StationSamplesCTD2011-2016.txt.gz?dl=1")
  unitsFile <- file.path(inputPath, "AssessmentUnits.shp")
  configurationFile <- file.path(inputPath, "Configuration2011-2016.xlsx")
  stationSamplesBOTFile <- file.path(inputPath, "StationSamplesBOT2011-2016.txt.gz")
  stationSamplesCTDFile <- file.path(inputPath, "StationSamplesCTD2011-2016.txt.gz")
} else if (assessmentPeriod == "2016-2021") {
  urls <- c("https://www.dropbox.com/s/rub2x8k4d2qy8cu/AssessmentUnits.zip?dl=1",
            "https://www.dropbox.com/s/0gzg3om1lblmqcf/Configuration2016-2021.xlsx?dl=1",
            "https://www.dropbox.com/s/i20493v350ciwht/StationSamplesBOT2016-2021.txt.gz?dl=1",
            "https://www.dropbox.com/s/qjxe31g5cog75ue/StationSamplesCTD2016-2021.txt.gz?dl=1")
  unitsFile <- file.path(inputPath, "AssessmentUnits.shp")
  configurationFile <- file.path(inputPath, "Configuration2016-2021.xlsx")
  stationSamplesBOTFile <- file.path(inputPath, "StationSamplesBOT2016-2021.txt.gz")
  stationSamplesCTDFile <- file.path(inputPath, "StationSamplesCTD2016-2021.txt.gz")
}

files <- sapply(urls, download.file.unzip.maybe, path = inputPath)


# Assessment Units + Grid Units-------------------------------------------------

units <- unitsFile %>% 
  st_read() %>% 
  
  # keep open sea assessment units
  filter(str_detect(Code, "SEA-")) %>% 
  
  # correct description colname - TEMP FIX
  rename(Description = starts_with("Descr")) %>% 
  
  # correct Aland Sea ascii character - TEMP FIX
  mutate(Description = ifelse(str_detect(Description, "land Sea"), "Aland Sea", Description)) %>% 
  
  # assign ids
  mutate(UnitID = seq_along(Code)) %>% 
  
  # transform projection into ETRS_1989_LAEA 
  st_transform(crs = 3035) %>% 
  
  # calculate area
  mutate(UnitArea = st_area(.))


# Include stations from position 55.86667+-0.01667 12.75+-0.01667 which will include:
# the Danish station KBH/DMU 431 and the Swedish station Wlandskrona into assessment unit 3/SEA-003
st_geometry(units[3,]) <- st_union(
  st_geometry(units[3,]), 
  st_as_sfc("POLYGON((12.73333 55.85,12.73333 55.88334,12.76667 55.88334,12.76667 55.85,12.73333 55.85))", crs = 4326) %>% 
    st_transform(3035)
)

# Identify invalid geometries
# If needed, make geometries valid by doing the buffer of nothing trick
# st_is_valid(units)
# units <- sf::st_buffer(units, 0.0)

# Identify overlapping assessment units
# st_overlaps(units)


# Make grid units
make_gridunits <- function(units, gridSize) {
  units <- st_transform(units, crs = 3035)
  
  bbox <- st_bbox(units)
  
  xmin <- floor(bbox$xmin / gridSize) * gridSize
  ymin <- floor(bbox$ymin / gridSize) * gridSize
  xmax <- ceiling(bbox$xmax / gridSize) * gridSize
  ymax <- ceiling(bbox$ymax / gridSize) * gridSize
  
  xn <- (xmax - xmin) / gridSize
  yn <- (ymax - ymin) / gridSize
  
  gridunits <- units %>% 
    st_make_grid(
      cellsize = gridSize, 
      c(xmin, ymin), 
      n = c(xn, yn), 
      crs = 3035
    ) %>%
    st_sf() %>% 
    mutate(GridID = seq_along(geometry)) %>% 
    st_intersection(units) %>% 
    mutate(Area = st_area(.))
  
  return(gridunits)
}

# create grid units of different sizes, based on Unit Grid Size per subbasin
unitGridSize <- as.data.table(read_excel(configurationFile, sheet = "UnitGridSize")) %>% 
  setkey(UnitID)

gridunits <- list(10000, 30000, 60000) %>%
# gridunits <- list(10000, 30000) %>% 
  purrr::map(function(x){
    merge(
      unitGridSize[GridSize == x],
      make_gridunits(units, x) %>% 
        select(UnitID, GridID, GridArea = Area)
    )
  }) %>% 
  bind_rows() %>% 
  st_as_sf()

# Plots
# ggplot() + geom_sf(data = units)
# ggplot() + geom_sf(data = gridunits)
# ggplot() + geom_sf(data = filter(gridunits, GridSize == 10000))
# ggplot() + geom_sf(data = filter(gridunits, GridSize == 30000))
# ggplot() + geom_sf(data = filter(gridunits, GridSize == 60000))


# Read stationSamples ----------------------------------------------------------

stationSamples0 <- fread(
  input = stationSamplesBOTFile, 
  sep = "\t", 
  na.strings = "NULL", 
  stringsAsFactors = FALSE, 
  header = TRUE, 
  check.names = TRUE
)

# !!! We could separate stations from samples here, do the spatial and then rejoin samples again ... might be more robust
# stationSamples[, StationID := .GRP, by = .(Cruise, StationNumber, Year, Month, Day, Hour, Minute, Latitude..degrees_north., Longitude..degrees_east.)]
# stationSamples[, .N, .(ID, Cruise, StationNumber, Year, Month, Day, Hour, Minute, Latitude..degrees_north., Longitude..degrees_east.)]


stationSamples <- stationSamples0 %>% 
  # make stations spatial keeping original latitude/longitude
  st_as_sf(
    coords = c("Longitude..degrees_east.", "Latitude..degrees_north."), 
    remove = FALSE, 
    crs = 4326
  ) %>% 
 
  # Transform projection into ETRS_1989_LAEA
  st_transform(crs = 3035) %>% 
  
  # classify stations into gridunits
  st_join(
    st_cast(gridunits), 
    join = st_intersects
  ) %>% 
  
  # remove spatial column (geometry) for next calculations
  st_drop_geometry()




# Read indicator configs -------------------------------------------------------
indicators <- as.data.table(read_excel(configurationFile, sheet = "Indicators")) %>% 
  setkey(IndicatorID)
indicatorUnits <- as.data.table(read_excel(configurationFile, sheet = "IndicatorUnits")) %>% 
  setkey(IndicatorID, UnitID)

# initialize lists to hold
# station (1) and annual (2) means for all indicators
wk1list = list()
wk2list = list()


# Loop indicators Part 1: Calculate Means --------------------------------------------
for(i in 1:nrow(indicators)){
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

  # Copy data, create period and indicator
  # data.table here is much faster than tidyverse
  wk <- as.data.table(stationSamples)  

  wk[, Period := ifelse(month.min > month.max & Month >= month.min, Year + 1, Year)]

  if (name == 'Dissolved Inorganic Nitrogen') {
    wk$ES <- apply(
      wk[, list(Nitrate..umol.l., Nitrite..umol.l., Ammonium..umol.l.)], 1, 
      function(x){
        if (all(is.na(x)) | is.na(x[1])) {
          NA
        }
        else {
          sum(x, na.rm = TRUE)
        }
      }
    )
  } else if (name == 'Dissolved Inorganic Phosphorus') {
    wk[,ES := Phosphate..umol.l.]
  } else if (name == 'Chlorophyll a') {
    wk[, ES := Chlorophyll.a..ug.l.]
  } else if (name == 'Secchi Depth') {
    wk[, ES := Secchi..m..METAVAR.DOUBLE]
  } else if (name == "Total Nitrogen") {
    wk[, ES := Total.Nitrogen..umol.l.]
  } else if (name == "Total Phosphorus") {
    wk[, ES := Total.Phosphorus..umol.l.]
  } else {next}
  
  # Add unit grid size
  wk <- wk[unitGridSize, on="UnitID", nomatch=0]
  
  # Filter stations rows and columns --> 
  # UnitID, GridID, GridArea, Period, Month, StationID, Depth, Temperature, Salinity, ES
  if (month.min > month.max) {
    # case where indicator is measured across winter months (e.g. Dec to Feb of next year)
    wk0 <- wk[
      (Period >= year.min & Period <= year.max) &
        (Month >= month.min | Month <= month.max) &
        (Depth..m.db..PRIMARYVAR.DOUBLE >= depth.min & Depth..m.db..PRIMARYVAR.DOUBLE <= depth.max) &
        !is.na(ES) & 
        !is.na(UnitID),
      .(IndicatorID = indicatorID, UnitID, GridSize, GridID, GridArea, Period, Month, StationID, Depth = Depth..m.db..PRIMARYVAR.DOUBLE, Temperature = Temperature..degC., Salinity = Salinity..., ES)]
  } else {
    wk0 <- wk[
      (Period >= year.min & Period <= year.max) &
        (Month >= month.min & Month <= month.max) &
        (Depth..m.db..PRIMARYVAR.DOUBLE >= depth.min & Depth..m.db..PRIMARYVAR.DOUBLE <= depth.max) &
        !is.na(ES) & 
        !is.na(UnitID),
      .(IndicatorID = indicatorID, UnitID, GridSize, GridID, GridArea, Period, Month, StationID, Depth = Depth..m.db..PRIMARYVAR.DOUBLE, Temperature = Temperature..degC., Salinity = Salinity..., ES)]
  }

  # Calculate station mean --> 
  # UnitID, GridID, GridArea, Period, Month, ES, SD, N
  # data.table equivalent of group_by keys, and summarize creating new cols
  wk1 <- wk0[, .(ES = mean(ES), SD = sd(ES), N = .N), keyby = .(IndicatorID, UnitID, GridID, GridArea, Period, Month, StationID)]
  
  # Calculate annual mean --> UnitID, Period, ES, SD, N, NM
  wk2 <- wk1[, .(ES = mean(ES), SD = sd(ES), N = .N, NM = uniqueN(Month)), keyby = .(IndicatorID, UnitID, Period)]

  wk1list[[i]] <- wk1
  wk2list[[i]] <- wk2
}

# Combine station and annual indicator results
wk1 <- rbindlist(wk1list)
wk2 <- rbindlist(wk2list)

# Loop indicators Part 2: Config and Stats -----------------------------------------------

wk3 <- wk2 %>% 
  left_join(indicatorUnits, by = c("IndicatorID", "UnitID")) %>% 
  left_join(indicators, by = "IndicatorID") %>% 
  
  mutate(
    # standard error
    SE = SD / sqrt(N),
    # 95 % confidence interval
    CI = qnorm(0.975) * SE,
    # eutrophication ratio
    ER = ifelse(Response == 1, ES / ET, ET / ES),
    # BEST
    BEST = ifelse(Response == 1, ET / (1 + ACDEV / 100), ET / (1 - ACDEV / 100)),
    # ecological quality ratio
    EQR = ifelse(Response == 1, ifelse(BEST > ES, 1, BEST / ES), ifelse(ES > BEST, 1, ES / BEST)),
    
    # ecological quality ratio boundaries
    EQR_GM = ifelse(Response == 1, 1 / (1 + ACDEV / 100), 1 - ACDEV / 100),
    EQR_HG = 0.5 * 0.95 + 0.5 * EQR_GM,
    EQR_PB = 2 * EQR_GM - 0.95,
    EQR_MP = 0.5 * EQR_GM + 0.5 * EQR_PB
  ) %>% 
  mutate(
    # Calculate Ecological Quality Ratio Scaled (EQRS)
    EQRS = case_when(
      EQR <= EQR_PB ~ (EQR - 0) * (0.2 - 0) / (EQR_PB - 0) + 0,
      EQR <= EQR_MP & EQR > EQR_PB ~ (EQR - EQR_PB) * (0.4 - 0.2) / (EQR_MP - EQR_PB) + 0.2,
      EQR <= EQR_GM & EQR > EQR_MP ~ (EQR - EQR_MP) * (0.6 - 0.4) / (EQR_GM - EQR_MP) + 0.4,
      EQR <= EQR_HG & EQR > EQR_GM ~ (EQR - EQR_GM) * (0.8 - 0.6) / (EQR_HG - EQR_GM) + 0.6,
      EQR > EQR_HG ~ (EQR - EQR_HG) * (1 - 0.8) / (1 - EQR_HG) + 0.8
    ),
    EQRS_Class = case_when(
      EQRS < 0.2 ~ "Bad",
      EQRS < 0.4 & EQRS >= 0.2 ~ "Poor",
      EQRS < 0.6 & EQRS >= 0.4 ~ "Moderate",
      EQRS < 0.8 & EQRS >= 0.6 ~ "Good",
      EQRS >= 0.8 ~ "High",
    )
  ) %>% 
  
  mutate(
    # general temporal confidence - confidence in number of annual observations
    GTC = ifelse(N > GTC_HM, 100, ifelse(N < GTC_ML, 0, 50)),
    # number of months potential
    NMP = ifelse(MonthMin > MonthMax, 12 - MonthMin + 1 + MonthMax, MonthMax - MonthMin + 1),
    # specific temporal confidence - confidence in number of annual missing months
    STC = ifelse(NMP - NM <= STC_HM, 100, ifelse(NMP - NM >= STC_ML, 0, 50))
  )


# Calculate General Spatial Confidence (GSC) - 
# Confidence in number of annual observations per number of grids 


# Calculate Specific Spatial Confidence (SSC) - 
# Confidence in area of sampled grid units as a percentage to the total unit area

unit_grd_areas <- left_join(
  # unit areas
  units %>% 
    st_drop_geometry() %>% 
    mutate(UnitArea = as.numeric(UnitArea)) %>% 
    select(UnitID, UnitArea),
  # grid areas
  wk1 %>% 
    count(IndicatorID, UnitID, Period, GridID, GridArea) %>% 
    group_by(IndicatorID, UnitID, Period) %>% 
    summarize(GridArea = sum(as.numeric(GridArea))) %>% 
    ungroup(),
  # join unit areas on grid areas by UnitID
  by = "UnitID"
)

# --> will save wk3 as "Annual_Indicator.csv"
wk3 <- wk3 %>% 
  left_join(unit_grd_areas, by = c("IndicatorID", "UnitID", "Period")) %>% 
  mutate(
    SSC = case_when(
      GridArea/UnitArea * 100 > SSC_HM ~ 100,
      SSC_HM > GridArea/UnitArea * 100 & GridArea/UnitArea * 100 >= SSC_ML ~ 50,
      SSC_ML > GridArea/UnitArea * 100 ~ 0
    )
  )


# Calculate assessment ES --> 
# UnitID, Period, ES, SD, N, GTC, STC, GSC, SSC
wk4 <- wk3 %>% 
  group_by(IndicatorID, UnitID) %>% 
  summarize(
    Period = min(Period) * 10000 + max(Period),
    SD = sd(ES),
    ES = mean(ES),
    N_OBS = sum(N), 
    N = n(),
    GTC = mean(GTC), 
    STC = mean(STC), 
    SSC = mean(SSC)
  ) %>% 
  ungroup() %>% 
  # add year count where STC == 100
  left_join(
    wk3 %>% 
      filter(STC == 100) %>% 
      count(IndicatorID, UnitID)  %>% 
      rename(NSTC100 = n),
    by = c("IndicatorID", "UnitID")
  ) %>% 
  mutate(
    STC = ifelse(!is.na(NSTC100) & NSTC100 >= N/2, 100, STC),
    TC = (GTC + STC)/2,
    SC = SSC,
    C = (TC + SC)/2
  )

wk5 <- wk4 %>% 
  # combine with indicator and indicator unit configuration tables
  left_join(indicatorUnits, by = c("IndicatorID", "UnitID")) %>% 
  left_join(indicators, by = "IndicatorID") %>% 
  # standard error and 95% confidence interval 
  mutate(
    SE = SD/sqrt(N),
    CI = qnorm(0.975) * SE
  )


#-------------------------------------------------------------------------------
# Accuracy Confidence Assessment
# ------------------------------------------------------------------------------

# --> will save wk5 as "Assessment_Indicator.csv"
wk5 <- wk5 %>% 
  
  # accuracy confidence levels (ACL)
  mutate(
    # for non-problem area (NPA) and problem area (PA)
    ACL_NPA = ifelse(Response == 1, pnorm(ET, ES, SD), pnorm(ES, ET, SD)),
    ACL_PA = 1 - ACL_NPA,
    
    # area class, level, and level class respectively
    ACLAC = ifelse(ACL_NPA > 0.5, 1, ifelse(ACL_NPA < 0.5, 3, 2)),
    ACL = ifelse(ACL_NPA > ACL_PA, ACL_NPA, ACL_PA),
    ACLC = ifelse(ACL > 0.9, 100, ifelse(ACL < 0.7, 0, 50))
  ) %>% 
  
  # ACL using number of observations (N_OBS) behind the annual mean...
  mutate(
    # standard error
    SE_OBS = SD / sqrt(N_OBS),
    
    # for non-problem area (NPA) and problem area (PA)
    ACL_NPA_OBS = ifelse(Response == 1, pnorm(ET, ES, SE_OBS), pnorm(ES, ET, SE_OBS)),
    ACL_PA_OBS = 1 - ACL_NPA_OBS,
    
    # area class, level, and level class respectively
    ACLAC_OBS = ifelse(ACL_NPA_OBS > 0.5, 1, ifelse(ACL_NPA_OBS < 0.5, 3, 2)),
    ACL_OBS = ifelse(ACL_NPA_OBS > ACL_PA_OBS, ACL_NPA_OBS, ACL_PA_OBS),
    ACLC_OBS = ifelse(ACL_OBS > 0.9, 100, ifelse(ACL_OBS < 0.7, 0, 50))
  ) %>% 
  
  
  # Summary Value Calculations -- 
  # Eutrophication Ratio, BEST, Ecological Quality Ratio (ERQ), Boundaries, etc
  
  mutate(
    # Eutrophication Ratio (ER) and BEST
    ER = ifelse(Response == 1, ES / ET, ET / ES),
    BEST = ifelse(Response == 1, ET / (1 + ACDEV / 100), ET / (1 - ACDEV / 100)),
    
    # Ecological Quality Ratio (ERQ)
    EQR = case_when(
      Response == 1 & BEST > ES ~ 1,
      Response == 1 & BEST <= ES ~ BEST / ES,
      Response == 0 & ES > BEST ~ 1,
      Response == 0 & ES <= BEST ~ ES / BEST
    ),
    
    # Ecological Quality Ratio Boundaries (ERQ_HG/GM/MP/PB)
    EQR_GM = ifelse(Response == 1, 1 / (1 + ACDEV / 100), 1 - ACDEV / 100),
    EQR_HG = 0.5 * 0.95 + 0.5 * EQR_GM,
    EQR_PB = 2 * EQR_GM - 0.95,
    EQR_MP = 0.5 * EQR_GM + 0.5 * EQR_PB,
    
    # Ecological Quality Ratio Scaled (EQRS)
    EQRS = case_when(
      EQR <= EQR_PB ~ (EQR - 0) * (0.2 - 0) / (EQR_PB - 0) + 0,
      EQR_PB < EQR & EQR <= EQR_MP ~ (EQR - EQR_PB) * (0.4 - 0.2) / (EQR_MP - EQR_PB) + 0.2,
      EQR_MP < EQR & EQR <= EQR_GM ~ (EQR - EQR_MP) * (0.6 - 0.4) / (EQR_GM - EQR_MP) + 0.4,
      EQR_GM < EQR & EQR <= EQR_HG ~ (EQR - EQR_GM) * (0.8 - 0.6) / (EQR_HG - EQR_GM) + 0.6,
      EQR_HG < EQR ~ (EQR - EQR_HG) * (1 - 0.8) / (1 - EQR_HG) + 0.8
    ),
    
    EQRS_Class = case_when(
      EQRS < 0.2 ~ "Bad",
      0.2 <= EQRS & EQRS < 0.4 ~ "Poor",
      0.4 <= EQRS & EQRS < 0.6 ~ "Moderate",
      0.6 <= EQRS & EQRS < 0.8 ~ "Good",
      0.8 <= EQRS ~ "High"
    )
  )
 
  
# ------------------------------------------------------------------------------

# Criteria ---------------------------------------------------------------------

# In each category per unit (CategoryID, UnitID, N, ER, EQR, EQRS, C):
wk6 <- wk5 %>% 
  filter(!is.na(ER)) %>% 
  # criteria result as a simple average of the indicators across category-unit
  group_by(CriteriaID, UnitID) %>% 
  summarize(
    N = n(),
    ER = mean(ER), 
    EQR = mean(EQR), 
    EQRS = mean(EQRS), 
    C = mean(C)
  ) %>% 
  # criteria result as a weighted average of the indicators across category-unit (ALTERNATIVE)
  # summarize(
  #   N = n(),
  #   ER = weighted.mean(ER, IW, na.rm = TRUE), 
  #   EQR = weighted.mean(EQR, IW, na.rm = TRUE), 
  #   EQRS = weighted.mean(EQRS, IW, na.rm = TRUE), 
  #   C = weighted.mean(C, IW, na.rm = TRUE)
  # ) %>% 
  ungroup()

wk7 <- pivot_wider(
  wk6,
  names_from = CriteriaID, 
  values_from = c( N,ER,EQR, EQRS, C)
)


# Assessment -------------------------------------------------------------------

# Assessment result - UnitID, N, ER, EQR, EQRS, C
# --> will save wk9 as "Assessment.csv"
wk9 <- wk6 %>% 
  group_by(UnitID) %>% 
  summarize(
    N = n(),
    ER = max(ER), 
    EQR = min(EQR), 
    EQRS = min(EQRS), 
    C = mean(C)
  ) %>% 
  left_join(wk7, by = "UnitID") %>% 
  mutate(
    EQRS_Class = case_when(
      EQRS < 0.2 ~ "Bad",
      0.2 <= EQRS & EQRS < 0.4 ~ "Poor",
      0.4 <= EQRS & EQRS < 0.6 ~ "Moderate",
      0.6 <= EQRS & EQRS < 0.8 ~ "Good",
      0.8 <= EQRS ~ "High"
    )
  )

# Write results
fwrite(wk3, file = file.path(outputPath, "Annual_Indicator.csv"))
fwrite(wk5, file = file.path(outputPath, "Assessment_Indicator.csv"))
fwrite(wk9, file = file.path(outputPath, "Assessment.csv"))

# Create plots
EQRS_Class_colors <- c("#3BB300", "#99FF66", "#FFCABF", "#FF8066", "#FF0000")
EQRS_Class_limits <- c("High", "Good", "Moderate", "Poor", "Bad")
EQRS_Class_labels <- c(">= 0.8 - 1.0 (High)", ">= 0.6 - 0.8 (Good)", ">= 0.4 - 0.6 (Moderate)", ">= 0.2 - 0.4 (Poor)", ">= 0.0 - 0.2 (Bad)")

#basemap <- get_map(location=c(lon = -1, lat = 53), zoom = 5)

# Assessment map
wk <- merge(units, wk9, all.x = TRUE)

ggplot(wk) +
  ggtitle(label = paste0("Eutrophication Status ", assessmentPeriod)) +
  geom_sf(aes(fill = EQRS_Class)) +
  scale_fill_manual(name = "EQRS", values = EQRS_Class_colors, limits = EQRS_Class_limits, labels = EQRS_Class_labels)

ggsave(file.path(outputPath, "Assessment_Map.png"), width = 12, height = 9, dpi = 300)

# Create Assessment Indicator maps
for (i in 1:nrow(indicators)) {
  indicatorID <- indicators[i, IndicatorID]
  indicatorCode <- indicators[i, Code]
  indicatorName <- indicators[i, Name]
  indicatorYearMin <- indicators[i, YearMin]
  indicatorYearMax <- indicators[i, YearMax]
  indicatorMonthMin <- indicators[i, MonthMin]
  indicatorMonthMax <- indicators[i, MonthMax]
  indicatorDepthMin <- indicators[i, DepthMin]
  indicatorDepthMax <- indicators[i, DepthMax]
  indicatorYearMin <- indicators[i, YearMin]
  indicatorMetric <- indicators[i, Metric]
  
  title <- paste0("Eutrophication Status ", indicatorYearMin, "-", indicatorYearMax)
  subtitle <- paste0(indicatorName, " (", indicatorCode, ")", "\n")
  subtitle <- paste0(subtitle, "Months: ", indicatorMonthMin, "-", indicatorMonthMax, ", ")
  subtitle <- paste0(subtitle, "Depths: ", indicatorDepthMin, "-", indicatorDepthMax, ", ")
  subtitle <- paste0(subtitle, "Metric: ", indicatorMetric)
  fileName <- gsub(":", "", paste0("Assessment_Indicator_Map_", indicatorCode, ".png"))
  
  wk <- wk5[IndicatorID == indicatorID] %>% setkey(UnitID)

  wk <- merge(units, wk, by = "UnitID", all.x = TRUE)
  
  ggplot(wk) +
    labs(title = title , subtitle = subtitle) +
    geom_sf(aes(fill = EQRS_Class)) +
    scale_fill_manual(name = "EQRS", values = EQRS_Class_colors, limits = EQRS_Class_limits, labels = EQRS_Class_labels)
  
  ggsave(file.path(outputPath, fileName), width = 12, height = 9, dpi = 300)
}

# Create Annual Indicator bar charts
for (i in 1:nrow(indicators)) {
  indicatorID <- indicators[i, IndicatorID]
  indicatorCode <- indicators[i, Code]
  indicatorName <- indicators[i, Name]
  indicatorUnit <- indicators[i, Units]
  indicatorYearMin <- indicators[i, YearMin]
  indicatorYearMax <- indicators[i, YearMax]
  indicatorMonthMin <- indicators[i, MonthMin]
  indicatorMonthMax <- indicators[i, MonthMax]
  indicatorDepthMin <- indicators[i, DepthMin]
  indicatorDepthMax <- indicators[i, DepthMax]
  indicatorYearMin <- indicators[i, YearMin]
  indicatorMetric <- indicators[i, Metric]
  for (j in 1:nrow(units)) {
    unitID <- as.data.table(units)[j, UnitID]
    unitCode <- as.data.table(units)[j, Code]
    unitName <- as.data.table(units)[j, Description]
    
    title <- paste0("Eutrophication State [ES, CI, N] and Threshold [ET] ", indicatorYearMin, "-", indicatorYearMax)
    subtitle <- paste0(indicatorName, " (", indicatorCode, ")", " in ", unitName, " (", unitCode, ")", "\n")
    subtitle <- paste0(subtitle, "Months: ", indicatorMonthMin, "-", indicatorMonthMax, ", ")
    subtitle <- paste0(subtitle, "Depths: ", indicatorDepthMin, "-", indicatorDepthMax, ", ")
    subtitle <- paste0(subtitle, "Metric: ", indicatorMetric, ", ")
    subtitle <- paste0(subtitle, "Unit: ", indicatorUnit)
    fileName <- gsub(":", "", paste0("Annual_Indicator_Bar_", indicatorCode, "_", unitCode, ".png"))
    
    wk <- wk3[IndicatorID == indicatorID & UnitID == unitID]
    
    if (nrow(wk) > 0) {
      ggplot(wk, aes(x = factor(Period, levels = indicatorYearMin:indicatorYearMax), y = ES)) +
        labs(title = title , subtitle = subtitle) +
        geom_col() +
        geom_text(aes(label = N), vjust = -0.25, hjust = -0.25) +
        geom_errorbar(aes(ymin = ES - CI, ymax = ES + CI), width = .2) +
        geom_hline(aes(yintercept = ET)) +
        scale_x_discrete(NULL, factor(indicatorYearMin:indicatorYearMax), drop=FALSE) +
        scale_y_continuous(NULL)
      
      ggsave(file.path(outputPath, fileName), width = 12, height = 9, dpi = 300)
    }
  }
}
