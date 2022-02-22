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
  
  wk2 <- left_join(
    wk2,
    wk1 %>% 
      # unit grids, grid areas
      count(IndicatorID, UnitID, Period, GridID, GridArea) %>% 
      group_by(IndicatorID, UnitID, Period) %>% 
      summarize(GridArea = sum(as.numeric(GridArea))) %>% 
      ungroup(),
    # join unit areas on grid areas by UnitID
    by = c("IndicatorID", "UnitID", "Period")
  )
  wk2list[[i]] <- wk2
}

# Combine annual indicator results
wk2 <- rbindlist(wk2list)

# Indicators Part 2: Config and Stats -----------------------------------------------


# --> will save wk3 as "Annual_Indicator.csv"
wk3 <- wk2 %>% 
  left_join(indicatorUnits, by = c("IndicatorID", "UnitID")) %>% 
  left_join(indicators, by = "IndicatorID") %>% 
  mutate(
    # Calculate General Temporal Confidence (GTC) 
    # Confidence in number of annual observations
    GTC = case_when(
      N < GTC_ML ~ 0,
      N >= GTC_ML & N <= GTC_HM  ~ 50,
      N > GTC_HM ~ 100
    ),
    # number of months potential
    NMP = ifelse(MonthMin > MonthMax, 12 - MonthMin + 1 + MonthMax, MonthMax - MonthMin + 1),
    # specific temporal confidence - confidence in number of annual missing months
    STC = case_when(
      NMP - NM <= STC_HM ~ 100,
      NMP - NM > STC_HM & NMP - NM < STC_ML ~ 50,
      NMP - NM >= STC_ML ~ 0
    )
  )
# Calculate General Spatial Confidence (GSC) - 
# Confidence in number of annual observations per number of grids 
# wk3 <- gridunits %>%
#   st_drop_geometry() %>%
#   group_by(UnitID) %>%
#   summarize(NG = as.numeric(sum(GridArea)/mean(GridSize^2))) %>%
#   left_join(wk3, by = "UnitID") %>%
#   mutate(
#     GSC = case_when(
#       N / NG > GSC_HM, ~ 100,
#       N / NG <= GSC_HM & N / NG >= GSC_ML ~ 50,
#       N / NG < GSC_ML ~ 0
#     )
#   )

wk3 <- units %>%
  st_drop_geometry() %>%
  # Calculate Specific Spatial Confidence (SSC) - 
  # Confidence in area of sampled grid units as a percentage to the total unit area
  mutate(UnitArea = as.numeric(UnitArea)) %>%
  select(UnitID, UnitArea) %>% 
  left_join(wk3, by = "UnitID") %>% 
  mutate(
    SSC = case_when(
      GridArea/UnitArea * 100 > SSC_HM ~ 100,
      SSC_HM > GridArea/UnitArea * 100 & GridArea/UnitArea * 100 >= SSC_ML ~ 50,
      SSC_ML > GridArea/UnitArea * 100 ~ 0
    )
  ) %>% 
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
  )


# Calculate assessment ES --> 
# UnitID, Period, ES, SD, N, N_OBS, GTC, STC, SSC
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
  # Adjust Specific Spatial Confidence 
  # if number of years where STC = 100 is at least half of the number of years with measurements
  mutate(STC = ifelse(!is.na(NSTC100) & NSTC100 >= N/2, 100, STC))

wk5 <- wk4 %>% 
  # combine with indicator and indicator unit configuration tables
  left_join(indicatorUnits, by = c("IndicatorID", "UnitID")) %>% 
  left_join(indicators, by = "IndicatorID") 


#-------------------------------------------------------------------------------
# Confidence Assessment
# ------------------------------------------------------------------------------

# --> will save wk5 as "Assessment_Indicator.csv"
wk5 <- wk5 %>% 
  mutate(
    TC = (GTC + STC)/2,
    TC_Class = case_when(
      TC >= 75 ~ "High",
      TC < 75 & TC >= 50 ~ "Moderate",
      TC < 50 ~ "Low"
    ),
    SC = SSC,
    SC_Class = case_when(
      SC >= 75 ~ "High",
      SC < 75 & SC >= 50 ~ "Moderate",
      SC < 50 ~ "Low"
    )
  ) %>% 
  
  # Standard Error...
  mutate(
    # using number of years in the assessment period and the associated standard deviation
    # SE = SD / sqrt(N),
    # using number of observations behind the annual mean 
    # to be used in Accuracy Confidence Calculation!!!
    AC_SE = SD / sqrt(N_OBS)
  ) %>%
  
  # Accuracy confidence
  mutate(
    # non-problem area (NPA) and problem area (PA)
    # AC_NPA = ifelse(Response == 1, pnorm(ET, ES, SD), pnorm(ES, ET, SD)),
    AC_NPA = ifelse(Response == 1, pnorm(ET, ES, AC_SE), pnorm(ES, ET, AC_SE)),
    AC_PA = 1 - AC_NPA,
    AC = ifelse(AC_NPA > AC_PA, AC_NPA, AC_PA),
    ACC = ifelse(AC > 0.9, 100, ifelse(AC < 0.7, 0, 50)),
    ACC_Class = ifelse(ACC >= 75, "High", ifelse(ACC >= 50, "Moderate", "Low"))
  ) %>% 
  
  # Overall Confidence
  mutate(
    C = (TC + SC + ACC) / 3,
    C_Class = ifelse(C >= 75, "High", ifelse(C >= 50, "Moderate", "Low"))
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
  values_from = c(N, ER, EQR, EQRS, C)
)


# Assessment -------------------------------------------------------------------

# Assessment result - UnitID, N, ER, EQR, EQRS, C
# --> will save wk9 as "Assessment.csv"
wk8 <- wk6 %>% 
  group_by(UnitID) %>% 
  summarize(
    N = n(),
    ER = max(ER), 
    EQR = min(EQR), 
    EQRS = min(EQRS), 
    C = mean(C)
  )

wk9 <- wk8 %>%
  left_join(wk7, by = "UnitID") %>%
  # assign Status and Confidence Classes
  mutate(
    across(
      starts_with("EQRS"),
      ~case_when(
        .x < 0.2 ~ "Bad",
        0.2 <= .x & .x < 0.4 ~ "Poor",
        0.4 <= .x & .x < 0.6 ~ "Moderate",
        0.6 <= .x & .x < 0.8 ~ "Good",
        0.8 <= .x ~ "High"
      ),
      .names = "{col}_Class"
    ),
    across(
      starts_with("C"),
      ~case_when(
        .x < 50 ~ "Low",
        50 <= .x & .x < 75 ~ "Moderate",
        75 <= .x ~ "High"
      ),
      .names = "{col}_Class"
    )
  )


# Write results
fwrite(wk3, file = file.path(outputPath, "Annual_Indicator.csv"))
fwrite(wk5, file = file.path(outputPath, "Assessment_Indicator.csv"))
fwrite(wk9, file = file.path(outputPath, "Assessment.csv"))
