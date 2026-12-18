# 
# App Shiny - GEOtop Interface
# Author: Emanuele Cordano
# Date: October 2023 / December 2026 
# License: GPL-3
#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
#

library(shiny)


library(geotopbricks)
library(lubridate)
library(leaflet)
library(sf)
library(data.table)
library(dplyr)
library(dygraphs)
library(zoo)
library(hydroGOF)

## Output-interval keyword (Output*Maps) of each GEOtop output map keyword (GEOtop 3.0, src/geotop/output.cc).
## Newer geotopbricks versions export the same function: in that case the package one is used.
if (!exists("geotop_output_mapfile_timestep_keyword", mode = "function")) {
  geotop_output_mapfile_timestep_keyword <- function(x = NULL, default = "OutputSoilMaps") {
    table <- c(
      SoilTempTensorFile                   = "OutputSoilMaps",
      SoilAveragedTempTensorFile           = "OutputSoilMaps",
      SoilLiqContentTensorFile             = "OutputSoilMaps",
      SoilAveragedLiqContentTensorFile     = "OutputSoilMaps",
      SoilIceContentTensorFile             = "OutputSoilMaps",
      SoilAveragedIceContentTensorFile     = "OutputSoilMaps",
      SoilLiqWaterPressTensorFile          = "OutputSoilMaps",
      SoilTotWaterPressTensorFile          = "OutputSoilMaps",
      FirstSoilLayerTempMapFile            = "OutputSoilMaps",
      FirstSoilLayerAveragedTempMapFile    = "OutputSoilMaps",
      FirstSoilLayerLiqContentMapFile      = "OutputSoilMaps",
      FirstSoilLayerIceContentMapFile      = "OutputSoilMaps",
      LandSurfaceWaterDepthMapFile         = "OutputSoilMaps",
      ChannelSurfaceWaterDepthMapFile      = "OutputSoilMaps",
      NetRadiationMapFile                  = "OutputSurfEBALMaps",
      InLongwaveRadiationMapFile           = "OutputSurfEBALMaps",
      NetLongwaveRadiationMapFile          = "OutputSurfEBALMaps",
      NetShortwaveRadiationMapFile         = "OutputSurfEBALMaps",
      InShortwaveRadiationMapFile          = "OutputSurfEBALMaps",
      DirectInShortwaveRadiationMapFile    = "OutputSurfEBALMaps",
      ShadowFractionTimeMapFile            = "OutputSurfEBALMaps",
      SurfaceHeatFluxMapFile               = "OutputSurfEBALMaps",
      SurfaceSensibleHeatFluxMapFile       = "OutputSurfEBALMaps",
      SurfaceLatentHeatFluxMapFile         = "OutputSurfEBALMaps",
      SurfaceTempMapFile                   = "OutputSurfEBALMaps",
      PrecipitationMapFile                 = "OutputMeteoMaps",
      CanopyInterceptedWaterMapFile        = "OutputVegetationMaps",
      SnowDepthMapFile                     = "OutputSnowMaps",
      GlacierDepthMapFile                  = "OutputGlacierMaps",
      SnowMeltedMapFile                    = "OutputSnowMaps",
      SnowSublMapFile                      = "OutputSnowMaps",
      GlacierMeltedMapFile                 = "OutputGlacierMaps",
      GlacierSublimatedMapFile             = "OutputGlacierMaps",
      AirTempMapFile                       = "OutputMeteoMaps",
      WindSpeedMapFile                     = "OutputMeteoMaps",
      WindDirMapFile                       = "OutputMeteoMaps",
      RelHumMapFile                        = "OutputMeteoMaps",
      SWEMapFile                           = "OutputSnowMaps",
      GlacierWaterEqMapFile                = "OutputGlacierMaps",
      SnowDurationMapFile                  = "OutputSnowMaps",
      ThawedSoilDepthMapFile               = "OutputSoilMaps",
      ThawedSoilDepthFromAboveMapFile      = "OutputSoilMaps",
      WaterTableDepthMapFile               = "OutputSoilMaps",
      WaterTableDepthFromAboveMapFile      = "OutputSoilMaps",
      NetPrecipitationMapFile              = "OutputSoilMaps",
      EvapotranspirationFromSoilMapFile    = "OutputSoilMaps"
    )
    if (is.null(x)) return(table)
    out <- unname(table[x])
    out[is.na(out)] <- default
    out
  }
}

inpts.shiny.file="geotop.shiny.inpts"


wpath_train <- get.geotop.inpts.keyword.value("GEOtopTrainWorkingPath",wpath=".",inpts.file=inpts.shiny.file)
wpaths <- list.dirs(wpath_train,recursive = FALSE,full.names=TRUE)
names(wpaths) <- list.dirs(wpath_train,recursive = FALSE,full.names=FALSE)



#maxwpaths <- get.geotop.inpts.keyword.value("MaxGEOtopWorkingPaths",wpath=".",inpts.file=inpts.shiny.file,numeric=TRUE)
maxselwpaths <- get.geotop.inpts.keyword.value("MaxVGEOtopWorkingPaths",wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")

if (length(maxselwpaths)>1) {
  
  wpaths <- wpaths[maxselwpaths]
  
}
wpaths_default_n <- get.geotop.inpts.keyword.value("DefaultGEOtopWorkingPaths",wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")
wpaths_default <- wpaths[names(wpaths) %in% wpaths_default_n]
#if (is.null(maxwpaths)) maxwpaths <- NA 
#if (length(maxwpaths)==0) maxwpaths <- NA 




#if (!is.na(maxwpaths))  {
# # if (maxwpaths<length(wpaths)) wpaths <- wpaths[1:wpaths] 
#}

### settings psi 
dpsi <- get.geotop.inpts.keyword.value("DeltaPsi",wpath=".",numeric=TRUE,inpts.file=inpts.shiny.file)

psi_max <- get.geotop.inpts.keyword.value("MaxPsi",wpath=".",numeric=TRUE,inpts.file=inpts.shiny.file)
psi_min <- get.geotop.inpts.keyword.value("MinPsi",wpath=".",numeric=TRUE,inpts.file=inpts.shiny.file)


###

wpath <- get.geotop.inpts.keyword.value("GEOtopWorkingPath",wpath=".",inpts.file=inpts.shiny.file)
if (wpath %in% names(wpaths)) wpath <- wpaths[wpath]
if (!is.na(as.integer(wpath))) wpath <- wpaths[as.integer(wpath)]

                                    
tz=get.geotop.inpts.keyword.value("TimeZone",wpath=".",inpts.file=inpts.shiny.file)#"Etc/GMT-1" ## check on geotop.inpts
###
start <-  get.geotop.inpts.keyword.value("InitDateDDMMYYYYhhmm",
                                         date=TRUE,wpath=wpath,tz=tz) 
end <- get.geotop.inpts.keyword.value("EndDateDDMMYYYYhhmm01Run",
                                      date=TRUE,wpath=wpath,tz=tz)-days(1)
### Color Scale/Palette for GeoSpatial Coverages (Maps) 
val_theta <- seq(from=0,to=0.7,by=0.01)
pal_theta <- colorNumeric("YlGnBu",val_theta,na.color="#00000000") 
#dpsi <- 200
val_psi <- seq(from=-5*10^3,to=100*10^3,by=dpsi)
#psi_max <- 1*10^3
#psi_min <- -5*10^3
##pal_psi <- colorNumeric("RdBu",val_psi,na.color="#00000000") 
bins <- val_psi
bins[bins>psi_max] <- psi_max
bins[bins<psi_min] <- psi_min
bins <- c(-Inf,bins,Inf) |> unique() |> sort()
pal_psi <- colorBin("RdBu",val_psi,na.color="#00000000",bins=bins) 
##pal_psi <- colorNumeric("RdBu",val_psi,na.color="#00000000") 
### YlGnBu RdYlBu  "YlGnBu"
##pal_psi <- function(x,vmax=psi_max) {print(x); if (any(x>vmax,na.rm=TRUE)) {x[x>vmax] <- vmax};return(pal_psi0(x))}
##pal_psi <- pal_psi0
val_temp <- seq(from=-40,to=40,by=5)
pal_temp <- colorNumeric("RdYlBu",val_temp,reverse=TRUE,na.color="#00000000") 
val_snow <- seq(from=0,to=2000,by=10)
pal_snow <- colorNumeric("RdYlBu",val_snow,reverse=FALSE,na.color="#00000000") 
val_rad <- seq(from=0,to=4000,by=10)
pal_rad <- colorNumeric("RdYlBu",val_rad,reverse=TRUE,na.color="#00000000") 
val_iprec <- seq(from=0,to=200,by=10)
pal_iprec <- colorNumeric("YlGnBu",val_iprec,na.color="#00000000") 
###__###  BuGn
val_et <- seq(from=0,to=50,by=10)
pal_et <- colorNumeric("BuGn",val_et,na.color="#00000000")


### Colors (palette) For time series (this part is drafted)
colors_ts_obs <- NULL
colors_ts_point <- NULL ## "default"  ## NULL ## this is a 
colors_ts_z_point <- NULL
colors_ts_discharge <- NULL
colors_ts_basin <- NULL
###
pal_ts <- "Paired"



###############
###############
###############
## Variable keywords (GEO-SPATIAL MAP)
variables  <- list(
  ##!SOIL
  
  
  ##
  ## SEE geotopbricks::brickFromOutputSoil3DTensor
  Liquid_Soil_Water_content=list(brickFromOutputSoil3DTensor=list(x="SoilLiqContentTensorFile",one.layer=FALSE), addLegend=list(pal=pal_theta,values=val_theta)),
  Solid_Soil_Water_content=list(brickFromOutputSoil3DTensor=list(x="SoilIceContentTensorFile",one.layer=FALSE),addLegend=list(pal=pal_theta,values=val_theta)),
  Total_Soil_Water_pressure=list(brickFromOutputSoil3DTensor=list(x="SoilTotWaterPressTensorFile",one.layer=FALSE), addLegend=list(pal=pal_psi,values=val_psi)),  
  Liquid_Soil_Water_pressure=list(brickFromOutputSoil3DTensor=list(x="SoilLiqWaterPressTensorFile",one.layer=FALSE),addLegend=list(pal=pal_psi,values=val_psi)),   
  Soil_Averaged_Temperature=list(brickFromOutputSoil3DTensor=list(x="SoilAveragedTempTensorFile",one.layer=FALSE),addLegend=list(pal=pal_temp,values=val_temp)),
  
 
 ## TO DO 
 
 # ! SNOW
  SWEMapFile=list(brickFromOutputSoil3DTensor=list(x="SWEMapFile",one.layer=TRUE),addLegend=list(pal=pal_snow,values=val_snow)), ####= "output-maps/SWE"
  SnowDepthMapFile=list(brickFromOutputSoil3DTensor=list(x="SnowDepthMapFile",one.layer=TRUE),addLegend=list(pal=pal_snow,values=val_snow)), #########=list(x="SnowDepthMapFile,one.layer=TRUE)  ###### = "output-maps/snowdepth"
  SnowMeltedMapFile=list(brickFromOutputSoil3DTensor=list(x="SnowMeltedMapFile",one.layer=TRUE),addLegend=list(pal=pal_snow,values=val_snow)), #############  #SnowMeltedMapFile=list(x="SnowMeltedMapFile= "output-maps/snowmelt"
 # 
 # ! SURFACE
 # NetShortwaveRadiationMapFile = "output-maps/SWnet"
 # InShortwaveRadiationMapFile= "output-maps/SWin"
 # NetLongwaveRadiationMapFile = "output-maps/LWnet"
 # InLongwaveRadiationMapFile= "output-maps/LWin"
 # NetRadiationMapFile= "output-maps/RadNet"
 
 
  ## TO DO :
 NetShortwaveRadiationMapFile=list(brickFromOutputSoil3DTensor=list(x="NetShortwaveRadiationMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 InShortwaveRadiationMapFile=list(brickFromOutputSoil3DTensor=list(x="InShortwaveRadiationMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 NetLongwaveRadiationMapFile=list(brickFromOutputSoil3DTensor=list(x="NetLongwaveRadiationMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 InLongwaveRadiationMapFile=list(brickFromOutputSoil3DTensor=list(x="InLongwaveRadiationMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 NetRadiationMapFile=list(brickFromOutputSoil3DTensor=list(x="NetRadiationMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 ###
 # SurfaceHeatFluxMapFile = "output-maps/EB"
 # SurfaceSensibleHeatFluxMapFile = "output-maps/H"
 # SurfaceLatentHeatFluxMapFile = "output-maps/LE"
 # EvapotranspirationFromSoilMapFile = "output-maps/ET"
 # 
 
 EvapotranspirationFromSoilMapFile=list(brickFromOutputSoil3DTensor=list(x="EvapotranspirationFromSoilMapFile",one.layer=TRUE),addLegend=list(pal=pal_et,values=val_et)),
 SurfaceHeatFluxMapFile=list(brickFromOutputSoil3DTensor=list(x="SurfaceHeatFluxMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 SurfaceSensibleHeatFluxMapFile=list(brickFromOutputSoil3DTensor=list(x="SurfaceSensibleHeatFluxMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 SurfaceLatentHeatFluxMapFile=list(brickFromOutputSoil3DTensor=list(x="SurfaceLatentHeatFluxMapFile",one.layer=TRUE),addLegend=list(pal=pal_rad,values=val_rad)),
 
 # ! METEO
 # PrecipitationMapFile = "output-maps/Prec"
 # NetPrecipitationFile = "output-maps/Pnet" MISSING ? 
 # AirTempMapFile = "output-maps/Ta"
 ##OutputMeteoMaps
 AirTempMapFile=list(brickFromOutputSoil3DTensor=list(x="AirTempMapFile",one.layer=TRUE),addLegend=list(pal=pal_temp,values=val_temp)),
 NetPrecipitationMapFile=list(brickFromOutputSoil3DTensor=list(x="NetPrecipitationMapFile",one.layer=TRUE),addLegend=list(pal=pal_iprec,values=val_iprec)),
 PrecipitationMapFileTOTAL=list(brickFromOutputSoil3DTensor=list(x="PrecipitationMapFile",secondary.suffix="TOTAL",one.layer=TRUE),addLegend=list(pal=pal_iprec,values=val_iprec)),
 PrecipitationMapFileSNOW=list(brickFromOutputSoil3DTensor=list(x="PrecipitationMapFile",secondary.suffix="SNOW",one.layer=TRUE),addLegend=list(pal=pal_iprec,values=val_iprec))
 
### SnowMeltedMapFile=list(brickFromOutputSoil3DTensor=list(x="SnowMeltedMapFile",one.layer=TRUE),addLegend=list(pal=pal_snow,values=val_snow))
 
 
)

## timestep of each map: the output-interval keyword of its GEOtop keyword (e.g. OutputSnowMaps for SnowDepthMapFile)
for (iv in names(variables)) {
  if (is.null(variables[[iv]]$brickFromOutputSoil3DTensor$timestep))
    variables[[iv]]$brickFromOutputSoil3DTensor$timestep <-
      geotop_output_mapfile_timestep_keyword(variables[[iv]]$brickFromOutputSoil3DTensor$x)
  ## 2D maps have one layer: avoids reading SoilLayerThicknesses (and its warning)
  if (isTRUE(variables[[iv]]$brickFromOutputSoil3DTensor$one.layer) && is.null(variables[[iv]]$brickFromOutputSoil3DTensor$layers))
    variables[[iv]]$brickFromOutputSoil3DTensor$layers <- 1
}

## keep only the maps that GEOtop writes, i.e. whose keyword has a value in the reference run's geotop.inpts
declared_kw <- tryCatch(declared.geotop.inpts.keywords(wpath = wpath), error = function(e) NULL)
if (!is.null(declared_kw) && nrow(declared_kw) > 0) {
  declared_kw <- declared_kw$Keyword[!is.na(declared_kw$Value) & nzchar(trimws(declared_kw$Value))]
  is_declared <- vapply(variables, function(v) v$brickFromOutputSoil3DTensor$x %in% declared_kw, logical(1))
  if (any(!is_declared))
    message("Map variables not available (keyword without value in geotop.inpts): ",
            paste(names(variables)[!is_declared], collapse = ", "))
  if (any(is_declared)) variables <- variables[is_declared]
}

variable_default <- "Total_Soil_Water_pressure" ####"SnowDepthMapFile" ##"Total_Soil_Water_pressure"## replaced for LWF exemples
if (!(variable_default %in% names(variables))) variable_default <- names(variables)[1]
# ### VARIABLE SOIL PROFILE 
# SoilTempProfileFile="output-tabs/soiltemp"
# SoilLiqContentProfileFile = "output-tabs/thetaliq" 
# SoilIceContentProfileFile = "output-tabs/thetaice" 
# SoilIceContentProfileFile = "output-tabs/thetaice" 
# SoilLiqWaterPressProfileFile = "output-tabs/psiliq"
# SoilTotWaterPressProfileFile = "output-tabs/psitot"
variables_profile <- c("SoilAveragedTempProfileFile","SoilLiqContentProfileFile","SoilIceContentProfileFile","SoilIceContentProfileFile",
                      "SoilLiqWaterPressProfileFile", 
                      "SoilTotWaterPressProfileFile")

names(variables_profile) <- variables_profile
variables_profile <- lapply(variables_profile,function(x){list(variable=x)})

variable_profile_default <- names(variables_profile)[6]

time_default <- start+seconds(as.numeric(end-start,unit="secs")*0.8)
time0_default <- start+seconds(as.numeric(end-start,unit="secs")*0.15)
basemaps <- get.geotop.inpts.keyword.value("BaseMaps",wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")
if (is.null(basemaps)) basemaps <- c("OpenTopoMap","Esri.WorldImagery")

### WEATHER STATIONS
suffixes_keyword <- "MeteoAndControlPointsSuffixes"
suffixes <- get.geotop.inpts.keyword.value(suffixes_keyword,wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")
if (is.null(suffixes)) suffixes=c("Code","Name","Elevation")
###
suffixes_bz_keyword <- "MeteoAndControlPointsSuffixesForBZ"
suffixes_bz <- get.geotop.inpts.keyword.value(suffixes_bz_keyword,wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")
if (is.null(suffixes_bz)) suffixes_bz=c("Code","Name_DE","Name_IT","Elevation")
is_bz <- get.geotop.inpts.keyword.value("IsBZ",wpath=".",inpts.file=inpts.shiny.file,numeric=TRUE)
if (is.null(is_bz)) is_bz <- 0
if (is_bz==1) suffixes <- suffixes_bz



meteo <- get.geotop.points(prefix="MeteoStation",suffixes=suffixes,wpath=wpath)

if (is.null(meteo$MeteoStationName)) {
  
  meteo$MeteoStationName <- paste(meteo$MeteoStationName_DE,meteo$MeteoStationName_IT,sep="/")
  
}
meteo <- meteo %>% st_transform(crs=4326)




bbox <- st_bbox(meteo)
west <- bbox$xmin %>% as.numeric()
south <- bbox$ymin %>% as.numeric()
east <- bbox$xmax %>% as.numeric()
north <- bbox$ymax %>% as.numeric()
 
## METEO HEADER 
nDate <- get.geotop.inpts.keyword.value("HeaderDateDDMMYYYYhhmmMeteo",wpath=wpath)
if(is.null(nDate)) nDate <- "Date"
#    HeaderDateDDMMYYYYhhmmMeteo="Date"



#    HeaderIPrec="N"
nIPrec <- get.geotop.inpts.keyword.value("HeaderIPrec",wpath=wpath)
#if(is.null(nIPrec)) nIPrec <- "IPrec"


#    HeaderWindVelocity="WG"
nWindVelocity <- get.geotop.inpts.keyword.value("HeaderWindVelocity",wpath=wpath)
#if(is.null(nWindVelocity)) nWindVelocity <- "WindVelocity"


#    HeaderWindDirection="WR"
nWindDirection <- get.geotop.inpts.keyword.value("HeaderWindDirection",wpath=wpath)
#if(is.null(nWindDirection)) nWindDirection <- "WindDirection"

#    HeaderRH="LF"
nRH <- get.geotop.inpts.keyword.value("HeaderRH",wpath=wpath)
#if(is.null(nRH)) nRH <- "RH"

#    HeaderAirTemp="LT"
nAirTemp <- get.geotop.inpts.keyword.value("HeaderAirTemp",wpath=wpath)
#if(is.null(nAirTemp)) nAirTemp <- "AirTemp"

#    HeaderSWglobal="GS"
nSWglobal <- get.geotop.inpts.keyword.value("HeaderSWglobal",wpath=wpath)
#if(is.null(nSWglobal)) nSWglobal <- "nSWglobal"

#    HeaderSWglobal="GS"
nSWglobal <- get.geotop.inpts.keyword.value("HeaderSWglobal",wpath=wpath)
#if(is.null(nSWglobal)) nSWglobal <- "nSWglobal"

#    HeaderLWin = "LWin"
nLWin <- get.geotop.inpts.keyword.value("HeaderLWin",wpath=wpath)
#if(is.null(nLWin)) nLWin <- "nLWin"

#    HeadernSWdiffuse = "nSWdiffuse"
nSWdiffuse <- get.geotop.inpts.keyword.value("HeaderSWdiffuse",wpath=wpath)
#if(is.null(nSWdiffuse)) nLWin <- "nSWdiffuse"

#    HeadernSWdirect = "nSWdirect"
nSWdirect <- get.geotop.inpts.keyword.value("HeaderSWdirect",wpath=wpath)
#if(is.null(nSWdirect)) nLWin <- "nSWdirect"

#    HeaderCloudSWTransmissivity="CloudTrans"
nCloudTrans <- get.geotop.inpts.keyword.value("HeaderCloudSWTransmissivity",wpath=wpath)
#if(is.null(nCloudTrans)) nCloudTrans <- "nCloudTrans"





nMeteoVars <- c(nIPrec,nAirTemp,nRH,nWindVelocity,nWindDirection,nSWglobal,nCloudTrans)


## CHECK POINTS
maxcrec <- 10
checkpoints <- get.geotop.points(prefix="CoordinatePoint",suffixes=c("ID","Name","Elevation"),wpath=wpath)
checkpoints$ID <- as.numeric(checkpoints$CoordinatePointID)
##checkpoints$CoordinatePointElevation <- as.numeric(NA)
checkPointDefault <- get.geotop.inpts.keyword.value("CheckPointDefault", wpath=".",
                                                    inpts.file=inpts.shiny.file, numeric=TRUE)
if (is.null(checkPointDefault) || !(checkPointDefault %in% checkpoints$ID))
  checkPointDefault <- checkpoints$ID[1]

checkpoints <- checkpoints %>% st_transform(crs=4326)
###
date_field_ckp <- "Date12.DDMMYYYYhhmm." ## It's a peculiarity of thias simulation.
checkpoint_key <- "PointOutputFile"

checkpoint_data <- get.geotop.inpts.keyword.value(checkpoint_key,date_field=date_field_ckp,wpath=wpath,data.frame=TRUE,
                                        level=1,tz=tz,ContinuousRecovery= maxcrec)
checkpoint_data_z <- get.geotop.inpts.keyword.value(variable_profile_default,date_field=date_field_ckp,wpath=wpath,data.frame=TRUE,
                                                                 level=1,tz=tz,ContinuousRecovery= maxcrec,zlayer.formatter="z%04d")
####
zlayers <- 1:length(names(checkpoint_data_z))
names(zlayers) <- names(checkpoint_data_z)
## soil-profile panel: at most max_profile_layers layers are plotted (the first selected ones in depth order);
## the value can be set with the keyword MaxSoilProfileLayers in geotop.shiny.inpts (default 4)
max_profile_layers <- get.geotop.inpts.keyword.value("MaxSoilProfileLayers",wpath=".",inpts.file=inpts.shiny.file,numeric=TRUE)
if (length(max_profile_layers) != 1 || is.na(max_profile_layers)) max_profile_layers <- 4
zlayers_default <- head(zlayers, max_profile_layers)
###
obspoint_key <-  "PointObservationFile" 
obspoint_date_field <- date_field_obs <- "PointObservationDateTimeField"|> get.geotop.inpts.keyword.value(wpath=wpath)
obspoint_data <- get.geotop.inpts.keyword.value(obspoint_key,date_field=date_field_obs,wpath=wpath,data.frame=TRUE,
                                                  level=1,tz=tz,ContinuousRecovery= maxcrec)

### Date12[DDMMYYYYhhmm],JulianDayFromYear0[days],
###TimeFromStart[days],Simulation_Period,Run,IDpoint,Psnow_over_canopy[mm],
### Prain_over_canopy[mm],Psnow_under_canopy[mm],Prain_under_canopy[mm],Prain_rain_on_snow[mm],
###Wind_speed[m/s],Wind_direction[deg],Relative_Humidity[-],Pressure[mbar],Tair[C],Tdew[C],Tsurface[C],
###Tvegetation[C],Tcanopyair[C],Surface_Energy_balance[W/m2],Soil_heat_flux[W/m2],SWin[W/m2],SWbeam[W/m2],SWdiff[W/m2],
###LWin[W/m2],LWin_min[W/m2],LWin_max[W/m2],SWnet[W/m2],LWnet[W/m2],H[W/m2],LE[W/m2],Canopy_fraction[-],LSAI[m2/m2],
###z0veg[m],d0veg[m],Estored_canopy[W/m2],SWv[W/m2],LWv[W/m2],Hv[W/m2],LEv[W/m2],Hg_unveg[W/m2],LEg_unveg[W/m2],
###Hg_veg[W/m2],LEg_veg[W/m2],Evap_surface[mm],Trasp_canopy[mm],Water_on_canopy[mm],Snow_on_canopy[mm],Qvegetation[-],
###Qsurface[-],Qair[-],Qcanopyair[-],LObukhov[m],LObukhovcanopy[m],Wind_speed_top_canopy[m/s],Decay_of_K_in_canopy[-],
####SWup[W/m2],LWup[W/m2],Hup[W/m2],LEup[W/m2],snow_depth[mm],snow_water_equivalent[mm],snow_density[kg/m3],snow_temperature[C],
####snow_melted[mm],snow_subl[mm],snow_blown_away[mm],snow_subl_while_blown[mm],glac_depth[mm],glac_water_equivalent[mm],glac_density[kg/m3],glac_temperature[C],glac_melted[mm],glac_subl[mm],lowest_thawed_soil_depth[mm],highest_thawed_soil_depth[mm],lowest_water_table_depth[mm],highest_water_table_depth[mm]
nn_checkpoint_vars <- names(checkpoint_data)

###
nn_checkpoint_vars_default_key <- "PointVariableDefault"
nn_checkpoint_vars_default <- get.geotop.inpts.keyword.value(nn_checkpoint_vars_default_key,wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")
###
if (is.null(nn_checkpoint_vars_default)) nn_checkpoint_vars_default <- nn_checkpoint_vars[str_detect(nn_checkpoint_vars,".mm.")]



# 
nn_obspoint_vars <- names(obspoint_data)
nn_obspoint_vars_default <- nn_obspoint_vars


## DISCHARGE DATA

## date field of the DischargeFile (can be set in geotop.shiny.inpts)
date_field_discharge <- get.geotop.inpts.keyword.value("DischargeDateField",wpath=".",inpts.file=inpts.shiny.file)
if (is.null(date_field_discharge)) date_field_discharge <- "DATE.day.month.year.hour.min."
discharge_keyword <- "DischargeFile"
discharge_data <- get.geotop.inpts.keyword.value(discharge_keyword,date_field=date_field_discharge,wpath=wpath,data.frame=TRUE,level=1,tz=tz,formatter = "",ContinuousRecovery = maxcrec) ## only one file
                                                 
                                                 ###
nn_discharge_vars_default_key <- "DischargeVariableDefault"
nn_discharge_vars_default <- get.geotop.inpts.keyword.value(nn_discharge_vars_default_key,wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")
nn_discharge_vars <- names(discharge_data)
if (is.null(nn_discharge_vars_default)) nn_discharge_vars_default <- nn_discharge_vars[str_detect(nn_discharge_vars,"Q")]

obsdischarge_key <- "DischargeObservationFile"
## observed discharge is optional: the app must start also without DischargeObservationFile
obsdischarge_data <- tryCatch(get.geotop.inpts.keyword.value(obsdischarge_key,date_field=date_field_obs,wpath=wpath,data.frame=TRUE,
                                                    formatter="",
                                                    tz=tz,ContinuousRecovery = maxcrec),
                              error=function(e) NULL)
nn_obsdischarge_vars <- names(obsdischarge_data)
if (is.null(nn_obsdischarge_vars)) nn_obsdischarge_vars <- character(0)
nn_obsdischarge_vars_default <- nn_obsdischarge_vars
##INDSERIRE IN INPUT (UI) 

### BASIN FILE
## Goodness-of-fit table: one row per simulated series (sims: named list of vectors).
## Series without enough simultaneous obs/sim values get NA; N is the number of common values.
gof_table <- function(obs, sims, indices = c("NSE","KGE","PBIAS %","RMSE","MAE"), min_points = 2) {
  rows <- lapply(sims, function(sim) {
    nok <- sum(!is.na(obs) & !is.na(sim))
    out <- setNames(rep(NA_real_, length(indices)), indices)
    g <- if (nok >= min_points) tryCatch(gof(obs = obs, sim = sim), error = function(e) NULL) else NULL
    if (!is.null(g)) {
      g <- setNames(as.numeric(g), rownames(g))
      ii <- intersect(indices, names(g))
      out[ii] <- g[ii]
    }
    c(N = nok, out)
  })
  out <- as.data.frame(do.call(rbind, rows), check.names = FALSE)
  rownames(out) <- names(sims)
  out
}

## Styles of the GEOtop runs, shared by the discharge and soil-profile plots:
## reference run green (thickest), two best-KGE runs blue and brown (thick),
## other runs light desaturated colors (thin). 'pastel' is the run's light color, always available.
## runs: run names (basename of the working paths); kge: named KGE values (names = runs) or NULL.
run_styles <- function(runs, ref_run, kge = NULL) {
  pastel <- grDevices::hcl(h = seq(15, 375, length.out = length(runs) + 1)[seq_along(runs)], c = 30, l = 75)
  st <- lapply(setNames(seq_along(runs), runs), function(i)
    list(color = pastel[i], pastel = pastel[i], width = 1, tag = "", highlighted = FALSE))
  if (!is.null(kge)) kge <- kge[!is.na(kge) & names(kge) %in% runs]
  kge_txt <- function(r) if (length(kge) > 0 && r %in% names(kge))
    sprintf("KGE = %.2f, rank %d of %d", kge[[r]], sum(kge > kge[[r]]) + 1, length(kge)) else ""
  best <- head(names(sort(kge[names(kge) != ref_run], decreasing = TRUE)), 2)   # KGE optimum is 1 (maximum)
  cols <- c("#1f78b4", "#8c510a"); tags <- c("best", "2nd best")
  for (k in seq_along(best))
    st[[best[k]]] <- modifyList(st[[best[k]]], list(color = cols[k], width = 3, highlighted = TRUE,
                                                     tag = sprintf("%s, %s", tags[k], kge_txt(best[k]))))
  if (ref_run %in% runs)
    st[[ref_run]] <- modifyList(st[[ref_run]], list(color = "#33a02c", width = 4, highlighted = TRUE,
                                                     tag = paste0("reference", if (nzchar(kge_txt(ref_run))) paste0(", ", kge_txt(ref_run)) else "")))
  st
}

date_field_basin <- "Date12.DDMMYYYYhhmm."
basin_keyword <- "BasinOutputFile"
basin_data <- get.geotop.inpts.keyword.value(basin_keyword,date_field=date_field_basin,wpath=wpath,data.frame=TRUE,
                                                 level=1,tz=tz,formatter = "",ContinuousRecovery = maxcrec) ## only one file) ## only one file
nn_basin_vars <- names(basin_data)
nn_basin_vars_default <- nn_basin_vars[str_detect(nn_basin_vars,".mm.")]

## Scalar Parameters 

ScalarParameters <- get.geotop.inpts.keyword.value("ScalarParameter",wpath=".",inpts.file=inpts.shiny.file,vector_sep=",")
## UI SETTINGS 

scalebar_position <- get.geotop.inpts.keyword.value("ScaleBarPosition",wpath=".",inpts.file=inpts.shiny.file)
if (is.null(scalebar_position))  scalebar_position="topleft"


## ---------------------------------------------------------------------------
## Meteo plot helpers
## ---------------------------------------------------------------------------

## Dygraph showing only the series that are present (and not all NA) in meteodf.
## series: list of list(name, label, color, axis = "y"/"y2", step, fill)
meteo_dygraph <- function(meteodf, series, main, ylab = c(y = "", y2 = ""),
                          msg = "None of the requested variables is available in the MeteoFile") {
  series <- Filter(function(s) length(s$name) == 1 && s$name %in% names(meteodf) &&
                     any(!is.na(coredata(meteodf[, s$name]))), series)
  validate(need(length(series) > 0, msg))

  axes <- vapply(series, function(s) if (is.null(s$axis)) "y" else s$axis, "")
  if (!any(axes == "y")) { axes[] <- "y"; ylab["y"] <- ylab["y2"] }   # no "orphan" y2 axis

  dd <- dygraph(meteodf[, vapply(series, `[[`, "", "name"), drop = FALSE], main = main)
  for (i in seq_along(series)) {
    s <- series[[i]]
    dd <- dySeries(dd, s$name, label = s$label, color = s$color, axis = axes[i],
                   stepPlot = isTRUE(s$step), fillGraph = isTRUE(s$fill))
  }
  dd <- dyAxis(dd, "y", label = ylab[["y"]])
  if (any(axes == "y2")) dd <- dyAxis(dd, "y2", label = ylab[["y2"]])
  dd %>% dyRangeSelector() %>% dyOptions(drawGapEdgePoints = FALSE)
}

## Plot title for a meteo station
meteo_title <- function(what, st)
  sprintf("%s vs time at %s (%s) Elevation %s m", what,
          st$MeteoStationName, st$MeteoStationCode, st$MeteoStationElevation)
