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
library(hydroGOF)
source('./global.R')









# Define server logic required to draw a histogram
function(input, output, session) {
  
  ## Stato per sessione (sostituisce le assegnazioni globali <<-)
  sel <- reactiveValues(
    meteo  = paste0("meteo_", meteo$MeteoStationCode[min(5, nrow(meteo))]), ## ultima stazione meteo cliccata
   ## checkp = sprintf("check%03d", checkpoints$ID[1]),                       ## ultimo control point cliccato
    checkp = sprintf("check%03d", checkPointDefault),   ## control point di default (da geotop.shiny.inpts)
    raster = NULL,                                                          ## ultimo raster caricato in geotop_map()
    layer  = 1                                                              ## layer visualizzato
  )
  
  ## Static Vsualization
  output$image_logo <-  renderImage({
    list(src = "logo/geotop_logo.jpg",
         alt = "This is alternate text"
    )
  }, deleteFile = FALSE)
  
  ## Dynamic Visualization
  output$meteo_station_table <- renderTable({
    if (input$meteo) {
      print(meteo)
      meteo %>% as.data.frame() %>% select(-geometry)
    } else {
      NULL
    }  
  })
  
  
  output$map2 <- renderLeaflet({ 
    
    
    
    outleaf <- leaflet() %>% addProviderTiles(input$basemap) %>% addScaleBar(position=scalebar_position)
    outleaf %>% fitBounds(west, south, east, north) 
    ##setView((east+west)/2,(north+south)/2,zoom=7)
    ##fitBounds(west, south, east, north) 
  })
  
  geotop_map <- reactive({ 
    fun_name <- "brickFromOutputSoil3DTensor"
    print(input$variable)
    #  if (is.null(input$variable)) {
    #    args <- variables[[variable_default]][[fun_name]]
    #  } else {
    args <- variables[[input$variable]][[fun_name]]
    #  }  
    
    args$wpath <- wpath
    print(input$time)
    
    args$when <- input$time
    args$zlayer.formatter <- "z%04d"
    print(args)
    outvar <- try(do.call(what=fun_name,args=args),silent=TRUE)
    if (class(outvar) %in% c("RasterBrick","RasterStack","RasterLayer")) {
      
      add_outvar <- TRUE
    } else {
      
      add_outvar <- FALSE
      
    }
    
    ## control 
    outleaf <- leafletProxy("map2") %>% addProviderTiles(input$basemap) 
    north <- input$map2_bounds$north
    south <- input$map2_bounds$south
    east <-  input$map2_bounds$east
    west <-  input$map2_bounds$west
    outleaf <- outleaf %>% fitBounds(west, south, east, north) 
    legend_name <- "addLegend"
    args_legend <- variables[[input$variable]][[legend_name]]
    ###str(args_legend)
    
    if (is.null(args_legend$colors) & is.null(args_legend$pal)) {
      args_legend$values <-  values(outvar)
      args_legend$pal <- colorNumeric("OrRd",args_legend$values)
      
      #    args_legend$colors <- rgb(t(col2rgb(palette())) / 255)
      #    args_legend$labels = palette()
    } 
    ##ards_legend$par mandatory???
    ## print(args_legend$pal)
    print("ba")
    args_legend$layerId <- "legend"
    if (args$one.layer==TRUE) { 
      input_layer <- 1 
    } else {
      input_layer <- as.numeric(input$layer)
    }  
    sel$raster <- if (add_outvar) outvar else NULL
    sel$layer  <- input_layer
    outleaf <- outleaf %>% removeControl(layerId=args_legend$layerId) %>% removeControl(layerId="meteostations")
    if (add_outvar)outleaf <- outleaf %>% addRasterImage(outvar[[input_layer]],opacity=0.7,colors=args_legend$pal,method="ngb")
    args_legend$map <- outleaf
    
    if (is.null(args_legend$title)) {
      args_legend$title <- paste(input$variable,names(outvar)[input_layer],sep="_")
    }  
    print("HERE!4533@#")
    print(2)
    ## mod args_legend <-- args_legend
    ##outleaf <- outleaf %>% do.call(what=addLegend,args=args_legend)
    outleaf <-  do.call(what="addLegend",args=args_legend)
    ## print("HERE!33@#")
    ##  print(input$meteo)
    if (input$meteo) {
      
      
      outleaf <- outleaf %>% addMarkers(data=meteo,layerId=paste0("meteo_",meteo$MeteoStationCode),icon=icons("icons/meteorology.png",iconWidth=30)) 
    }  else for (itm in paste0("meteo_",meteo$MeteoStationCode)) {
      print(itm)
      outleaf <- outleaf %>% removeMarker(layerId=itm)
    }
    
    
    
    print(input$checkpoints)
    if (input$checkpoints) {
      
      
      outleaf <- outleaf %>% addMarkers(data=checkpoints,layerId=sprintf("check%03d",checkpoints$ID),icon=icons("icons/line-chart.png",iconWidth=30)) 
    } else for (itm in sprintf("check%03d",checkpoints$ID)) {
      print(itm)
      outleaf <- outleaf %>% removeMarker(layerId=itm)
    }
    outleaf 
    
    
  })
  
  output$dd_prec_temp <- renderDygraph({weather_station_precipitation_temperature()}) 
  output$dd_sw_global_rh <- renderDygraph({weather_station_sw_global_cluod_rh()})
  output$dd_wind <- renderDygraph({weather_station_wind()})
  output$dd_discharge <- renderDygraph({discharge_plot()$dd})
  output$gof_discharge <- DT::renderDataTable({discharge_plot()$gof})
  output$dd_checkpoint <- renderDygraph({checkpoints_timeseries()$dd})
  output$gof_checkpoint <- DT::renderDataTable({checkpoints_timeseries()$gof})
  output$scalar_par_table <- DT::renderDataTable({checkpoints_timeseries()$scal_par_t})
  output$dd_checkpoint_profile <- renderDygraph({checkpoints_timeseries_profile()})
  output$dd_basin <- renderDygraph({basin_plot()})
  
  ## WEATHER  STATION AND CHACKPOINTS POPUP CODE
  marker_click <- reactive ({
    
    ## TO DO
    event <- input$map2_marker_click
    print("a")
    print(event)
    print("b")
    if (is.null(event))
      return()
    
    ##  isolate({
    id <- event$id
    
    
    level <- which(sprintf("check%03d",checkpoints$ID)==id)
    if (length(level)>0) {
      sel$checkp <- sprintf("check%03d",checkpoints$ID[level])
      clicked <- checkpoints[level,] 
      popup <- paste(paste(names(clicked),clicked,sep=" : "),collapse="; ")
      outleaf <-  map <- leafletProxy("map2") %>% clearPopups() %>% addPopups(data=clicked,popup=popup) ###lng=coords0$lng,lat=coords0$lat
    } 
    level <- which(paste0("meteo_",meteo$MeteoStationCode)==id)
    if (length(level)>0) {
      sel$meteo <- paste0("meteo_",meteo$MeteoStationCode[level])
      clicked <- meteo[level,] 
      popup <- paste(paste(names(clicked),clicked,sep=" : "),collapse="; ")
      outleaf <-  map <- leafletProxy("map2") %>% clearPopups() %>% addPopups(data=clicked,popup=popup) ###lng=coords0$lng,lat=coords0$lat
      
      
    }
    outleaf
    
    
    
    
    
    
  })
  
  # ## WEATHER STATION TIME SERIRES DYNAMIC PLOT 
  weather_station_precipitation_temperature <- reactive ({
    
    ## TO DO
    id <- sel$meteo
    print(id)
    level <- which(paste0("meteo_",meteo$MeteoStationCode)==id)
    meteo_clicked <- meteo[level,] ###meteo[] %>% filter(paste0("meteo_",nMeteovar)==id) ## MeteoStationCode==id) ##all_locs[all_locs$location_code0==id,][1,]
    meteodf <- get.geotop.inpts.keyword.value("MeteoFile",wpath=wpath,data.frame=TRUE,
                                              level=level,start_date=input$time0,
                                              end_date=input$time,date_field = nDate,
                                              tz=tz)
    
    
    main <- sprintf("Precipitation Intensity/Air Temperature vs time at %s (%s) Elevation %s m ",   meteo_clicked$MeteoStationName,
                    meteo_clicked$MeteoStationCode,as.character(meteo_clicked$MeteoStationElevation))
    
    dd <- dygraph(meteodf[,c(nIPrec,nAirTemp)],main=main,ylab=nIPrec) %>% 
      dySeries(nIPrec,label="IPrec",stepPlot=TRUE,fillGraph=TRUE,color="blue") %>%  
      dySeries(nAirTemp, label="AirTemp",axis = 'y2',color="red",) %>%
      dyAxis(label="Air Temperatiore [deg C]",name="y2") %>% 
      dyAxis(label="Precipitation Intensity [mm/hr]",name="y") %>% 
      dyRangeSelector() %>% dyOptions(drawGapEdgePoints=FALSE)
    dd
  })
  weather_station_sw_global_cluod_rh <- reactive ({
    
    ## TO DO
    id <- sel$meteo
    level <- which(paste0("meteo_",meteo$MeteoStationCode)==id)
    meteo_clicked <- meteo[level,] ###meteo[] %>% filter(paste0("meteo_",nMeteovar)==id) ## MeteoStationCode==id) ##all_locs[all_locs$location_code0==id,][1,]
    meteodf <- get.geotop.inpts.keyword.value("MeteoFile",wpath=wpath,data.frame=TRUE,
                                              level=level,start_date=input$time0,
                                              end_date=input$time,date_field = nDate,
                                              tz=tz)
    print("test relative humidity")
    print(nRH)
    print(names(meteodf))
    print("test relative humidity")
    ##  SOLAR RADIATION , CLOUDTRANS AND RH
    meteodf[,nRH] <-  meteodf[,nRH]/100
    
    main <- sprintf("Global Short-Wave Radiation / CloudTrans / RH vs time at %s (%s) Elevation %s m ",   meteo_clicked$MeteoStationName,
                    meteo_clicked$MeteoStationCode,as.character(meteo_clicked$MeteoStationElevation))
    ## c(nRH,nSWglobal,nSWdirect,nnCloudTrans)
    nns <- c(nRH,nSWglobal,nSWdiffuse,nSWdirect,nLWin,nCloudTrans)
    if (!(nSWglobal %in% names(meteodf)) & all(c(nSWdirect,nSWdiffuse) %in% names(meteodf))) {
      
      meteodf0 <- as.data.frame(meteodf)
      meteodf0[,nSWglobal] <- meteodf[,nSWdiffuse]+meteodf[,nSWdirect]
      index_meteo <- index(meteodf)
      meteodf <- as.zoo(meteodf0)
      index(meteodf) <- index_meteo
      
    }
    nns <- c(nRH,nSWglobal,nSWdiffuse,nSWdirect,nLWin,nCloudTrans)
    inns <- which(names(meteodf) %in% nns)
    dd <- dygraph(meteodf[,inns],main=main,ylab=nSWglobal) %>% 
      dySeries(nSWglobal,stepPlot=FALSE,fillGraph=TRUE,color="#feb24c",axis="y",label="SWglobal") %>%  
      dySeries(nSWdiffuse,stepPlot=FALSE,fillGraph=TRUE,color="#e31a1c",axis="y",label="SWdiffuse") %>% 
      dySeries(nSWdirect,stepPlot=FALSE,fillGraph=TRUE,color="#931a1c",axis="y",label="SWdirect") %>%  
      dySeries(nRH, axis = 'y2',color="#2b8cbe",label="RH") %>%  dySeries(nCloudTrans, axis = 'y2',color="#756bb1",label="CloudTRans") %>%
      dyAxis(label="RH/CloudTRans [-]",name="y2") %>% 
      dyAxis(label="Solar Radiation Intensity [W/m^2]",name="y") %>% 
      dyRangeSelector() %>% dyOptions(drawGapEdgePoints=FALSE)
    
    dd
  })
  weather_station_wind <- reactive ({
    
    ## TO DO
    id <- sel$meteo
    level <- which(paste0("meteo_",meteo$MeteoStationCode)==id)
    meteo_clicked <- meteo[level,] ###meteo[] %>% filter(paste0("meteo_",nMeteovar)==id) ## MeteoStationCode==id) ##all_locs[all_locs$location_code0==id,][1,]
    meteodf <- get.geotop.inpts.keyword.value("MeteoFile",wpath=wpath,data.frame=TRUE,
                                              level=level,start_date=input$time0,
                                              end_date=input$time,date_field = nDate,
                                              tz=tz)
    
    
    ## PRECIPITATION SOLAR RADIATION , CLOUDTRANS AND RH
    
    main <- sprintf("Wind Speed / Direction  vs time at %s (%s) Elevation %s m ",   meteo_clicked$MeteoStationName,
                    meteo_clicked$MeteoStationCode,as.character(meteo_clicked$MeteoStationElevation))
    
    
    #x <- (0:360)/360*(2*pi)
    #plot(x,sin(x),type="l")
    #plot(x,asin(sin(x)),type="l")
    #is_north <- (cos(x)>0)
    print("TEAT WIND")
    print(nWindDirection)
    print("TEAT WIND")
    xtheta <- meteodf[,nWindDirection]/360*(2*pi)
    meteodf$WindAngle <- asin(sin(xtheta))/(2*pi)*360
    meteodf$WindNorth <- 90
    meteodf$WindNorth[cos(xtheta)<0] <- -90
    
    dd <- dygraph(meteodf[,c(nWindVelocity,"WindAngle","WindNorth")],main=main,ylab=nWindVelocity) %>% 
      dySeries(nWindVelocity,label="WindSp",axis = 'y',color="blue") %>%  
      dySeries("WindAngle",label="WindDir", axis = 'y2',color="green")  %>% 
      dyShadow("WindNorth",axis="y2",label="North/South") %>%
      dyAxis(label="North/South Angle  [deg Easting]",name="y2") %>% 
      dyAxis(label="speed [m/s]",name="y") %>% 
      dyRangeSelector() %>% dyOptions(drawGapEdgePoints=FALSE)
    
    dd
  }) 
  
  
  # ## CHECK POINT  TIME SERIRES DYNAMIC PLOT 
  checkpoints_timeseries <- reactive ({
    
    ## TO DO
    id <- sel$checkp
    print(id)
    level <- which(sprintf("check%03d",checkpoints$ID)==id)
    clicked <- checkpoints[level,] ###meteo[] %>% filter(paste0("meteo_",nMeteovar)==id) ## MeteoStationCode==id) ##all_locs[all_locs$location_code0==id,][1,]
    print(date_field_ckp)
    print(level)
    # ### checkpoint_data <- get.geotop.inpts.keyword.value(checkpoint_key,date_field=date_field_ckp,wpath=wpath,data.frame=TRUE,
    #                                                    level=level,tz=tz,ContinuousRecovery = maxcrec)
    #  rrchkp <- range(index(checkpoint_data))
    ##
    ### OBS POINT 
    # obspoint_data <- get.geotop.inpts.keyword.value(obspoint_key,date_field=date_field_obs,wpath=wpath,data.frame=TRUE,
    #                                                 level=level,tz=tz,ContinuousRecovery = maxcrec,start=rrchkp[1],end=rrchkp[2])
    # 
    ##obspoint_data2 <- obspoint_data[which(index(obspoint_data) %in% index(checkpoint_data))]
    # uu <- rbind(checkpoint_data,obspoint_data2)
    # Error in rbind(deparse.level, ...) : indexes overlap
    # > 
    #### INSERT HERE 
    #### ADD MULTI WPATH
    wpaths_s <- c(input$wpaths,wpath) |> unique()
    names(wpaths_s) <- basename(wpaths_s)
    wpaths_s <- c(input$wpaths,wpath) |> unique()
    
    ####print(maxwpaths)
    names(wpaths_s) <- basename(wpaths_s)
    ## COMMENTED by ec on 2026 03 13
    # if (!is.na(maxwpaths))  { 
    #   if (maxwpaths<length(wpaths_s)) wpaths_s <- wpaths_s[1:maxwpaths] 
    # }
    
    
    print("wpaths_s")
    print(wpaths_s)
    
    
    checkpoint_data_all <- NULL
    print("wpaths_s")
    print(wpaths_s)
    
    
    #####fg
    for (it in names(wpaths_s)) {
      wpath1 <- wpaths_s[it]
      print("WPATH:")
      print(wpath1)
      
      checkpoint_data <- get.geotop.inpts.keyword.value(checkpoint_key,date_field=date_field_ckp,wpath=wpath1,data.frame=TRUE,
                                                        level=level,tz=tz,ContinuousRecovery = maxcrec)
      print(as.integer(input$layerchkp))
      #####
      checkpoint_data <- checkpoint_data[,input$checkpoints_variables,drop=FALSE]
      names(checkpoint_data) <- paste(names(checkpoint_data),it,sep="_")
      if (is.null(checkpoint_data_all)) {
        checkpoint_data_all <- checkpoint_data
      } else {
        
        checkpoint_data_all <- merge(checkpoint_data_all,checkpoint_data)
        ##to do
        
      }
    }
    rrchkp <- range(index(checkpoint_data_all))
    ##
    ### OBS POINT 
    obspoint_data <- get.geotop.inpts.keyword.value(obspoint_key,date_field=date_field_obs,wpath=wpath,data.frame=TRUE,
                                                    level=level,tz=tz,ContinuousRecovery = maxcrec,start=rrchkp[1],end=rrchkp[2])
    ###DischargeObservationFile
    
    
    ### ### add observation time series .... 
    gofd <- NULL
    
    if (input$obs_flags_ckps) {
      
      
      sim_ts_data <- merge(checkpoint_data_all,obspoint_data[,input$obspoints_variables,drop=FALSE])
      
      
    } else {
      
      sim_ts_data <- checkpoint_data_all
    }
    print("here is merged!")
    sim_ts_data <- sim_ts_data
    ####
    if((length(input$obspoints_variables)>0) & (length(input$checkpoints_variables)>0)) {
      
      var_obs <- input$obspoints_variables[1]
      var_sim <- input$checkpoints_variables[1] 
      var_sims <- var_sim |> str_subset(string=names(sim_ts_data))
      
      gof_ts_data <- sim_ts_data[,c(var_obs,var_sims)]
      
      gof_ts_data_df <- gof_ts_data |> as.data.frame() # modd
      str(gof_ts_data_df)
      gof_ts_data_df0 <<- gof_ts_data_df
      ##
      gofl <- list()
      for (itgof in names(gof_ts_data_df)) {
        obsv  <- gof_ts_data[,1]
        simv <- gof_ts_data[,itgof]
        condobsvNA <- all(is.na(gof_ts_data[,1]))
        nok <- sum(!is.na(obsv) & !is.na(simv))
        ugof <- if (nok >= 2) tryCatch(gof(obs=obsv, sim=simv), error=function(e) NULL) else NULL
        ##if (is.null(ugof)) next 
        gofl[[itgof]] <- ugof
        # if (condobsvNA) {
        #   obsv <- 1:10
        #   simv <- obsv
        # }
        # print(obsv)
        # print(itgof)
      ##  itgof0 <<- itgof
      ##  obsv0 <<- obsv
      ##  simv0 <<- simv ##gof_ts_data[,itgof]
      ##  gof_ts_data0 <<- gof_ts_data
        # ugof  <- gof(obs=obsv,sim=simv)
        # if (condobsvNA) ugof[] <- NA 
        # gofl[[itgof]] <- ugof
        
      }
      gofd <- as.data.frame(gofl) |> t() |> as.data.frame()
      
      # rownames(gofd)
      # [1] "ME"      "MAE"     "MSE"     "RMSE"    "ubRMSE"  "NRMSE %" "PBIAS %"
      # [8] "RSR"     "rSD"     "NSE"     "mNSE"    "rNSE"    "wNSE"    "wsNSE"  
      # [15] "d"       "dr"      "md"      "rd"      "cp"      "r"       "R2"     
      # [22] "bR2"     "VE"      "KGE"     "KGElf"   "KGEnp"   "KGEkm"   "sKGE"   
      # [29] "APFB"    "HFB"    
      # > 
      gofind <- c("MAE","MSE","RMSE","KGE","PBIAS %")
      
      gofd <- gofd[,names(gofd) %in% gofind] ## EC 20251231
      ##lapply(obs=1:10,X=list(a=1:10,b=7+1:10),FUN=gof)
      ## prova 20251205
      
      ## INSERT GOF ANALYSIS
      
      
      
    }
    
    ####
    
    if (!is.null(colors_ts_point)) if (colors_ts_point=="default"){
      
      nncols <- names(sim_ts_data)
      lnumcols <- length(nncols)
      colors_ts_point <- colorNumeric("Paired",domain=c(0,lnumcols))(0:(lnumcols-1)) |> sample()
      
      
    }
    
    ## END add observation time series
    ## END add observation time series
    #### END ADD MULTI PATH
    
    
    ##### INSERT HERE 222
    
    main <- sprintf("Variables vs time at %s (%s) Elevation %s m ",   clicked$CoordinatePointName,
                    clicked$CoordinatePointID,clicked$CoordinatePointElevation)
    
    # if (input$obs_flags_ckps) {
    # sim_ts_data <- merge(checkpoint_data[,input$checkpoints_variables],obspoint_data[,input$obspoints_variables])
    # } else {
    #   
    #   sim_ts_data <- checkpoint_data[,input$checkpoints_variables]
    # }
    
    ## END add observation time series
    
    
    dd <- dygraph(sim_ts_data,main=main,ylab="Variable") %>% 
      dyRangeSelector() %>% dyOptions(colors=colors_ts_point)
    
    ###
    scal_par <- data.table(a=0:6,b=1)
    ####
    scal_par_v <- list()
    scal_par_n <- input$scalarpar
    names(scal_par_n) <- scal_par_n 
    ###
    
    for (itw in names(wpaths_s)) {
      scal_par_vtemp <- scal_par_n |> get.geotop.inpts.keyword.value(wpath=wpaths_s[itw],numeric=TRUE) |> unlist()
      scal_par_v[[itw]] <- scal_par_vtemp[scal_par_n]
    }
    scal_per_vn <- names(scal_par_v[[1]])
    scal_par_v <- scal_par_v |> as.data.table()
    ##nscal_par_v <- names(scal_par_v)
    scal_par_v$param <- scal_per_vn
    scal_par_v <- as.data.frame(scal_par_v)[unique(c("param",names(scal_par_v)))] |> as.data.table()
    
    scal_par <- scal_par_v
    ###
    
    print(scal_par_v)
    print(gofd)
    list(dd=dd,
         gof=gofd,scal_par_t=scal_par)
    ###
  })
  
  # ## CHECK POINT  TIME SERIRES (SOIL PROFILE) DYNAMIC PLOT 
  checkpoints_timeseries_profile <- reactive ({
    
    ## TO DO
    id <- sel$checkp
    print(id)
    level <- which(sprintf("check%03d",checkpoints$ID)==id)
    clicked <- checkpoints[level,] ###meteo[] %>% filter(paste0("meteo_",nMeteovar)==id) ## MeteoStationCode==id) ##all_locs[all_locs$location_code0==id,][1,]
    checkpoint_profile_key <- variables_profile[[input$variablechkp]]$variable
    
    
    #### ADD MULTI WPATH
    wpaths_s <- c(input$wpaths,wpath) |> unique()
    
    
    names(wpaths_s) <- basename(wpaths_s)
    ## COMMENTED by ecor on 2026 04 06
    # if (!is.na(maxwpaths))  {
    #   if (maxwpaths<length(wpaths_s)) wpaths_s <- wpaths_s[1:wpaths] 
    # }
    
    checkpoint_data_all <- NULL
    #####
    for (it in names(wpaths_s)) {
      wpath1 <- wpaths_s[it]
      checkpoint_data <- get.geotop.inpts.keyword.value(checkpoint_profile_key,date_field=date_field_ckp,wpath=wpath1,data.frame=TRUE,
                                                        level=level,tz=tz,ContinuousRecovery = maxcrec,formatter="%04d",zlayer.formatter="z%04d")
      print(as.integer(input$layerchkp))
      #####
      checkpoint_data <- checkpoint_data[,as.integer(input$layerchkp),drop=FALSE]
      names(checkpoint_data) <- paste(names(checkpoint_data),it,sep="_")
      if (is.null(checkpoint_data_all)) {
        checkpoint_data_all <- checkpoint_data
      } else {
        
        checkpoint_data_all <- merge(checkpoint_data_all,checkpoint_data)
        ##to do
        
      }
    }
    ### ### add observation time series .... 
    if (input$obs_flags_ckps_profile) {
      sim_ts_data <- merge(checkpoint_data_all,obspoint_data[,input$obspoints_variables,drop=FALSE])
    } else {
      
      sim_ts_data <- checkpoint_data_all
    }
    
    ## END add observation time series
    #### END ADD MULTI PATH
    
    main <- sprintf("Variable %s  vs time at %s (%s) Elevation %s m ", input$variablechkp,clicked$CoordinatePointName,
                    clicked$CoordinatePointID,clicked$CoordinatePointElevation)
    
    dd <- dygraph(sim_ts_data,main=main,ylab="Variable") %>% 
      dyRangeSelector() %>% dyOptions(colors=colors_ts_z_point)
    dd
    
    ######
    
    
    
    ######
  })
  
  
  
  background_map <- reactive({
    north <- input$map2_bounds$north
    south <- input$map2_bounds$south
    east <-  input$map2_bounds$east
    west <-  input$map2_bounds$west
    outleaf <- leafletProxy("map2")
    
    
    isolate({
      outleaf <- outleaf %>% fitBounds(west, south, east, north) 
      outleaf <- outleaf %>% addProviderTiles(input$basemap) 
      
      outleaf
      
      #### GET meteo data 
      #level <- 1:nmeteo
      
      ## set meteo data
      
      #meteo <- get.geotop.inpts.keyword.value("MeteoFile",wpath=wpath,data.frame=TRUE,
      ###                         level=level,start_date=start,end_date=end,tz=tz)
      
      
      
      
      
      
      
      
    })
    
    
  })
  # 
  # 
  
  ## DISCHARGE AT OUTLET: simulated (main + secondary runs) vs observed, with GOF table
  discharge_plot <- reactive({
    validate(need(length(input$discharge_variables) > 0, "Select at least one discharge variable"))

    wpaths_s <- c(input$wpaths, wpath) |> unique()
    names(wpaths_s) <- basename(wpaths_s)
    main_run <- basename(wpath)

    ## simulated discharge of each run (runs without the file or the variables are skipped)
    discharge_data_all <- NULL
    for (it in names(wpaths_s)) {
      discharge_data <- tryCatch(
        get.geotop.inpts.keyword.value(discharge_keyword, date_field = date_field_discharge, wpath = wpaths_s[it],
                                       data.frame = TRUE, start_date = input$time0, end_date = input$time,
                                       level = 1, tz = tz, formatter = "", ContinuousRecovery = maxcrec),
        error = function(e) NULL)
      vars <- intersect(input$discharge_variables, names(discharge_data))
      if (length(vars) == 0) {
        warning(sprintf("No discharge data for run %s: skipped", it))
        next
      }
      discharge_data <- discharge_data[, vars, drop = FALSE]
      names(discharge_data) <- paste(names(discharge_data), it, sep = "_")
      discharge_data_all <- if (is.null(discharge_data_all)) discharge_data else merge(discharge_data_all, discharge_data)
    }
    validate(need(!is.null(discharge_data_all), "No simulated discharge available for the selected runs/variables"))

    ## observed discharge (main run only): kept only if switched on and not all NA
    obs_data <- NULL
    if (isTRUE(input$obs_flags_discharge) && length(input$obsdischarge_variables) > 0) {
      rr <- range(index(discharge_data_all))
      obs_data <- tryCatch(
        get.geotop.inpts.keyword.value(obsdischarge_key, date_field = date_field_obs, wpath = wpath,
                                       data.frame = TRUE, formatter = "", tz = tz,
                                       ContinuousRecovery = maxcrec, start = rr[1], end = rr[2]),
        error = function(e) NULL)
      vars <- intersect(input$obsdischarge_variables, names(obs_data))
      if (length(vars) > 0) {
        obs_data <- obs_data[, vars, drop = FALSE]
        obs_data <- obs_data[, colSums(!is.na(coredata(obs_data))) > 0, drop = FALSE]
        if (NCOL(obs_data) > 0) names(obs_data) <- paste(names(obs_data), "obs", sep = "_")
      }
      if (length(vars) == 0 || NCOL(obs_data) == 0) obs_data <- NULL
    }
    plot_data <- if (is.null(obs_data)) discharge_data_all else merge(discharge_data_all, obs_data)

    ## GOF: first observed variable vs every run of the first selected discharge variable
    gofd <- NULL
    if (!is.null(obs_data)) {
      obs <- coredata(plot_data[, names(obs_data)[1]])
      var_sim <- input$discharge_variables[1]
      nsims <- names(discharge_data_all)[startsWith(names(discharge_data_all), paste0(var_sim, "_"))]
      if (length(nsims) > 0) {
        sims <- lapply(setNames(nsims, nsims), function(n) coredata(plot_data[, n]))
        ## first row: observations vs themselves, i.e. the optimum value of each index
        sims <- c(setNames(list(obs), paste(names(obs_data)[1], "(optimum)")), sims)
        gofd <- gof_table(obs, sims) |> round(3)
      }
    }

    ## highlighted series (thick lines): observations (black), reference run (green, thicker),
    ## two runs with the best KGE (blue, brown). Other series: thin, light desaturated colors when the GOF table exists.
    hl <- list()
    ref_name <- paste0(input$discharge_variables[1], "_", main_run)
    if (!is.null(obs_data)) hl[[names(obs_data)[1]]] <- list(color = "black", label = paste(names(obs_data)[1], "(observed)"))
    if (ref_name %in% names(plot_data)) {
      ref_kge <- ""
      if (!is.null(gofd) && ref_name %in% rownames(gofd) && !is.na(gofd[ref_name, "KGE"])) {
        all_kge <- gofd[-1, "KGE"]                               # all runs, without the optimum row
        ref_rank <- sum(all_kge > gofd[ref_name, "KGE"], na.rm = TRUE) + 1
        ref_kge <- sprintf(", KGE = %.2f, rank %d of %d", gofd[ref_name, "KGE"], ref_rank, sum(!is.na(all_kge)))
      }
      hl[[ref_name]] <- list(color = "#33a02c", label = sprintf("%s (reference%s)", ref_name, ref_kge))
    }
    if (!is.null(gofd)) {
      cand <- setdiff(rownames(gofd)[-1], ref_name)            # first row is obs vs obs (optimum)
      kge  <- setNames(gofd[cand, "KGE"], cand)
      kge  <- kge[!is.na(kge)]
      best <- head(names(kge)[order(kge, decreasing = TRUE)], 2) # KGE optimum is 1 (maximum)
      cols <- c("#1f78b4", "#8c510a"); tags <- c("best KGE", "2nd best KGE")
      for (k in seq_along(best))
        hl[[best[k]]] <- list(color = cols[k], label = sprintf("%s (%s = %.2f)", best[k], tags[k], kge[best[k]]))
    }

    dd <- dygraph(plot_data, main = sprintf("Discharge at outlet (main run: %s)", main_run),
                  ylab = "Discharge [m3/s]")
    ## other series: distinct but desaturated, light colors (close to grey), thin lines
    others <- setdiff(names(plot_data), names(hl))
    others_col <- setNames(grDevices::hcl(h = seq(15, 375, length.out = length(others) + 1)[seq_along(others)],
                                          c = 30, l = 75), others)
    for (nm in names(plot_data)) {
      if (nm %in% names(hl)) {
        dd <- dySeries(dd, nm, label = hl[[nm]]$label, color = hl[[nm]]$color,
                       strokeWidth = if (nm == ref_name) 4 else 3)
      } else if (!is.null(gofd)) {
        dd <- dySeries(dd, nm, color = others_col[[nm]], strokeWidth = 1)
      }
    }
    ## connectSeparatedPoints: obs and sim may have different time steps (NA after merge)
    dd <- dd %>% dyRangeSelector() %>%
      dyOptions(drawGapEdgePoints = FALSE, connectSeparatedPoints = TRUE, colors = colors_ts_discharge)

    list(dd = dd, gof = gofd)
  })
  basin_plot <- reactive({
    basin_data <- get.geotop.inpts.keyword.value(basin_keyword,date_field=date_field_basin,wpath=wpath,data.frame=TRUE,start_date=input$time0,
                                                 end_date=input$time,level=1,tz=tz,formatter="",ContinuousRecovery = maxcrec) ## only one file
    str(basin_data)
    str(input$basin_variables)
    basin_data <- basin_data[,input$basin_variables,drop=FALSE]
    dd <- dygraph(basin_data,ylab="Variables",main="Basin variable vs Time") %>% 
      dyRangeSelector() %>% dyOptions(drawGapEdgePoints=FALSE,colors=colors_ts_basin)
    
    dd
    
  })
  
  
  ## WEATHER  STATION AND CHACKPOINTS POPUP CODE ## TO DO 
  map_click <- reactive ({
    
    ## TO DO
    event <- input$map2_click
    print("a")
    print(event)
    print("b")
    if (is.null(event))
      return()
    
    ##  isolate({
    print(event)
    id <- event$id
    req(sel$raster)
    rr <- sel$raster[[sel$layer]]
    
    ## 20240309 TO DEVELOP
    xy <- st_point(unlist(event[c("lng","lat")])) %>% st_sfc(crs=4326) %>% st_transform(crs=crs(rr)) %>% st_coordinates()
    ival <- cellFromXY(rr,xy)
    val <- rr[ival]
    ## popup <- paste(paste0(names(event),unlist(event),sep="_"),collapse="; ")
    popup <- sprintf("value: %s",as.character(val))
    outleaf <- leafletProxy("map2") %>% clearPopups() %>% addPopups(lng=event$lng,lat=event$lat,popup=popup) ###lng=coords0$lng,lat=coords0$lat
    
    
    outleaf
    
    
    
    
    
    
  })
  
  
  
  
  
  
  
  observeEvent(input$basemap,{
    geotop_map()
    ##background_map()
  })
  
  
  
  
  
  
  
  observeEvent(input$variable,{geotop_map()})
  observeEvent(input$variable_map,{geotop_map()})
  observeEvent(input$obs_flags_ckps,{geotop_map()})
  observeEvent(input$obs_flags_ckps,{geotop_map()})
  observeEvent(input$obs_flags_ckps_profile,{geotop_map()})
  
  
  
  observeEvent(input$time,{geotop_map()})
  observeEvent(input$layer,{geotop_map()})
  observeEvent(input$meteo,{geotop_map()})
  observeEvent(input$checkpoints,{geotop_map()})
  observeEvent(input$layerchkp,{geotop_map()})
  observeEvent(input$wpaths,{geotop_map()})
  ##observeEvent(input$map2_marker_click,{weather_station_click()}) 
  ###observeEvent(input$map2_marker_click,{checkpoint_click()}) 
  observeEvent(input$map2_marker_click,{marker_click()}) 
  observeEvent(input$map2_click,{map_click()}) 
}