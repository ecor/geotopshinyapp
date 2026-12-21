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
  
  ## Per-session state (replaces the global <<- assignments)
  sel <- reactiveValues(
    meteo  = paste0("meteo_", meteo$MeteoStationCode[min(5, nrow(meteo))]), ## last clicked meteo station
    checkp = sprintf("check%03d", checkPointDefault),                        ## last clicked control point (default from geotop.shiny.inpts)
    rasters = NULL, ## all run rasters shown on the map (one layer per run)
    raster = NULL,                                                           ## last raster loaded in geotop_map()
    layer  = 1                                                               ## displayed layer
  )

  ## Server-side validation of the inputs. Shiny does not check that a value sent by the browser
  ## is one of the choices offered in the user interface: only allowed values are used.
  valid_wpaths  <- reactive(intersect(input$wpaths, wpaths))                       # secondary runs: only those of MaxVGEOtopWorkingPaths
  valid_basemap <- reactive(if (isTRUE(input$basemap %in% basemaps)) input$basemap else basemaps[1])

  ## MeteoFile of the selected station: read once, shared by all meteo plots
  meteo_data <- reactive({
    level <- which(paste0("meteo_", meteo$MeteoStationCode) == sel$meteo)
    validate(need(length(level) == 1, "Meteo station not found"))
    list(station = meteo[level, ],
         df = get.geotop.inpts.keyword.value("MeteoFile", wpath = wpath, data.frame = TRUE,
                                             level = level, start_date = input$time0,
                                             end_date = input$time, date_field = nDate, tz = tz))
  })
  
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
    
    
    
    outleaf <- leaflet() %>% addProviderTiles(valid_basemap()) %>% addScaleBar(position=scalebar_position)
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
    req(isTRUE(input$variable %in% names(variables)))            # only map variables of the menu
    args <- variables[[input$variable]][[fun_name]]
    #  }  
    
    args$wpath <- wpath
    print(input$time)
    
    args$when <- input$time
    args$zlayer.formatter <- "z%04d"
    print(args)
    ## rasters of the main run and of the selected secondary runs: one selectable map layer per run
    runs_w <- c(wpath, valid_wpaths()) |> unique()
    names(runs_w) <- basename(runs_w)
    main_run <- basename(wpath)
    rasters <- list()
    for (it in names(runs_w)) {
      args_it <- args
      args_it$wpath <- runs_w[[it]]
      r <- try(do.call(what = fun_name, args = args_it), silent = TRUE)
      if (inherits(r, c("RasterBrick", "RasterStack", "RasterLayer"))) rasters[[it]] <- r
    }
    add_outvar <- length(rasters) > 0
    outvar <- if (main_run %in% names(rasters)) rasters[[main_run]] else if (add_outvar) rasters[[1]] else NULL
    
    ## control 
    outleaf <- leafletProxy("map2") %>% addProviderTiles(valid_basemap()) 
    north <- input$map2_bounds$north
    south <- input$map2_bounds$south
    east <-  input$map2_bounds$east
    west <-  input$map2_bounds$west
    outleaf <- outleaf %>% fitBounds(west, south, east, north) 
    legend_name <- "addLegend"
    args_legend <- variables[[input$variable]][[legend_name]]
    ###str(args_legend)
    
    if (is.null(args_legend$colors) & is.null(args_legend$pal)) {
      ## common color scale for all runs, so that the same color means the same value on every run layer
      args_legend$values <- unlist(lapply(rasters, function(r) as.vector(values(r))))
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
      input_layer <- suppressWarnings(as.integer(input$layer))
      if (length(input_layer) != 1 || is.na(input_layer) || input_layer < 1 ||
          (add_outvar && input_layer > raster::nlayers(outvar))) input_layer <- 1   # only valid layer indices
    }  
    sel$raster <- if (add_outvar) outvar else NULL
    ## all run rasters, named as their map layers (used by map_click to show the values of every run)
    sel$rasters <- if (add_outvar) {
      ordr <- order(names(rasters) != main_run)
      setNames(rasters[ordr], ifelse(names(rasters) == main_run, paste(names(rasters), "(reference)"), names(rasters))[ordr])
    } else NULL
    sel$layer  <- input_layer
    outleaf <- outleaf %>% removeControl(layerId=args_legend$layerId) %>% removeControl(layerId="meteostations")
    ## one base layer per run (reference first); only one is visible at a time, chosen in the layers control.
    ## clearImages() also removes the images of the previous update, which were piling up in the browser.
    outleaf <- outleaf %>% clearImages()
    if (add_outvar) {
      ord <- order(names(rasters) != main_run)
      run_groups <- ifelse(names(rasters) == main_run, paste(names(rasters), "(reference)"), names(rasters))[ord]
      for (k in seq_along(ord))
        outleaf <- outleaf %>% addRasterImage(rasters[[ord[k]]][[input_layer]], opacity = 0.7, colors = args_legend$pal,
                                              method = "ngb", group = run_groups[k])
      ## keep the run the user was looking at (if still available), otherwise show the reference run
      shown <- intersect(isolate(input$map2_groups), run_groups)
      shown <- if (length(shown) > 0) shown[1] else run_groups[1]
      outleaf <- outleaf %>%
        addLayersControl(baseGroups = run_groups, options = layersControlOptions(collapsed = FALSE)) %>%
        hideGroup(setdiff(run_groups, shown)) %>% showGroup(shown)
    }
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
  output$dd_checkpoint_profile <- renderUI({do.call(tagList, checkpoints_timeseries_profile())})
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
  
  # ## WEATHER STATION TIME SERIES DYNAMIC PLOT
  weather_station_precipitation_temperature <- reactive({
    md <- meteo_data()
    meteo_dygraph(md$df,
      series = list(
        list(name = nIPrec,   label = "IPrec",   color = "blue", axis = "y",  step = TRUE, fill = TRUE),
        list(name = nAirTemp, label = "AirTemp", color = "red",  axis = "y2")
      ),
      main = meteo_title("Precipitation Intensity/Air Temperature", md$station),
      ylab = c(y = "Precipitation Intensity [mm/hr]", y2 = "Air Temperature [deg C]"),
      msg  = "Neither precipitation nor air temperature available in the MeteoFile of this station")
  })

  weather_station_sw_global_cluod_rh <- reactive({
    md <- meteo_data(); meteodf <- md$df
    ## RH from % to [-]
    if (length(nRH) == 1 && nRH %in% names(meteodf)) meteodf[, nRH] <- meteodf[, nRH] / 100
    ## SWglobal = diffuse + direct, if missing but both components are available
    if (length(nSWglobal) == 1 && !(nSWglobal %in% names(meteodf)) &&
        all(c(nSWdirect, nSWdiffuse) %in% names(meteodf)))
    {
      sw <- zoo(coredata(meteodf[, nSWdiffuse]) + coredata(meteodf[, nSWdirect]), index(meteodf))
      meteodf <- merge(meteodf, sw)
      names(meteodf)[ncol(meteodf)] <- nSWglobal
    }
    meteo_dygraph(meteodf,
      series = list(
        list(name = nSWglobal,   label = "SWglobal",   color = "#feb24c", axis = "y",  fill = TRUE),
        list(name = nSWdiffuse,  label = "SWdiffuse",  color = "#e31a1c", axis = "y",  fill = TRUE),
        list(name = nSWdirect,   label = "SWdirect",   color = "#931a1c", axis = "y",  fill = TRUE),
        list(name = nRH,         label = "RH",         color = "#2b8cbe", axis = "y2"),
        list(name = nCloudTrans, label = "CloudTrans", color = "#756bb1", axis = "y2")
      ),
      main = meteo_title("Global Short-Wave Radiation / CloudTrans / RH", md$station),
      ylab = c(y = "Solar Radiation Intensity [W/m^2]", y2 = "RH/CloudTrans [-]"),
      msg  = "No radiation, RH or cloud transmissivity available in the MeteoFile of this station")
  })
  weather_station_wind <- reactive ({
    
    ## TO DO
    md <- meteo_data(); meteodf <- md$df; meteo_clicked <- md$station
    ## wind speed and direction are both needed for this plot
    validate(need(length(nWindVelocity) == 1 && nWindVelocity %in% names(meteodf) &&
                  length(nWindDirection) == 1 && nWindDirection %in% names(meteodf),
                  "Wind speed/direction not available in the MeteoFile of this station"))
    
    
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
    wpaths_s <- c(valid_wpaths(),wpath) |> unique()
    names(wpaths_s) <- basename(wpaths_s)
    wpaths_s <- c(valid_wpaths(),wpath) |> unique()
    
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
  
  # ## CONTROL POINT SOIL PROFILE: one dygraph per selected layer, one line per run
  ## (run colors and widths as in the discharge panel)
  checkpoints_timeseries_profile <- reactive({
    validate(need(length(input$layerchkp) > 0, "Select at least one layer (control point)"))
    id <- sel$checkp
    level <- which(sprintf("check%03d", checkpoints$ID) == id)
    validate(need(length(level) == 1, "Control point not found"))
    clicked <- checkpoints[level, ]
    req(isTRUE(input$variablechkp %in% names(variables_profile)))   # only soil-profile variables of the menu
    checkpoint_profile_key <- variables_profile[[input$variablechkp]]$variable
    ## only the first max_profile_layers selected layers (depth order) are plotted
    layers_sel <- sort(intersect(suppressWarnings(as.integer(input$layerchkp)), as.integer(zlayers)))   # only valid layers
    layers <- head(layers_sel, max_profile_layers)

    wpaths_s <- c(valid_wpaths(), wpath) |> unique()
    names(wpaths_s) <- basename(wpaths_s)
    main_run <- basename(wpath)

    ## run styles from the discharge panel (KGE ranking); without discharge KGE only the reference is highlighted
    styles <- tryCatch(discharge_plot()$styles, error = function(e) NULL)
    if (is.null(styles)) styles <- run_styles(names(wpaths_s), main_run)

    ## read the profile of each run once and keep the selected layers (runs without data are skipped)
    prof <- list()
    for (it in names(wpaths_s)) {
      x <- tryCatch(get.geotop.inpts.keyword.value(checkpoint_profile_key, date_field = date_field_ckp, wpath = wpaths_s[it],
                                                   data.frame = TRUE, level = level, tz = tz, ContinuousRecovery = maxcrec,
                                                   formatter = "%04d", zlayer.formatter = "z%04d"),
                    error = function(e) NULL)
      if (is.null(x) || NCOL(x) < max(layers)) {
        warning(sprintf("No soil profile data for run %s: skipped", it))
        next
      }
      prof[[it]] <- x[, layers, drop = FALSE]
    }
    validate(need(length(prof) > 0, "No soil profile data for the selected runs"))

    ## observations of the control point (optional, only non-empty columns), shown in black in every plot
    obs_data <- NULL
    if (isTRUE(input$obs_flags_ckps_profile) && length(input$obspoints_variables) > 0) {
      rr <- range(index(prof[[1]]))
      obs_data <- tryCatch(get.geotop.inpts.keyword.value(obspoint_key, date_field = date_field_obs, wpath = wpath,
                                                          data.frame = TRUE, level = level, tz = tz,
                                                          ContinuousRecovery = maxcrec, start = rr[1], end = rr[2]),
                           error = function(e) NULL)
      vars <- intersect(input$obspoints_variables, names(obs_data))
      if (length(vars) > 0) {
        obs_data <- obs_data[, vars, drop = FALSE]
        obs_data <- obs_data[, colSums(!is.na(coredata(obs_data))) > 0, drop = FALSE]
        if (NCOL(obs_data) > 0) names(obs_data) <- paste(names(obs_data), "obs", sep = "_")
      }
      if (length(vars) == 0 || NCOL(obs_data) == 0) obs_data <- NULL
    }

    layer_names <- names(prof[[1]])
    plots <- lapply(seq_along(layers), function(j) {
      zz <- do.call(merge, unname(lapply(prof, function(x) x[, j, drop = FALSE])))
      zz <- zoo(matrix(coredata(zz), ncol = length(prof), dimnames = list(NULL, names(prof))), index(zz))  # one column per run
      if (!is.null(obs_data)) zz <- merge(zz, obs_data)

      main <- sprintf("%s - layer %s at %s (%s) Elevation %s m", input$variablechkp, layer_names[j],
                      clicked$CoordinatePointName, clicked$CoordinatePointID, clicked$CoordinatePointElevation)
      dd <- dygraph(zz, main = main, ylab = layer_names[j], group = "soil_profile", width = "100%", height = 350)
      for (r in names(prof)) {
        st <- styles[[r]]
        if (is.null(st)) next
        dd <- dySeries(dd, r, label = if (st$highlighted) sprintf("%s (%s)", r, st$tag) else r,
                       color = if (st$highlighted) st$color else st$pastel, strokeWidth = st$width)
      }
      for (o in names(obs_data)) dd <- dySeries(dd, o, label = paste(o, "(observed)"), color = "black", strokeWidth = 3)
      dd %>% dyRangeSelector(height = 20) %>%
        dyOptions(drawGapEdgePoints = FALSE, connectSeparatedPoints = TRUE)
    })
    note <- if (length(layers_sel) > max_profile_layers)
      helpText(sprintf("%d layers selected: only the first %d (%s) are shown.",
                       length(layers_sel), max_profile_layers, paste(layer_names, collapse = ", ")))
    c(list(note), plots)
  })



  background_map <- reactive({
    north <- input$map2_bounds$north
    south <- input$map2_bounds$south
    east <-  input$map2_bounds$east
    west <-  input$map2_bounds$west
    outleaf <- leafletProxy("map2")
    
    
    isolate({
      outleaf <- outleaf %>% fitBounds(west, south, east, north) 
      outleaf <- outleaf %>% addProviderTiles(valid_basemap()) 
      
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

    wpaths_s <- c(valid_wpaths(), wpath) |> unique()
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

    ## run styles (shared with the soil-profile plots), from the KGE of the first selected variable
    var1 <- input$discharge_variables[1]
    kge <- NULL
    if (!is.null(gofd)) {
      rr  <- rownames(gofd)[-1]                                    # first row is obs vs obs (optimum)
      kge <- setNames(gofd[-1, "KGE"], substring(rr, nchar(var1) + 2))
    }
    styles <- run_styles(names(wpaths_s), main_run, kge)

    ## observations black; first variable of highlighted runs with the run color (thick); everything else light colors
    dd <- dygraph(plot_data, main = sprintf("Discharge at outlet (main run: %s)", main_run),
                  ylab = "Discharge [m3/s]")
    for (nm in names(plot_data)) {
      if (!is.null(obs_data) && nm %in% names(obs_data)) {
        dd <- dySeries(dd, nm, label = paste(nm, "(observed)"), color = "black", strokeWidth = 3)
        next
      }
      v   <- input$discharge_variables[startsWith(nm, paste0(input$discharge_variables, "_"))][1]
      run <- substring(nm, nchar(v) + 2)
      st  <- styles[[run]]
      if (is.null(st)) next
      if (v == var1 && st$highlighted) {
        dd <- dySeries(dd, nm, label = sprintf("%s (%s)", nm, st$tag), color = st$color, strokeWidth = st$width)
      } else {
        dd <- dySeries(dd, nm, color = st$pastel, strokeWidth = 1)
      }
    }
    ## connectSeparatedPoints: obs and sim may have different time steps (NA after merge)
    dd <- dd %>% dyRangeSelector() %>%
      dyOptions(drawGapEdgePoints = FALSE, connectSeparatedPoints = TRUE, colors = colors_ts_discharge)

    list(dd = dd, gof = gofd, styles = styles)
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
    req(sel$rasters)
    ## value of the clicked cell for every run; the run shown on the map is in bold
    rr <- sel$rasters[[1]][[sel$layer]]
    xy <- st_point(unlist(event[c("lng","lat")])) %>% st_sfc(crs=4326) %>% st_transform(crs=crs(rr)) %>% st_coordinates()
    ival <- cellFromXY(rr, xy)
    shown <- intersect(isolate(input$map2_groups), names(sel$rasters))
    vals <- vapply(sel$rasters, function(r) as.numeric(r[[sel$layer]][ival]), numeric(1))
    rows <- sprintf("<tr><td>%s%s%s</td><td style='text-align:right;padding-left:8px'>%s%s%s</td></tr>",
                    ifelse(names(vals) %in% shown, "<b>", ""), names(vals), ifelse(names(vals) %in% shown, "</b>", ""),
                    ifelse(names(vals) %in% shown, "<b>", ""), trimws(formatC(vals, digits = 4, format = "g")),
                    ifelse(names(vals) %in% shown, "</b>", ""))
    popup <- sprintf("<b>%s</b> - %s<br>%s<table>%s</table>",
                     input$variable, names(rr), format(input$time), paste(rows, collapse = ""))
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