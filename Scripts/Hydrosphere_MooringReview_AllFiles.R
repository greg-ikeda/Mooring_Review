## This version is designed to run on all Hydrosphere files in a specific directory.

#### Setup #### 
rm(list = ls())
graphics.off()

# Load packages
library(tidyverse)
library(lubridate)
library(kcmarine)
library(gghighlight)
library(patchwork)
library(weathermetrics)
library(plotly) #Enables interactive plots
library(htmlwidgets)
library(stringr)
library(beepr)
library(svDialogs)
library(here)

# Turns stacked plots on (TRUE) and off (FALSE)
stack <- TRUE

plotstack <- function(index1, index2){
  myplots[[index1]] + myplots[[index2]] + plot_layout(nrow = 2)
  ggsave(path = stacked_folder, 
         paste0(vars[index1], "_", vars[index2], '.png'), 
         dpi = 300, height = 8.5, width = 16)
  # Sys.sleep(3)
}

convert_to_pst <- function(datetime){
  pst_datetime <- datetime - 28800
  return(pst_datetime)
}

# Identify Files ----------------------------------------------------------

dir <- dirname(choose.files(default = "C:\\Users\\gikeda\\OneDrive - King County\\Downloads\\test",
                            caption = "Select file in the directory of Hydrosphere files"))
files <- list.files(dir, pattern = ".csv")


# Load Data and set up directories ---------------------------------------------------------------

main_save_folder <- paste0(here(), "/Output")
archive <- paste0(here(), "/Archive")
setwd(main_save_folder)

for(file in files){
  fpath <- paste0(dir,"/",file)
  mooringdata <- read_csv(fpath, comment = "*")
  
  station <- basename(fpath)
  station <- gsub(".csv", "", station)
  station <- gsub("(\\d)", "", station)
  station <- gsub("[[:punct:]]", "", station)
  station <- gsub(" ", "_", station)
  
  dir.create(paste0(main_save_folder, "/", as.character(station), "_", Sys.Date(), "_Mooring_QC"))
  station_dir <- paste0(as.character(station), "_", Sys.Date(), "_Mooring_QC")
  save_folder <- paste0(main_save_folder, "/", station_dir)
  setwd(save_folder)
  file.copy(from = fpath,
            to = save_folder)
  file.copy(from = fpath,
            to = archive)
  
  #### Prep data and strip out the header #### 
  mooringdata <- mooringdata %>%
    mutate(Datetime = paste(`Date`, `Time`),
           Datetime = ymd_hms(Datetime),
           Datetime_PST = convert_to_pst(Datetime),
           year = as.double(format(as.Date(Datetime, format="%Y-%m-%d"), format = "%Y")),
           month = as.factor(format(as.Date(Datetime, format="%Y-%m-%d"), format = "%m")),
           day = as.double(format(as.Date(Datetime, format="%Y-%m-%d"), format = "%d")),
           hour = as.double(format(as.POSIXct(Datetime, format="%H:%M:%S"), format = "%H")),
           monthday = as.factor(format(as.Date(Datetime, format="%Y-%m-%d"), format = "%m-%d"))) %>%
    select(Datetime, Datetime_PST, year, month, day, hour, everything()) 
  
  # Strip out qualifier data, battery voltage, standard_deviations, and raw SeaFET data 
  remove_cols <- which(grepl(pattern = 'Datetime|year|month|day|hour|UnixTimestamp|Date|Time|HCEP\\(SNDV\\)|HCEP\\(NUM\\)|HCEP\\(ERR\\)|monthday|SystemBattery|HCEP\\(FSD\\)|HCEP\\(TSD\\)|HCEP\\(SPC\\)', colnames(mooringdata)), arr.ind = TRUE)
  mooringdata_light <- mooringdata[-remove_cols] %>%
    mutate(Datetime = mooringdata$Datetime_PST) %>%
    select(Datetime, everything())
  
  #### Define Date Range and Plot Data ####   
  
  today <- Sys.time() 
  lastweek <- today - 7*60*60*24
  start_date <- min(mooringdata_light$Datetime)
  # end_date <- "2022-12-28"
  end_date <- if_else(today > max(mooringdata_light$Datetime), today, max(mooringdata_light$Datetime))
  daysback <- as.numeric(as.numeric(end_date - start_date))
  
  userdef_start <- as.Date(start_date)
  userdef_end <- as.Date(end_date)
  userdef_start_string <- paste0(userdef_start)
  userdef_end_string <- paste0(userdef_end)
  
  userdef <- mooringdata_light %>%
    filter(Datetime >= userdef_start,
           Datetime <= userdef_end + 1)
  dir.create(paste0(userdef_start_string, "--", userdef_end_string))
  userdef_save_directory <- paste0(save_folder,"/", userdef_start_string, "--", userdef_end_string)
  
  # Strip out the dates from the plotted data
  remove_var <- which(grepl(pattern = 'monthday|Datetime|year|month|day|hour|Date|NUM|ERR', colnames(userdef)), arr.ind = TRUE)
  variables <- colnames(userdef[-remove_var])
  
  # Create Figures for each param -------------------------------------------
  myplots <- vector("list")
  count <- 0
  
  if(userdef_end - userdef_start < 21){
    xdate_breaks <- "2 days"
  } else if(userdef_end - userdef_start > 33){
    xdate_breaks <- "5 days"
  } else{
    xdate_breaks <- "1 week"
  }
  
  for (variable in variables){
    variable <- as.name(variable)
    
    # Create a second df with outliers removed
    df_filtered <- userdef |>
      filter(.data[[variable]] > -90)
    # Create a third df with only outliers
    outlier_data <- userdef |>
      filter(.data[[variable]] < -90)
    
    # Establish an acceptable data range
    y_range <- range(df_filtered[[variable]], na.rm = TRUE)
    
    count <- count + 1
    myplots[[count]] <- ggplot(df_filtered) +
      geom_point(aes_string(x = 'Datetime',
                            y = as.name(variable)),
                 size = 0.7,
                 color = 'blue') +
      geom_line(data = df_filtered,
                aes_string(x = 'Datetime',
                           y = as.name(variable)),
                alpha = 0.3,
                size = 0.8) +
      geom_point(data = outlier_data,
                 aes_string(x = 'Datetime',
                            y = as.name(variable)),
                 size = 0.7,
                 alpha = 0.7,
                 color = "red") +
      labs(title = paste0(variable, " (", userdef_start, " - ", userdef_end, ") ", station)) +
      coord_cartesian(xlim = c(start_date, today),
                      ylim = y_range) +
      # coord_cartesian(ylim = c(0, NA),
      #                 expand = TRUE) +
      scale_x_datetime(date_breaks = xdate_breaks, 
                       date_labels = "%m-%d",
                       expand = c(0, 0)) +
      geom_vline(xintercept = ymd_hms(lastweek),
                 color = "yellow") +
      geom_vline(xintercept = outlier_data$Datetime,
                 color = "red",
                 alpha = 0.2) +
      xlab("Date and Time (PST)") + 
      theme(axis.text.x = element_text(angle = 30, vjust = 1, hjust = 1))
    
    if(grepl("%", variable) == TRUE){
      variable <- str_replace_all(paste0(variable), "%", "percent" )
    } else if(grepl("/", variable) == TRUE){
      variable <- str_replace_all(paste0(variable), "/", "-per-" )
    } else{
      variable <- variable
    }
    ggsave(path = userdef_save_directory, 
           paste0(as.character(count), "_", as.character(variable), "_", userdef_start, "-", userdef_end, "_", station, "_mooring_review.png"), 
           dpi = 300, height = 8.5, width = 16)
    htmlwidgets::saveWidget(ggplotly(myplots[[count]]), 
                            title = paste0(variable), 
                            file = paste0(userdef_save_directory, "/", as.character(count), "_", as.character(variable), "_", station, ".html"))
    # Sys.sleep(1)
  }
  
  # Deletes the additional folders created by htmltools
  created_dirs <- list.dirs(userdef_save_directory)
  unlink(created_dirs[2:length(created_dirs)], recursive = TRUE)
  
  file.remove(from = fpath)
  
  # Plot parameters 1 and 2 for Seattle Aquarium -----------------------------------
  
  if(station == "Seattle_Aquarium"){
    
    parameters <- c("TEMP", "SAL", "OXY", "OSAT", "FL", "PH")
    
    for(param in parameters){
      
      seaaq_plot <- ggplot(userdef)+
        geom_line(aes_string(x = 'Datetime',
                             y = as.name(paste0('HCEP1(', param, ')'))),
                  alpha = 0.3,
                  size = 0.8) +
        geom_line(aes_string(x = 'Datetime',
                             y = as.name(paste0('HCEP10(', param, ')'))),
                  alpha = 0.3,
                  size = 0.8) +
        geom_point(aes_string(x = 'Datetime',
                              y = as.name(paste0('HCEP1(', param, ')'))),
                   size = 0.7,
                   color = 'green') +
        geom_point(aes_string(x = 'Datetime',
                              y = as.name(paste0('HCEP10(', param, ')'))),
                   size = 0.7,
                   color = 'blue') +
        labs(title = paste0(param, " (", userdef_start, " - ", userdef_end, ") ", station)) +
        coord_cartesian(xlim = c(start_date, today))+
        scale_x_datetime(date_breaks = xdate_breaks, 
                         date_labels = "%m-%d",
                         expand = c(0, 0))+
        geom_vline(xintercept = ymd(lastweek),
                   color = "yellow")+
        theme(axis.text.x = element_text(angle = 30, vjust = 1, hjust=1))
      
      ggsave(plot = seaaq_plot,
             path = userdef_save_directory, 
             paste("bothdepths", userdef_start, userdef_end, station, param, 'mooring_review.png', sep = "_"), 
             dpi = 300, height = 8.5, width = 16)
      
      htmlwidgets::saveWidget(ggplotly(seaaq_plot), 
                              title = paste0(variable), 
                              file = paste0(userdef_save_directory, "/", "bothdepths", '_', userdef_start, "-", userdef_end, '_', station, '_', param, '_mooring_review.png', '.html'))
    }
  } 
  
  # Stacked Plots -------------------------------------------------
  
  if(stack == TRUE){ 
    stacked_folder <- userdef_save_directory
    # dir.create(paste0(userdef_save_directory, "/stacked"))
    # stacked_folder <- paste0(userdef_save_directory, "/stacked")
    
    vars <- c()
    for(i in c(1:length(variables))){
      if(grepl("%", variables[i]) == TRUE){
        vars[i] <- str_replace_all( variables[i], "%", "percent" )
      } else if(grepl("/",  variables[i]) == TRUE){
        vars[i] <- str_replace_all( variables[i], "/", "-per-" )
      } else{
        vars[i] <-  variables[i]
      }
    }
    
    if(station == "Penn_Cove_Surface"){
      # Turbidity and Chl
      plotstack(9, 8)
      # pH and Chl
      plotstack(7, 8)
      # Nitrate and Chl
      plotstack(14, 8)
      # DO and Chl
      plotstack(6, 8)
      # DO and pH
      plotstack(6, 7)
      # DO and Salinity
      plotstack(6, 10)
      # Temperature and Salinity
      plotstack(3, 10)
      # DO and Temperature 
      plotstack(6, 3)
    } else if(station == "Coupeville_Wharf"){
      # Turbidity and Chl
      plotstack(7, 6)
      # pH and Chl
      plotstack(5, 6)
      # Nitrate and Chl
      plotstack(12, 6)
      # DO and Chl
      plotstack(4, 6)
      # DO and pH
      plotstack(4, 5)
      # DO and Salinity
      plotstack(4, 8)
      # Temperature and Salinity
      plotstack(1, 8)
    } else if(station == "Dockton"){
      # Turbidity and Chl
      plotstack(7, 6)
      # pH and Chl
      plotstack(5, 6)
      # DO and Chl
      plotstack(4, 6)
      # DO and pH
      plotstack(4, 5)
      # DO and Salinity
      plotstack(4, 8)
      # DO and Pressure
      plotstack(4, 3)
      # Temperature and Salinity
      plotstack(1, 8)
    } else if(station == "Port_Susan_Buoy"){
      # Turbidity and Chl
      plotstack(9, 8)
      # pH and Chl
      plotstack(7, 8)
      # Nitrate and Chl
      plotstack(14, 8)
      # DO and Chl
      plotstack(6, 8)
      # DO and pH
      plotstack(6, 7)
      # DO and Salinity
      plotstack(6, 10)
      # DO and T
      plotstack(6, 3)
      # Temperature and Salinity
      plotstack(3, 10)
    } else if(station == "Pt_Williams_Buoy"){
      # Turbidity and Chl
      plotstack(10, 9)
      # pH and Chl
      plotstack(8, 9)
      # Nitrate and Chl
      plotstack(15, 9)
      # DO and Chl
      plotstack(7, 9)
      # DO and pH
      plotstack(7, 8)
      # DO and Salinity
      plotstack(7, 11)
      # DO and Temperature
      plotstack(7, 4)
      # Temperature and Salinity
      plotstack(4, 11)
    } else if(station == "Quartermaster_Yacht_Club"){
      # Turbidity and Chl
      plotstack(9, 8)
      # pH and Chl
      plotstack(7, 8)
      # DO and Chl
      plotstack(6, 8)
      # DO and pH
      plotstack(6, 7)
      # DO and Salinity
      plotstack(6, 10)
      # DO and Temperature
      plotstack(6, 3)
      # Temperature and Salinity
      plotstack(3, 10)
    } else if(station == "Seattle_Aquarium"){ 
      # Turbidity and Chl 1 meter
      plotstack(7, 6)
      # pH and Chl 1 meter
      plotstack(5, 6)
      # DO and Chl 1 meter
      plotstack(4, 6)
      # DO and pH 1 meter
      plotstack(4, 5)
      # DO and Salinity 1 meter
      plotstack(4, 10)
      # Temperature and Salinity 1 meter
      plotstack(1, 10)
      
      # Turbidity and Chl 10 meters
      plotstack(23, 22)
      # pH and Chl 10 meters
      plotstack(21, 22)
      # DO and Chl 10 meters
      plotstack(20, 22)
      # DO and pH 10 meters
      plotstack(20, 21)
      # DO and Salinity 10 meters
      plotstack(20, 26)
      # DO and Temperature 10 meters
      plotstack(20, 17)
      # Temperature and Salinity 10 meters
      plotstack(17, 26)
    } 
    
    shell.exec(userdef_save_directory)
    
  }
}


# Scratchpad --------------------------------------------------------------

# Identify the appropriate ranges for each variable
# 
# define_min <- function(var){
#   minval <- case_when(var == "WindDirection" ~ 0,
#                       var == "WindSpeed" ~ 1,
#                       var == "HCEP(TEMP)" ~ 2,
#                       var == "HCEP(COND)" ~ 3,
#                       var == "HCEP(PRES)" ~ 4,
#                       var == "HCEP(OXY)" ~ 5,
#                       var == "HCEP(PH)" ~ 6,
#                       var == "HCEP(FL)" ~ 7,
#                       var == "HCEP(TURB)" ~ 8,
#                       var == "HCEP(SAL)" ~ 9,
#                       var == "HCEP(OSAT)" ~ 10,
#                       var == "HCEP(VOLT)" ~ 11,
#                       var == "SUNA(M_Parameter1)" ~ 12,
#                       var == "SUNA(NO3-)" ~ 13,
#                       var == "SUNA(M_Parameter2)" ~ 13,
#                       var == "SUNA(M_Parameter3)" ~ 14,
#                       var == "SUNA(M_Parameter4)" ~ 15,
#                       var == "PAR(PAR_SQ-421X)" ~ 16,
#                       var == "WTX534(Temp)" ~ 17,
#                       var == "WTX534(Humidity)" ~ 18,
#                       var == "WTX534(Pressure)" ~ 19,
#                       .default = NA)
#   return(minval)
# }
