#functions used in dynamic extraction

#--------------------------------------------
# 1. dynamic_extract - for general use

#extracts variables to points based on the day and year of that point
#requires terra, tidyterra, dplyr, and lubridate
#tracks must have a datetime column called date and be a SpatVector

dynamic_extract <- function(predictor, tracks, crop=TRUE){
  
  # if any NA dates, print warning message
  if(any(is.na(tracks$date))){
    stop("There are NA dates in the tracks data. These will not be preserved in predictor extraction.")
  }
  
  #first create a list of the years within the tracks
  tracks$year <- as.factor(year(tracks$date))
  years <- levels(tracks$year)
  
  #empty variable for loop to feed into
  tracks_extracted <- NULL
  
  #for loop by year - bind = TRUE
  for(z in years){
    trax <- filter(tracks, year==z)
    try(pred <- rast(paste0("E:/Satellite_Data/daily/", predictor, "/", predictor, "_", z, ".nc")))
    #if no predictor exists for that year, assign all values as NA
    if(!exists("pred")){
      xtractions <- as.data.frame(trax, geom = "XY")
      xtractions[predictor] <- NA
      xtractions$yday <- NA
      tracks_extracted <- rbind(tracks_extracted, xtractions)
      next
    }
    
    #remove extra slice for front_freq
    if(predictor == "front_freq"){
      pred <- pred[[-1]]
    }
    
    #crop predictor to extent of tracks
    if(crop == TRUE){
      e <- ext(trax) + c(0.5,0.5,0.5,0.5) #create SpatExtent for cropping raster
      pred_crop <- crop(pred, e) #crop to increase speed
    } else {
      pred_crop <- pred
    }
    
    #get days of the year that tracks are present for
    trax$yday <- yday(trax$date) #extract all yday numbers from data
    ydays <- unique(trax$yday) #different levels of ydays
    
    #get days of the year that predictor is present for
    pred_ydays <- yday(time(pred_crop))
    
    #get list of days where tracks are present but there is no predictor data
    missing_ydays <- setdiff(ydays, pred_ydays)
    
    #create empty list for next loop to feed into
    xtractions <- NULL 
    
    #for loop by yday
    for(i in ydays){
      points <- filter(trax, yday==i) #subsets by yday
      
      #if yday is not missing in predictor data
      if(!i %in% missing_ydays){
        yday.date <- as_date(first(points$date)) #extracts date for yday
        slice <- pred_crop[[time(pred_crop) == yday.date]] #slices raster by yday
        xtracted <- extract(slice, points, ID=F, bind=T) #extract values from slice
        xtracted_df <- as.data.frame(xtracted, geom="XY") #create dataframe for binding
        names(xtracted_df)[length(names(xtracted_df))-2] <- predictor #rename column to predictor name
        xtractions <- rbind(xtractions, xtracted_df) #bind with previous ydays
      } else {
        xtracted_df <- as.data.frame(points, geom = "XY") # create dataframe for binding
        xtracted_df[predictor] <- NA #assign NA values where predictor information is missing
        xtractions <- rbind(xtractions, xtracted_df) #bind with previous ydays
      }
    }
    
    tracks_extracted <- rbind(tracks_extracted, xtractions) #bind together all years
    rm(pred) #remove pred to maintain next statement
  }
  
  #remove yday column for next predictor to work
  tracks_extracted <- dplyr::select(tracks_extracted, -yday, -year)
  
  #reformat into SpatVector
  tracks_extracted <- vect(tracks_extracted,
                           geom=c("x", "y"),
                           crs=crs(tracks))
  
  return(tracks_extracted)
  
}


#--------------------------------------------
# 2. dynamic_chlorophyll - for chlorophyll specifically

#extracts variables to points based on the day and year of that point
#requires terra, tidyterra, dplyr, and lubridate
#tracks must have a datetime column called date and be a SpatVector

dynamic_chlorophyll <- function(predictor = "chl", tracks, crop=TRUE){
  
  # if any NA dates, print warning message
  if(any(is.na(tracks$date))){
    stop("There are NA dates in the tracks data. These will not be preserved in predictor extraction.")
  }
  
  #first create a list of the years within the tracks
  tracks$year <- as.factor(year(tracks$date))
  years <- levels(tracks$year)
  
  #empty variable for loop to feed into
  tracks_extracted <- NULL
  
  #for loop by year - bind = TRUE
  for(z in years){
    trax <- filter(tracks, year==z)
    try(pred <- rast(paste0("E:/Satellite_Data/daily/chl/resampled/chl_", z, "_resampled.nc")))
    #if no predictor exists for that year, assign all values as NA
    if(!exists("pred")){
      xtractions <- as.data.frame(trax, geom = "XY")
      xtractions[predictor] <- NA
      xtractions$yday <- NA
      tracks_extracted <- rbind(tracks_extracted, xtractions)
      next
    }
    
    #crop predictor to extent of tracks
    if(crop == TRUE){
      e <- ext(trax) + c(0.5,0.5,0.5,0.5) #create SpatExtent for cropping raster
      pred_crop <- crop(pred, e) #crop to increase speed
    } else {
      pred_crop <- pred
    }
    
    #get days of the year that tracks are present for
    trax$yday <- yday(trax$date) #extract all yday numbers from data
    ydays <- unique(trax$yday) #different levels of ydays
    
    #get days of the year that predictor is present for
    pred_ydays <- yday(time(pred_crop))
    
    #get list of days where tracks are present but there is no predictor data
    missing_ydays <- setdiff(ydays, pred_ydays)
    
    #create empty list for next loop to feed into
    xtractions <- NULL 
    
    #for loop by yday
    for(i in ydays){
      points <- filter(trax, yday==i) #subsets by yday
      
      #if yday is not missing in predictor data
      if(!i %in% missing_ydays){
        yday.date <- as_date(first(points$date)) #extracts date for yday
        slice <- pred_crop[[time(pred_crop) == yday.date]] #slices raster by yday
        xtracted <- extract(slice, points, ID=F, bind=T) #extract values from slice
        xtracted_df <- as.data.frame(xtracted, geom="XY") #create dataframe for binding
        names(xtracted_df)[length(names(xtracted_df))-2] <- predictor #rename column to predictor name
        xtractions <- rbind(xtractions, xtracted_df) #bind with previous ydays
      } else {
        xtracted_df <- as.data.frame(points, geom = "XY") # create dataframe for binding
        xtracted_df[predictor] <- NA #assign NA values where predictor information is missing
        xtractions <- rbind(xtractions, xtracted_df) #bind with previous ydays
      }
    }
    
    tracks_extracted <- rbind(tracks_extracted, xtractions) #bind together all years
    rm(pred) #remove pred to maintain next statement
  }
  
  #remove yday column for next predictor to work
  tracks_extracted <- dplyr::select(tracks_extracted, -yday, -year)
  
  #reformat into SpatVector
  tracks_extracted <- vect(tracks_extracted,
                           geom=c("x", "y"),
                           crs=crs(tracks))
  
  return(tracks_extracted)
  
}

#--------------------------------------------
# 3. dynamic_front_dist - for distance to front specifically

#extracts variables to points based on the day and year of that point
#requires terra, tidyterra, dplyr, and lubridate
#tracks must have a datetime column called date and be a SpatVector

dynamic_front_dist <- function(predictor = "dist2front", tracks){
  
  # if any NA dates, print warning message
  if(any(is.na(tracks$date))){
    stop("There are NA dates in the tracks data. These will not be preserved in predictor extraction.")
  }
  
  #first create a list of the dates within the tracks
  dates <- unique(as_date(tracks$date)) %>% sort()
  
  # read in dist2front raster
  dist2front <- rast("output/rasters/dist_to_sst_front.tif")
  
  #empty variable for loop to feed into
  xtractions <- NULL
  
  #for loop by year - bind = TRUE
  for(z in dates){
    
    # get track locations for that date
    points <- filter(tracks, as_date(date)==z)
    
    # get raster slice for that day
    slice <- dist2front[[as_date(time(dist2front)) == z]]
    
    # extract
    xtraced <- extract(slice, points, ID=F, bind=T) #extract values from slice
    xtraced_df <- as.data.frame(xtraced, geom="XY") #create dataframe for binding
    names(xtraced_df)[length(names(xtraced_df))-2] <- predictor #rename column to predictor name
    xtractions <- rbind(xtractions, xtraced_df) #bind with previous ydays
  }
  
  tracks_extracted <- xtractions
  
  #reformat into SpatVector
  tracks_extracted <- vect(tracks_extracted,
                           geom=c("x", "y"),
                           crs=crs(tracks))
  
  return(tracks_extracted)
  
}


#--------------------------------------------
# 4. dynamic_sstgrad - for sst gradient specifically

#extracts variables to points based on the day and year of that point
#requires terra, tidyterra, dplyr, and lubridate
#tracks must have a datetime column called date and be a SpatVector

dynamic_sstgrad <- function(predictor = "sstgrad", tracks){
  
  # if any NA dates, print warning message
  if(any(is.na(tracks$date))){
    stop("There are NA dates in the tracks data. These will not be preserved in predictor extraction.")
  }
  
  #first create a list of the dates within the tracks
  dates <- unique(as_date(tracks$date)) %>% sort()
  
  # read in sstgrad raster
  sstgrad <- rast("output/rasters/sstgrad.tif")
  
  #empty variable for loop to feed into
  xtractions <- NULL
  
  #for loop by year - bind = TRUE
  for(z in dates){
    
    # get track locations for that date
    points <- filter(tracks, as_date(date)==z)
    
    # get raster slice for that day
    slice <- sstgrad[[as_date(time(sstgrad)) == z]]
    
    # extract
    xtraced <- extract(slice, points, ID=F, bind=T) #extract values from slice
    xtraced_df <- as.data.frame(xtraced, geom="XY") #create dataframe for binding
    names(xtraced_df)[length(names(xtraced_df))-2] <- predictor #rename column to predictor name
    xtractions <- rbind(xtractions, xtraced_df) #bind with previous ydays
  }
  
  tracks_extracted <- xtractions
  
  #reformat into SpatVector
  tracks_extracted <- vect(tracks_extracted,
                           geom=c("x", "y"),
                           crs=crs(tracks))
  
  return(tracks_extracted)
  
}


#--------------------------------------------
# 5. dynamic_wind - for wind specifically

#extracts variables to points based on the day and year of that point
#requires terra, tidyterra, dplyr, and lubridate
#tracks must have a datetime column called date and be a SpatVector

dynamic_wind <- function(predictor = "wind", tracks, region){
  
  # if any NA dates, print warning message
  if(any(is.na(tracks$date))){
    stop("There are NA dates in the tracks data. These will not be preserved in predictor extraction.")
  }
  
  # round dates to the nearest hour
  tracks$date_rounded <- round_date(tracks$date, unit = "hour")
  
  # create a list of all hours within the tracks
  dates <- unique(tracks$date_rounded) %>% sort()
  
  # read in wind raster
  if(region == "seychelles"){
    pred <- rast("data/wind/velocity_seychelles.tif")
  } else if(region == "reunion"){
    pred <- rast("data/wind/velocity_reunion.tif")
  } else {
    stop("Region must be either 'seychelles' or 'reunion'.")
  }
  
  #empty variable for loop to feed into
  xtractions <- NULL
  
  #for loop by year - bind = TRUE
  for(z in dates[2:length(dates)-1]){
    
    # get track locations for that date
    points <- filter(tracks, date_rounded == z)
    
    # get raster slice for that day
    slice <- pred[[as_datetime(time(pred)) == z]]
    
    # extract
    xtraced <- extract(slice, points, ID=F, bind=T) #extract values from slice
    xtraced_df <- as.data.frame(xtraced, geom="XY") #create dataframe for binding
    names(xtraced_df)[length(names(xtraced_df))-2] <- predictor #rename column to predictor name
    xtractions <- rbind(xtractions, xtraced_df) #bind with previous ydays
  }
  
  tracks_extracted <- xtractions
  
  #reformat into SpatVector
  tracks_extracted <- vect(tracks_extracted,
                           geom=c("x", "y"),
                           crs=crs(tracks))
  
  # remove date_rounded column
  tracks_extracted <- dplyr::select(tracks_extracted, -date_rounded)
  
  return(tracks_extracted)
  
}
