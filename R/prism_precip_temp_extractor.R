s=NAMCr::query("samples",projectId=8186)
si=NAMCr::query('sites',projectIds=8186)
pts=dplyr::left_join(s,si[,c('siteId','longitude','latitude','waterbodyCode')],by='siteId')
pts=st_as_sf(pts,coords=c('longitude','latitude'),crs=4326)
pts$Year_1=lubridate::year(pts$sampleDate)-1
library(dplyr)
val_list=list()
for(i in 1:length(unique(pts$Year_1))){
  x=pts[pts$Year_1==unique(pts$Year_1)[i],]
  priz=terra::rast(paste0('C://Users//andrew.caudillo.BUGLAB-I9//Box//GIS//General_Layers//PRISM//PRISM_dailies//meantemp//',
                          unique(x$Year_1),'//','prism_daily_tmean_',unique(x$Year_1),'_stack.tif'))
  x1=sf::st_transform(x,crs=terra::crs(priz))
  vals=terra::extract(priz,x1,method='simple')
  ndays=ncol(vals)-1
  vals$sampleId=x$sampleId
  #creates the data frame that is the samples x their values per day
  monthly <- data.frame(
    sampleId = rep(vals$sampleId, ndays),
    value = as.vector(t(as.matrix(vals[, 2:(ncol(vals)-1)])))
  )
#simply getting the sum of the average daily precip
#divided by the days in the month (leap years will have 366, so use
#ndays, not raw 365)
  monthly=monthly %>%
    group_by(sampleId)%>%
    summarise(
      final_temp = sum(value)/ndays,
      .groups = "drop"
    )
  val_list[[i]]=monthly
  message(paste(i,'of',length(unique(pts$Year_1))))
}

good_values=do.call(rbind,val_list)
clipr::write_clip(good_values)

###PRECIP

val_list=list()
for(i in 1:length(unique(pts$Year_1))){
  x=pts[pts$Year_1==unique(pts$Year_1)[i],]
  priz=terra::rast(paste0('CC://Users//andrew.caudillo.BUGLAB-I9//Box//GIS//General_Layers//PRISM//PRISM_monthlies//ppt//',
                          unique(x$Year_1),'//','prism_monthly_avg_ppt_',unique(x$Year_1),'_stack.tif'))
  x1=sf::st_transform(x,crs=terra::crs(priz))
  vals=terra::extract(priz,x1,method='simple')
  vals$sampleId=x$sampleId
  #this is just monthly precip
  #so there will be 12 records per sampleID
  monthly <- data.frame(
    sampleId = rep(vals$sampleId, 12), #12 months per year
    value = as.vector(t(as.matrix(vals[, 2:(ncol(vals)-1)])))
  )
#this is just a sum
  monthly=monthly %>%
    group_by(sampleId)%>%
    summarise(
      final_precip= sum(value),
      .groups = "drop"
    )
  val_list[[i]]=monthly
  message(paste(i,'of',length(unique(pts$Year_1))))
}

good_ppt=do.call(rbind,val_list)
clipr::write_clip(good_ppt)
