#read in PNAMP data
#need to force encoding for some reason
base_dat=read.csv("C://Users//andrew.caudillo.BUGLAB-I9//Box//NAMC//Database//Duplicate_site_cleanup//PNAMP_dataset2 Add EMAP sites not in public dataset.csv",
                  fileEncoding = 'Latin1')
#make date a date format
base_dat$eventDate=as.Date(base_dat$eventDate,format='%m/%d/%Y')
#read in supplemental data. This gets us siteId, site coordinates, etc.
#used for populating the spreadsheet and filling in missing coords
supp_dat=read.csv("C://Users//andrew.caudillo.BUGLAB-I9//Box//NAMC//Database//Duplicate_site_cleanup//all_sites_coords_and_info_261218.csv")
#change format for agreement between datasets
supp_dat$NAMC_sampleId=as.integer(supp_dat$NAMC_sampleId)
#make date a date
supp_dat$eventDate=as.Date(supp_dat$eventDate,format='%Y-%m-%d')
#drop non-target data and select only samples from 2021 onward
newerdat=supp_dat[supp_dat$Org!='Non-Target' & supp_dat$eventDate>='2022-01-01',]
#change name of this column so we can append it
names(newerdat)[names(newerdat)=='Org']<-'institutionCode'
newerdat=newerdat[newerdat$institutionCode=='EPA',]
base_dat=base_dat[base_dat$institutionCode=='EPA',]


master_order=names(base_dat)
library(dplyr)
library(sf)
#join to get siteId and coords
base_dat=base_dat %>%
  left_join(supp_dat[,c('NAMC_sampleId','site_id','siteLongitude','siteLatitude','SampleType','BoxID')],
            by='NAMC_sampleId')
#append time period just for fun
base_dat$timeperiod="Pre-2022"
newerdat$timeperiod="2022-"
#query *sample* coordinates!
#database does not store them currently.
newdat_dat_w_coords=NAMCr::query('samples',
             sampleIds=newerdat$NAMC_sampleId)
#change name so we can join the dataset with newerdat
names(newdat_dat_w_coords)[1]<-'NAMC_sampleId'
#do the join
newerdat=dplyr::left_join(newerdat,newdat_dat_w_coords[,c('NAMC_sampleId',
                                                 'sampleLongitude',
                                                 'sampleLatitude')])
#drop the old coord columns
newerdat=newerdat[,names(newerdat)%in% c('longitude','latitude')==F,]
#rename the columns so we have them nice and clean
names(newerdat)[names(newerdat)=='sampleLatitude']<-'latitude'
names(newerdat)[names(newerdat)=='sampleLongitude']<-'longitude'
#bind the rows.
#this function doesn't care if the colnames are in order or match
#so it autoshuffles them to match, then fills missing with NA
all_dat=dplyr::bind_rows(base_dat,newerdat)
#if the lon/lat is missing, give it the site coordinates instead
all_dat$longitude <- ifelse(
  is.na(all_dat$longitude),
  all_dat$siteLongitude,
  all_dat$longitude
)

all_dat$latitude <- ifelse(
  is.na(all_dat$latitude),
  all_dat$siteLatitude,
  all_dat$latitude
)


null_coords=all_dat[is.na(all_dat$longitude),]


##Identify duplicate sites with 10m of each other
#remove duplicate and self pairs
#i.e., site 1 and site 1, site 1 and site 2, site 2 and site 1, etc.


#get US state for Alaska dropping
library(geojsonio)
library(sp)
usa <- geojson_read(
  "http://eric.clst.org/assets/wiki/uploads/Stuff/gz_2010_us_040_00_500k.json",
  what = "sp"
)
all_dat$State=NA
coords=cbind(all_dat$longitude,all_dat$latitude)
valid=complete.cases(coords) #100% valid
  points <- sp::SpatialPoints(
    coords[valid, , drop = FALSE],
    proj4string = sp::CRS(sp::proj4string(usa))
  )

  result <- sp::over(points, usa)
  all_dat$State <- as.character(result$NAME)

AK=subset(all_dat,State=='Alaska')
other_states <- all_dat[is.na(all_dat$State) | all_dat$State != "Alaska", ]

AK$burn <- paste(AK$longitude, AK$latitude, AK$eventDate
)
AK <- AK[!duplicated(AK$burn), ]
AK=AK[,names(AK)!='burn']

all_dat <- rbind(AK, other_states)
all_dat_sf=st_as_sf(all_dat,coords=c('longitude','latitude'),crs=4326)
pts <- st_transform(all_dat_sf, 5070)
buff <- st_buffer(pts, 200) #200m buffer

hits <- st_intersects(buff, buff)

ij <- do.call(rbind, lapply(seq_along(hits), function(i) {
  if (length(hits[[i]])) {
    cbind(i = i, j = hits[[i]])
  }
}))

buff_pairs <- if (is.null(ij)) {
  data.frame(i = integer(), j = integer())
} else {
  ij <- unique(ij[ij[, "i"] < ij[, "j"], , drop = FALSE])
  as.data.frame(ij)
}
#loop may freeze for a moment or two throughout the process
#, but it is just the console buffering.
for(i in 1:nrow(buff_pairs)){
  buff_pairs$sample1[i]=all_dat_sf$verbatimLocationID[buff_pairs$i[i]]
  buff_pairs$sample2[i]=all_dat_sf$verbatimLocationID[buff_pairs$j[i]]
  message(paste('completed',i,'of',nrow(buff_pairs)))
}
#clipr::write_clip(buff_pairs)

#populating the spreadsheet
#this will populate the spreadsheet with the verbatimID
#associated with the first visit to any duplicate site

cust_dat_for_dupes=all_dat

id_dupes <- as.matrix(buff_pairs[, 1:2])
id_dupes <- apply(id_dupes, 2, as.integer)

# Ignore incomplete id_dupes
id_dupes <- id_dupes[complete.cases(id_dupes), , drop = FALSE]

processed <- integer(0)
for (i in seq_len(nrow(id_dupes))) {
  if (i %in% processed) next

  group <- unique(id_dupes[i, ])
  group_id_dupes <- i

  repeat {
    # Find all id_dupes touching the current group
    touching <- which(
      id_dupes[, 1] %in% group | id_dupes[, 2] %in% group
    )

    expanded_group <- unique(c(group, id_dupes[touching, ]))

    if (setequal(expanded_group, group)) break
    group <- expanded_group
  }

  processed <- union(processed, touching)

  # Calculate once for the whole group, then assign consistently.
  selected <- cust_dat_for_dupes[group, , drop = FALSE]
  selected=selected[selected$eventDate==min(selected$eventDate),]
  value <- selected$verbatimLocationID[1]  #ensure only 1 value is grabbed to avoid errors/warnings
  cust_dat_for_dupes$unique.siteID[group] <- value
  message(paste('completed row',i,'of',nrow(id_dupes)))
}

#final filling step
#make sure any blanks (which came from non-duplicates)
#get filled appropriately
cust_dat_for_dupes$unique.siteID=ifelse(is.na(cust_dat_for_dupes$unique.siteID),
                                        cust_dat_for_dupes$verbatimLocationID,cust_dat_for_dupes$unique.siteID)
#keep this column NA for now.
#the next loop will fill it
cust_dat_for_dupes$isDuplicate=NA
#this will look at each unique siteID,
#then see if there is a benthic and water quality sample.
#if both exist, only keep the benthic sample.
cust_dat_for_dupes <- cust_dat_for_dupes %>%
  group_by(unique.siteID) %>%
  filter(SampleType=='Benthic'| is.na(SampleType))%>%
  ungroup()

for(i in 1:length(unique(cust_dat_for_dupes$unique.siteID))){
  UID=unique(cust_dat_for_dupes$unique.siteID)[i]
  selected=cust_dat_for_dupes[which(cust_dat_for_dupes$unique.siteID==UID),]
  anos=selected$year
  #populate the new column to track what kind of duplicates were observed
  #0 = no duplicate
  #1 = revisits within the same year
  #2 = revisits across years
  #if the site is not a duplicate, assign 0
  #if the site was sampled in the same year multiple times, assign 1
  #if the site was sampled across years, assign 2
  cust_dat_for_dupes$isDuplicate[cust_dat_for_dupes$unique.siteID==UID]=
    ifelse(length(anos)==1,
           0,
           ifelse(length(unique(anos))==1,
                  1,2))
  message(paste('completed ID',i,'of',length(unique(cust_dat_for_dupes$unique.siteID))))
}


tail(cust_dat_for_dupes)
cust_dat_for_dupes$NAMC_siteid=cust_dat_for_dupes$site_id
#drop unnecessary columns
cust_dat_for_dupes=cust_dat_for_dupes[,names(cust_dat_for_dupes)%in% c('site_id',
                                                                       'siteLongitude',
                                                                       'siteLatitude','Org',
                                                                       'abbreviation','organization_name',
                                                                       'latitude.1')==F]
cust_dat_for_dupes=as.data.frame(cust_dat_for_dupes)

write.csv(cust_dat_for_dupes,'C://Users//andrew.caudillo.BUGLAB-I9//Box//NAMC//Database//Duplicate_site_cleanup//PNAMP_upto2026_filled_261218e.csv',row.names=F)

if(0){
### OLD ###
#row.id is from the x object (NAMC site coords)
#col.id is from the y object (customer coords)
buffs=as.data.frame(base_dat_sf %>%
                      st_transform(5070)%>%
                      st_buffer(10) %>%
                      st_intersects(st_transform(base_dat_custSF,5070)))
#loop may freeze for a moment or two throughout the process
#, but it is just the console buffering.
for(i in 1:nrow(buffs)){
  if(i ==1){
    warning('This is gonna get cray cray')
  }
  buffs$sampleId1[i]=base_dat_sf$NAMC_sampleId[buffs$row.id[i]]
  buffs$sampleId2[i]=base_dat_custSF$NAMC_sampleId[buffs$col.id[i]]
  message(paste('completed',i,'of',nrow(buffs)))
}

names(buffs)[names(buffs)=='sampleId1']<-'sample_id_NAMC_site_coords'
names(buffs)[names(buffs)=='sampleId2']<-'sample_id_NAMC_cust_coords'
library(mapview)
#check to make sure buffer/intersect worked correctly
mapview(base_dat_sf[base_dat_sf$NAMC_sampleId==188136,],
        col.regions='red',
        map.type='Esri.WorldImagery')+mapview(base_dat_custSF[base_dat_custSF$NAMC_sampleId==188426,],
                                              col.regions='blue',
                                              map.type='Esri.WorldImagery')

supp_dat$sample_date=as.Date(supp_dat$sample_date,format='%Y-%m-%d')
newerdat=supp_dat[supp_dat$Org!='Non-Target' & supp_dat$sample_date >=as.Date('2021-01-01',format='%Y-%m-%d'),]
table(newerdat$Org)

table(supp_dat$organization_name)
library(data.table)
newerdat=newerdat[!is.na(newerdat$siteLongitude),]
newerdat_sf=st_as_sf(newerdat,coords=c('siteLongitude','siteLatitude'),crs=4326)


newer_buffs=as.data.frame(base_dat_sf %>%
                            st_transform(5070)%>%
                            st_buffer(10) %>%
                            st_intersects(st_transform(newerdat_sf,5070)))
for(i in 1:nrow(newer_buffs)){
  newer_buffs$sampleId1[i]=base_dat_sf$NAMC_sampleId[newer_buffs$row.id[i]]
  newer_buffs$sampleId2[i]=newerdat_sf$NAMC_sampleId[newer_buffs$col.id[i]]
  message(paste('completed',i,'of',nrow(newer_buffs)))
}
newer_buffs<-newer_buffs[newer_buffs$sampleId1!=newer_buffs$sampleId2,]
#check to make sure buffer/intersect worked correctly
mapview(base_dat_sf[base_dat_sf$NAMC_sampleId==188310,],
        col.regions='yellow')+mapview(newerdat_sf[newerdat_sf$NAMC_sampleId%in% c(221578,221579),],
                                      col.regions='blue')
pts <- st_transform(base_dat_custSF, 5070)

# Find pairs within 10 metres
hits <- st_is_within_distance(pts, pts, dist = 10)

pairs <- do.call(rbind, lapply(seq_along(hits), function(i) {
  j <- hits[[i]][hits[[i]] > i]  # drop self-pairs and duplicate pairs
  if (length(j)) cbind(i = i, j = j)
}))

if (is.null(pairs)) {
  result <- data.frame(i = integer(), j = integer(), distance_m = double())
} else {
  result <- data.frame(
    i = pairs[, "i"],
    j = pairs[, "j"],
    distance_m = as.numeric(
      st_distance(pts[pairs[, "i"], ], pts[pairs[, "j"], ], by_element = TRUE)
    )
  )
}

for(i in 1:nrow(result)){
  result$sample1[i]=base_dat_custSF$verbatimLocationID[result$i[i]]
  result$sample2[i]=base_dat_custSF$verbatimLocationID[result$j[i]]
  result$eventID1[i]=base_dat_custSF$verbatimEventID[result$i[i]]
  result$eventID2[i]=base_dat_custSF$verbatimEventID[result$j[i]]
  message(paste('completed record',i,'of',nrow(result)))
}

result$burn=paste(result$siteId1,result$siteId2,sep='_')
result=result[!duplicated(result$burn),];result=result[,-ncol(result)]
clipr::write_clip(result)

pts <- st_transform(base_dat_sf, 5070)

# Find pairs within 10 metres
hits <- st_is_within_distance(pts, pts, dist = 10)

pairs <- do.call(rbind, lapply(seq_along(hits), function(i) {
  j <- hits[[i]][hits[[i]] > i]  # drop self-pairs and duplicate pairs
  if (length(j)) cbind(i = i, j = j)
}))

if (is.null(pairs)) {
  result <- data.frame(i = integer(), j = integer(), distance_m = double())
} else {
  result <- data.frame(
    i = pairs[, "i"],
    j = pairs[, "j"],
    distance_m = as.numeric(
      st_distance(pts[pairs[, "i"], ], pts[pairs[, "j"], ], by_element = TRUE)
    )
  )
}

for(i in 1:nrow(result)){
  result$sample1[i]=base_dat_sf$NAMC_sampleId[result$i[i]]
  result$sample2[i]=base_dat_sf$NAMC_sampleId[result$j[i]]
  result$siteId1[i]=base_dat_sf$site_id[result$i[i]]
  result$siteId2[i]=base_dat_sf$site_id[result$j[i]]
  message(paste('completed record',i,'of',nrow(result)))
}
result$burn=paste(result$siteId1,result$siteId2,sep='_')
result=result[!duplicated(result$burn),];result=result[,-ncol(result)]
clipr::write_clip(result)

names(newerdat)

all_dat=rbind(base_dat[,c('NAMC_sampleId','site_id','siteLongitude','siteLatitude','verbatimLocationID',
                          'verbatimEventID','eventDate')],
              newerdat[,c('NAMC_sampleId','site_id','siteLongitude','siteLatitude')])

all_dat_sf=st_as_sf(all_dat,coords=c('siteLongitude','siteLatitude'),crs=4326)


pts <- st_transform(all_dat_sf, 5070)

# Find pairs within 10 metres
hits <- st_is_within_distance(pts, pts, dist = 10)

pairs <- do.call(rbind, lapply(seq_along(hits), function(i) {
  j <- hits[[i]][hits[[i]] > i]  # drop self-pairs and duplicate pairs
  if (length(j)) cbind(i = i, j = j)
}))

if (is.null(pairs)) {
  result <- data.frame(i = integer(), j = integer(), distance_m = double())
} else {
  result <- data.frame(
    i = pairs[, "i"],
    j = pairs[, "j"],
    distance_m = as.numeric(
      st_distance(pts[pairs[, "i"], ], pts[pairs[, "j"], ], by_element = TRUE)
    )
  )
}

for(i in 1:nrow(result)){
  result$sample1[i]=all_dat_sf$NAMC_sampleId[result$i[i]]
  result$sample2[i]=all_dat_sf$NAMC_sampleId[result$j[i]]
  result$siteId1[i]=all_dat_sf$site_id[result$i[i]]
  result$siteID2[i]=all_dat_sf$site_id[result$j[i]]
  message(paste('completed record',i,'of',nrow(result)))
}

result$burn=paste(result$siteId1,result$siteID2,sep='_')
result=result[!duplicated(result$burn),];result=result[,-ncol(result)]
clipr::write_clip(result)


mapview::mapview(all_dat_sf[all_dat_sf$site_id==36565,],col.regions='red')+
  mapview(all_dat_sf[all_dat_sf$site_id==34366,],col.regions='blue')
}
if(0){
  #base_dat=base_dat[!is.na(base_dat$siteLongitude),]
  #base_dat_sf=st_as_sf(base_dat,coords=c('siteLongitude','siteLatitude'),crs=4326)
  base_dat$eventDate=anytime::anydate(base_dat$eventDate)
  base_dat_custSF=st_as_sf(base_dat,coords=c('longitude','latitude'),crs=4326)



  #### updated Step #1 from Jennifer's email
  #do a 10m buffer around all the organization coords, then see which are duplicates
  #get distance, as well.
  pts <- st_transform(base_dat_custSF, 5070)
  buff <- st_buffer(pts, 10)

  hits <- st_intersects(buff, buff)

  ij <- do.call(rbind, lapply(seq_along(hits), function(i) {
    if (length(hits[[i]])) {
      cbind(i = i, j = hits[[i]])
    }
  }))

  buff_pairs <- if (is.null(ij)) {
    data.frame(i = integer(), j = integer())
  } else {
    ij <- unique(ij[ij[, "i"] < ij[, "j"], , drop = FALSE])
    as.data.frame(ij)
  }
  #loop may freeze for a moment or two throughout the process
  #, but it is just the console buffering.
  for(i in 1:nrow(buff_pairs)){
    buff_pairs$sample1[i]=base_dat_custSF$verbatimLocationID[buff_pairs$i[i]]
    buff_pairs$sample2[i]=base_dat_custSF$verbatimLocationID[buff_pairs$j[i]]
    buff_pairs$event1[i]=base_dat_custSF$verbatimEventID[buff_pairs$i[i]]
    buff_pairs$event2[i]=base_dat_custSF$verbatimEventID[buff_pairs$j[i]]
    message(paste('completed',i,'of',nrow(buff_pairs)))
  }
  #clipr::write_clip(buff_pairs)

  #populating the spreadsheet

  cust_dat_for_dupes=base_dat

  id_dupes <- as.matrix(buff_pairs[, 1:2])
  id_dupes <- apply(id_dupes, 2, as.integer)

  # Ignore incomplete id_dupes
  id_dupes <- id_dupes[complete.cases(id_dupes), , drop = FALSE]

  processed <- integer(0)
  for (i in seq_len(nrow(id_dupes))) {
    if (i %in% processed) next

    group <- unique(id_dupes[i, ])
    group_id_dupes <- i

    repeat {
      # Find all id_dupes touching the current group
      touching <- which(
        id_dupes[, 1] %in% group | id_dupes[, 2] %in% group
      )

      expanded_group <- unique(c(group, id_dupes[touching, ]))

      if (setequal(expanded_group, group)) break
      group <- expanded_group
    }

    processed <- union(processed, touching)

    # Calculate once for the whole group, then assign consistently.
    selected <- cust_dat_for_dupes[group, , drop = FALSE]
    selected=selected[selected$eventDate==min(selected$eventDate),]
    value <- selected$verbatimLocationID  # Replace with your group-level rule
    cust_dat_for_dupes$unique.siteID[group] <- value
    message(paste('completed row',i,'of',nrow(id_dupes)))
  }

  #final filling step
  #make sure any blanks (which came from non-duplicates)
  #get filled appropriately
  cust_dat_for_dupes$unique.siteID=ifelse(is.na(cust_dat_for_dupes$unique.siteID),
                                          cust_dat_for_dupes$verbatimLocationID,cust_dat_for_dupes$unique.siteID)
  #create a new column to track what kind of duplicates were observed
  #0 = no duplicate
  #1 = revisits within the same year
  #2 = revisits across years
  #make the column NA for now, then fill it out in the loop.
  cust_dat_for_dupes$isDuplicate=NA
  for(i in 1:length(unique(cust_dat_for_dupes$unique.siteID))){
    UID=unique(cust_dat_for_dupes$unique.siteID)[i]
    selected=cust_dat_for_dupes[which(cust_dat_for_dupes$unique.siteID==UID),]
    anos=lubridate::year(selected$eventDate)
    #if the site is not a duplicate, assign 0
    #if the site was sampled in the same year multiple times, assign 1
    #if the site was sampled across years, assign 2
    cust_dat_for_dupes$isDuplicate[cust_dat_for_dupes$unique.siteID==UID]=
      ifelse(length(anos)==1,
             0,
             ifelse(length(unique(anos))==1,
                    1,2))
    message(paste('completed ID',i,'of',length(unique(cust_dat_for_dupes$unique.siteID))))
  }


  head(cust_dat_for_dupes)
  cust_dat_for_dupes$NAMC_siteid=cust_dat_for_dupes$site_id
  #drop unnecessary columns
  cust_dat_for_dupes=cust_dat_for_dupes[,names(cust_dat_for_dupes)%in% c('site_id',
                                                                         'siteLongitude',
                                                                         'siteLatitude','Org')==F]
  #better to write csv than to clipr because of weird formatting issues that come up
  #for some reason. Output looks weird if you clipr this.
  write.csv(cust_dat_for_dupes,'C://Users//andrew.caudillo.BUGLAB-I9//Box//NAMC//Database//Duplicate_site_cleanup//PNAMP_filled.csv',row.names=F)
  mapview(base_dat_custSF[9,],
          col.regions='blue')+mapview(base_dat_custSF[1608,],
                                      col.regions='red')+mapview(base_dat_custSF[2986,],)
}
