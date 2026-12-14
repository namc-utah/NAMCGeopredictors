base_dat=read.csv("C://Users//andrew.caudillo.BUGLAB-I9//Box//NAMC//Database//Duplicate_site_cleanup//PNAMP_dataset2 Add EMAP sites not in public dataset.csv")
supp_dat=read.csv("C://Users//andrew.caudillo.BUGLAB-I9//Box//NAMC//Database//Duplicate_site_cleanup//all_sites_coords_and_info_261214.csv")
supp_dat$NAMC_sampleId=as.character(supp_dat$NAMC_sampleId)
master_order=names(base_dat)
library(dplyr)
library(sf)
base_dat=base_dat %>%
  left_join(supp_dat[,c('NAMC_sampleId','site_id','siteLongitude','siteLatitude','Org')],
            by='NAMC_sampleId')

base_dat=base_dat[!is.na(base_dat$siteLongitude),]
base_dat_sf=st_as_sf(base_dat,coords=c('siteLongitude','siteLatitude'),crs=4326)

base_dat_custSF=st_as_sf(base_dat,coords=c('longitude','latitude'),crs=4326)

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
