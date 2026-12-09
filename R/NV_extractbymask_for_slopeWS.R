sheddy_list=list()
for (s in 1:nrow(def_watersheds)){
  message(s)
  message(siteIds[s])
  polygon2process=def_watersheds[s,2]
  #polygon2process=def_watersheds[1,2]
  polygon2processtrans<-sf::st_transform(polygon2process, 5072)# transforming to CRS of NV D8 point Flow Direction
  #write buffer of watershed out as a shapefile
  sf::st_write(polygon2processtrans,paste0(DEM_trashbin,'//',siteIds[s],'polygon2processtrans.shp'))#write it out to your project working directory!
  # clip the NV flow accumulation grid to the watershed boundary using the spatial analyst extract by mask tool and save to local app data. File path of the new file created will be stored in the extract2 object
  clippedFlowRaster=sa$ExtractByMask(in_raster='C://Users//andrew.caudillo.BUGLAB-I9//Box//GIS//GIS_Stats//Nevada//elevation//NVFLD8.tif',in_mask_data=paste0(DEM_trashbin,'//',siteIds[s],'polygon2processtrans.shp'))

  print(paste0("processed ",s))
  sheddy_list[[s]]=polygon2processtrans
  unlink(paste0(DEM_trashbin,'/*'))#clean out garbage after each iteration to save space
}
ok=do.call(rbind,sheddy_list)

ok$siteId=siteIds

st_write(ok,'C://SlopeWS//13633_clips.shp')
