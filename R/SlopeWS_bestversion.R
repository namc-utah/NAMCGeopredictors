def_samples = NAMCr::query(
  api_endpoint = "samples",
  boxId=13633
)
siteIds=unlist(unique(def_samples$siteId))
def_sites=list()
# for each site in def_predictors get site coordinates and comid from database
# store as a list of lists referenced by "x" plus the siteId
for (t in 1:length(siteIds)){
  if(t==1){
    def_sites= unlist(NAMCr::query(
      api_endpoint = "siteInfo",
      include = c("siteId", "siteName", "usState", "location","waterbodyCode"),
      siteId = siteIds[t]
    ))
  } else {def_sites1= unlist(NAMCr::query(
    api_endpoint = "siteInfo",
    include = c("siteId", "siteName", "usState", "location","waterbodyCode"),
    siteId = siteIds[t]
  ))
  def_sites=as.data.frame(rbind(def_sites,def_sites1))
  }
}



# get watersheds in from the mastersheds shapefile/geodatabase on box
def_watersheds=sf::st_make_valid(sf::st_read(watershed_file_path, query=sprintf('SELECT * FROM %s WHERE siteId in(%s)',watershed_layer_name, inLOOP(substr(siteIds, 1, 10)))))
#csv from Python script, which allows timeouts to avoid long runtimes
#performs max flow length already, so no need to read in the raster and get the max value in R!
flowL_sheet=read.csv("C://SlopeWS//flowlength_13633_results.csv")
slopes=list()
for (s in 1:nrow(def_watersheds)){
  message(s)
  message(siteIds[s])
  polygon2process=def_watersheds[s,2]
  max_flow_length=flowL_sheet$max_flow_length[flowL_sheet$siteId==siteIds[s]]
  max_watershed_elevation=ELVmax_WS(polygon2process)
  message('max elev done!')
  min_watershed_elevation=ELVmin_WS(polygon2process)
  message('min elev done!')
  slopes[[s]]=ifelse(max_flow_length==0,
                     0,
                     (max_watershed_elevation-min_watershed_elevation)/max_flow_length)
  print(paste0("processed_",s))
  print(slopes[[s]])
  unlink(paste0(DEM_trashbin,'/*'))#clean out garbage after each iteration to save space
}


slopesdf=as.data.frame(cbind(slopes))
slopesdf$siteId=siteIds

for(i in 1:nrow(slopesdf)){
  NAMCr::save(
    api_endpoint = "setSitePredictorValue",
    siteId =as.numeric(slopesdf$siteId[i]),
    predictorId = 128 ,
    value = as.numeric(slopesdf$slopes[i])
  )
  message('saved slope!')
}
