
library(tidyverse) # Data processing and visualization
library(httr) # HTTP API requests
library(httr2) # HTTP API requests
library(sf)
library(jsonlite)
library(glue)
# set working directory if needed

root_url <- "https://api.climateengine.org/"
# Define your API key here
key=key

endpoint = '/home/key_expiration' # Define endpoint
test_r <- GET(paste0(root_url, endpoint), config = add_headers(Authorization = key))
print(content(test_r, "text",  encoding = "ISO-8859-1"))


parse_coordinates_batch <- function(polygons){

  # Pulls coordinates by row, formats them and concatenate
  format_individual_polygon_coords <- function(x){
    coords_df <- as_tibble(st_coordinates(x))[, 1:2, drop = FALSE]  # X,Y
    coords_inner <- map_chr(seq_len(nrow(coords_df)), function(i){
      paste0("[", coords_df[[1]][i], ",", coords_df[[2]][i], "]")
    }) %>% paste(collapse = ",")
    coords_str <- paste0('[', coords_inner, ']')
  }

  individual_polygons <- map(seq_len(nrow(polygons)), ~format_individual_polygon_coords(polygons[.x, ]))

  # Concatenates individual polygon coordinates into a single string
  all_polygons<- paste0('[', paste(individual_polygons, collapse = ','), ']')

  return(all_polygons)
}

# Function to pull down CE timeseries data over one or more polygons from CE.
# Function can only handle single-part polygons
pull_ts = function(polygons, dataset,var, poly_id_col,s_date,e_date,a_reducer='mean' ) {

  #set API end point
  endpoint <- "/timeseries/native/coordinates"

  #extract polygon ids
  ids <- polygons %>% pull(!!sym(poly_id_col))

  #parse polygon coordinates for use in API call
  poly_coords <- parse_coordinates_batch(polygons)

  # pass multiple variables to api
  #  var_str <- paste(var, collapse = ",")
  var_str <- var

  # Define API arguments time-series endpoint
  query <- list(dataset = dataset,
                variable = var_str,
                #mask_image_id=mask_image_id,
                start_date = s_date,
                end_date = e_date,
                coordinates = poly_coords,
                area_reducer = a_reducer)
  print(query)

  # make request
  outputs <- GET(paste0(root_url, endpoint), config = add_headers(Authorization = key), query = query)
  print(outputs)

  # parse json to extract dataframe
  lst <- content(outputs, "parsed")

  df <- imap_dfr(lst$Data, function(block, i) {
    map_dfr(block$Data, ~tibble(!!!.x)) %>%
      mutate(polygon_id = ids[i], .before = 1)
  })

  # Make Date column proper Date if present
  if ("Date" %in% names(df)) {
    df <- df %>% mutate(date = as.Date(Date)) %>%
      dplyr::select(-Date)
  }
}

##### read in samples or sites from NAMC database
master=st_make_valid(st_read("C:/Users/A01964518/Box/NAMC WATS Department Files/GIS/Watersheds/Mastersheds/mastersheds.shp"))
library(NAMCr)
s=query("samples",projectId=7922)
da=s
da=da[,c('sampleDate','siteId','sampleId')]
watersheds=left_join(watersheds,da,by='siteId')
watersheds$sampleDate=lubridate::ymd(watersheds$sampleDate)

watersheds$sampleID=as.numeric(watersheds$sampleId)
library(rmapshaper)

# Assuming you have an sf object named 'my_shape'
# Simplify the geometry using a 'keep' parameter (percentage of vertices to retain)
# A lower 'keep' value results in more simplification.
watersheds <- ms_simplify(watersheds, keep = 0.005, keep_shapes = TRUE)


data=data.frame(date=as.Date(character()),
                polygon_id=character(),
                output=numeric())

for (i in 1:56) {
  data1<- pull_ts(
    polygons = watersheds[i,],
    poly_id_col = 'sampleID', # polygon
    dataset='PRISM_MONTHLY_800m', # variable
    var='tmean', # start date
    s_date =  paste0(lubridate::year(watersheds$FieldEvalDate[i]),"-01-01"), # end date
    e_date = paste0(lubridate::year(watersheds$FieldEvalDate[i]),"-12-30"),
    a_reducer = 'mean' # spatial reducer
  )
  data=rbind(data,data1)

}



for (i in 1:600) {
  data1<- pull_ts(
    polygons = watersheds[i,],
    poly_id_col = 'sampleID', # polygon
    dataset='GRIDMET_DROUGHT', # variable
    var='short_term_blend', # start date
    s_date = watersheds$FieldEvalDate[i]-5, # end date
    e_date = watersheds$FieldEvalDate[i],
    a_reducer = 'mean' # spatial reducer
  )
  data=rbind(data,data1)

}


for (i in 1:626) {
  data1<- pull_ts(
    polygons = watersheds[i,],
    poly_id_col = 'sampleID', # polygon
    dataset='GRIDMET_DROUGHT', # variable
    var='long_term_blend', # start date
    s_date = watersheds$sampleDate[i]-5, # end date
    e_date = watersheds$sampleDate[i],
    a_reducer = 'mean' # spatial reducer
  )
  data=rbind(data,data1)

}

for (i in 1:2) {
  data1<- pull_ts(
    polygons = watersheds[i,],
    poly_id_col = 'sampleID', # polygon
    dataset='LANDSAT_SR', # variable
    var='NDVI', # start date
    s_date =  '2013-03-01', # end date
    e_date =paste0(lubridate::year(watersheds$FieldEvalDate[i]),"-09-30") ,
    a_reducer = 'mean' ,# spatial reducer,
    mask_image_id='VBET'
  )
  data=rbind(data,data1)

}


for (i in 1:2) {
  data1<- pull_ts(
    polygons = watersheds[i,],
    poly_id_col = 'sampleID', # polygon
    dataset='RAP_COVER', # variable
    var='BGR', # start date
    s_date =  paste0(lubridate::year(watersheds$FieldEvalDate[i]),"-01-01"), # end date
    e_date = paste0(lubridate::year(watersheds$FieldEvalDate[i]),"-01-01"),
    a_reducer = 'mean' # spatial reducer
  )
  data=rbind(data,data1)

}
