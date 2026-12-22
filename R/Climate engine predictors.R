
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
    coords_df <- as_tibble(st_coordinates(x)[, 1:2, drop = FALSE])  # X,Y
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


parse_points_batch <- function(points) {
    stopifnot(inherits(points, "sf"))

    xy <- sf::st_coordinates(sf::st_geometry(points))[, 1:2, drop = FALSE]

    # JSON array of coordinate pairs: [[lon1,lat1],[lon2,lat2],...]
    jsonlite::toJSON(
      unname(as.data.frame(xy)),
      auto_unbox = FALSE
    )
}

parse_points_batch(points=pts[1:3,])
# Function to pull down CE timeseries data over one or more polygons from CE.
# Function can only handle single-part polygons
pull_ts = function(polygons, dataset,var, poly_id_col,s_date,e_date,a_reducer='mean' ) {

  #set API end point
  endpoint <<- "/timeseries/native/coordinates"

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
  #outputs <- GET(paste0(root_url, endpoint), config = add_headers(Authorization = key), query = query)
  outputs <- httr::POST(
    paste0(root_url, endpoint),
    httr::add_headers(Authorization = key),
    body = query,
    encode = "json"
  )

  #httr::stop_for_status(outputs)
  lst <- httr::content(outputs, as = "parsed")
  print(outputs)

  # parse json to extract dataframe
  #lst <- content(outputs, "parsed")

  df <- imap_dfr(lst$Data, function(block, i) {
    map_dfr(block$Data, ~tibble(!!!.x)) %>%
      mutate(polygon_id = ids[i], .before = 1)
  })


  # Make Date column proper Date if present
  if ("Date" %in% names(df)) {
    df <- df %>% mutate(date = as.Date(Date)) %>%
      dplyr::select(-Date)
  }
  return(df)
}

pull_pts_ts = function(points, dataset,var, point_id_col,s_date,e_date,a_reducer='mean' ) {

  #set API end point
  endpoint <- "/timeseries/native/coordinates"

  #extract polygon ids
  ids <- points %>% pull(!!sym(point_id_col))

  #parse polygon coordinates for use in API call
  pt_coords <- parse_points_batch(points)

  # pass multiple variables to api
  #  var_str <- paste(var, collapse = ",")
  var_str <- var

  # Define API arguments time-series endpoint
  query <- list(dataset = dataset,
                variable = var_str,
                #mask_image_id=mask_image_id,
                start_date = s_date,
                end_date = e_date,
                coordinates = pt_coords,
                area_reducer = a_reducer)
  print(query)

  # make request
  #outputs <- GET(paste0(root_url, endpoint), config = add_headers(Authorization = key), query = query)
  outputs <- httr::POST(
    paste0(sub("/$", "", root_url), endpoint),
    httr::add_headers(Authorization = key),
    body = query,
    encode = "json"
  )

  cat("Status:", httr::status_code(outputs), "\n")
  body_text <- httr::content(outputs, as = "text", encoding = "UTF-8")
  cat(body_text, "\n")

  if (httr::http_error(outputs)) {
    stop("Climate Engine request failed; see status and response above.")
  }

  lst <- jsonlite::fromJSON(body_text, simplifyVector = FALSE)
  str(lst, max.level = 4)

  df <- imap_dfr(lst$Data, function(block, i) {
    map_dfr(block$Data, ~tibble(!!!.x)) %>%
      mutate(point_id = ids[i], .before = 1)
  })


  # Make Date column proper Date if present
  if ("Date" %in% names(df)) {
    df <- df %>% mutate(date = as.Date(Date)) %>%
      dplyr::select(-Date)
  }
  return(df)
}


##### read in samples or sites from NAMC database
master=st_make_valid(st_read(watershed_file_path))
library(NAMCr)
s=NAMCr::query("samples",projectId=projectId)
si=NAMCr::query('sites',projectIds=projectId)
da=s
da=da[,c('sampleDate','siteId','sampleId')]

pts=dplyr::left_join(s,si[,c('siteId','longitude','latitude','waterbodyCode')],by='siteId')
pts=st_as_sf(pts,coords=c('longitude','latitude'),crs=4326)
da$siteId=as.character(da$siteId)
watersheds=left_join(da,master,by='siteId')
watersheds$sampleDate=lubridate::ymd(watersheds$sampleDate)

watersheds$sampleID=as.numeric(watersheds$sampleId)
library(rmapshaper)

# Assuming you have an sf object named 'my_shape'
# Simplify the geometry using a 'keep' parameter (percentage of vertices to retain)
# A lower 'keep' value results in more simplification.
watersheds$geometry <- ms_simplify(watersheds$geometry, keep = 0.005, keep_shapes = TRUE)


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
for (i in 1:nrow(pts)) {
  if(i>1){
    Sys.sleep(1)
  }
  pi=pts[i,]
  data1<- pull_pts_ts(
    points = pi,
    point_id_col = 'sampleId', # polygon
    dataset='PRISM_DAILY_800m', # variable
    var='ppt', # start date
    s_date =  paste0((lubridate::year(pi$sampleDate))-1,"-01-01"), # end date
    e_date = paste0((lubridate::year(pi$sampleDate))-1,"-12-31"),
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


params <- list(
  dataset = "PRISM_DAILY_800m",
  variable = "tmean",
  start_date = "2025-01-01",
  end_date = "2025-12-30",
  coordinates = parse_coordinates_batch(polygons=pts[1,]),  # create this with parse_coordinates_batch()
  area_reducer = "mean"
)

test <- httr::GET(
  paste0(root_url, "/timeseries/native/coordinates"),
  httr::add_headers(Authorization = key),
  query = params
)

httr::status_code(test)
httr::content(test, as = "text", encoding = "UTF-8")
