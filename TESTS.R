# Run from the extracted folder with: Rscript TESTS.R
# To additionally test the real USGS service: set RUN_LIVE_USGS=true.
source("app.R", local = TRUE)
stopifnot(abs(haversine(0,0,0,1)-111.195)<.01,
          abs(haversine(0,179,0,-179)-222.39)<.02)
fixture <- data.frame(
  id=c("a","b","c","c","d"),
  time=rep("2023-02-06T12:00:00.000Z",5),
  latitude=c(37,37,37,37,37), longitude=rep(36,5), mag=c(7,5,5,5,4),
  depth=c(69.99,70,300,300,-1), place=rep("Test",5),magType=rep("mw",5))
cl <- clean_events(fixture)
stopifnot(nrow(cl$data)==3L, identical(cl$data$depth_class,classes),cl$excluded==2L)
stopifnot(nrow(clean_events(fixture[FALSE,])$data)==0L)

(function() {
  real_count <- count_usgs
  real_query <- read_usgs_csv
  on.exit({count_usgs <<- real_count;read_usgs_csv <<- real_query},add=TRUE)
  count_usgs <<- function(args) {
    a <- as.Date(substr(args$starttime,1,10))
    b <- as.Date(substr(args$endtime,1,10))
    if (as.numeric(b-a)>1) 20000 else 1
  }
  read_usgs_csv <<- function(args) {
    rec <- fixture[1,]
    rec$id <- substr(args$starttime,1,10)
    rec$time <- paste0(rec$id,"T12:00:00.000Z")
    rec
  }
  p <- list(start=as.Date("2020-01-01"),end=as.Date("2020-01-02"),all_time=FALSE,
            world=TRUE,mag=5,lat=0,lon=0,radius=600)
  out <- fetch_catalogue(p)
  stopifnot(nrow(out$data)==2L, length(unique(out$data$id))==2L)
})()
if (identical(tolower(Sys.getenv("RUN_LIVE_USGS")),"true")) {
  p <- list(start=as.Date("2023-02-06"),end=as.Date("2023-02-06"),all_time=FALSE,
            world=FALSE,mag=5,lat=37.5753,lon=36.9228,radius=400)
  out <- fetch_catalogue(p,progress=message)
  stopifnot(any(out$data$mag>=7,na.rm=TRUE))
}
message("All requested checks passed.")
