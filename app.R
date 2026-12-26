# SeismoScope | Historical and on-demand USGS earthquake explorer
# Compatible with the existing Posit Connect Shiny deployment.
# Keep the original catalog.rds alongside this file for the 2023 coursework snapshot.
library(shiny)
library(leaflet)
library(ggplot2)
library(DT)

USGS <- "https://earthquake.usgs.gov/fdsnws/event/1/"
MIN_DATE <- as.Date("1000-01-01")
utc_today <- function() as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
classes <- c("Shallow", "Intermediate", "Deep")
colors <- c(Shallow = "#E46C37", Intermediate = "#D3A02E", Deep = "#3274B9")
depth_labels <- c("Shallow (0 to <70 km)", "Intermediate (70 to <300 km)", "Deep (300 km and above)")
MAX_RECORDS <- 150000L
MAP_MAX <- 10000L

haversine <- function(lat, lon, lat2, lon2) {
  rad <- pi / 180
  p <- sin((lat2 - lat) * rad / 2)^2 +
    cos(lat * rad) * cos(lat2 * rad) * sin((lon2 - lon) * rad / 2)^2
  6371.0088 * 2 * asin(sqrt(pmin(1, pmax(0, p))))
}
stopifnot(abs(haversine(0, 0, 0, 1) - 111.195) < .01,
          abs(haversine(0, 179, 0, -179) - 222.39) < .02)
empty_events <- function() data.frame(
  id = character(), time = as.POSIXct(character(), tz = "UTC"),
  latitude = numeric(), longitude = numeric(), mag = numeric(), depth = numeric(),
  place = character(), magType = character(), year = integer(), month = integer(),
  depth_class = character(), distance_km = numeric(), stringsAsFactors = FALSE
)

clean_events <- function(raw) {
  if (!nrow(raw)) return(list(data = empty_events(), excluded = 0L))
  required <- c("id", "time", "latitude", "longitude", "mag", "depth")
  if (!all(required %in% names(raw))) stop("USGS returned an unexpected catalogue schema.")
  n_input <- nrow(raw)
  for (nm in c("latitude", "longitude", "mag", "depth")) {
    raw[[nm]] <- suppressWarnings(as.numeric(raw[[nm]]))
  }
  if (!inherits(raw$time, "POSIXt")) {
    raw$time <- as.POSIXct(raw$time, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
  }
  if (!"place" %in% names(raw)) raw$place <- NA_character_
  if (!"magType" %in% names(raw)) raw$magType <- NA_character_
  raw$id <- as.character(raw$id)
  raw$place <- as.character(raw$place)
  raw$magType <- as.character(raw$magType)
  raw$place[is.na(raw$place) | !nzchar(raw$place)] <- "Location not reported"
  raw$magType[is.na(raw$magType) | !nzchar(raw$magType)] <- "Not reported"
  keep <- !is.na(raw$id) & nzchar(raw$id) & !is.na(raw$time) &
    is.finite(raw$latitude) & abs(raw$latitude) <= 90 &
    is.finite(raw$longitude) & abs(raw$longitude) <= 180 &
    is.finite(raw$mag) & is.finite(raw$depth) & raw$depth >= 0
  x <- raw[keep, c(required, "place", "magType"), drop = FALSE]
  x <- x[!duplicated(x$id), , drop = FALSE]
  x$year <- as.integer(format(x$time, "%Y", tz = "UTC"))
  x$month <- as.integer(format(x$time, "%m", tz = "UTC"))
  x$depth_class <- as.character(cut(x$depth, c(0, 70, 300, Inf),
                                     labels = classes, right = FALSE))
  x$distance_km <- rep(NA_real_, nrow(x))
  list(data = x, excluded = n_input - nrow(x))
}

# Preserve the original course snapshot without making it necessary for other searches.
legacy <- NULL
if (file.exists("catalog.rds")) {
  legacy <- tryCatch({
    x <- clean_events(readRDS("catalog.rds"))$data
    if (nrow(x) && all(x$year == 2023L) && all(x$mag >= 5)) x else NULL
  }, error = function(e) NULL)
}

api_url <- function(path, args) {
  parts <- mapply(function(k, v) paste0(k, "=", utils::URLencode(as.character(v), reserved = TRUE)),
                 names(args), args, USE.NAMES = FALSE)
  paste0(USGS, path, "?", paste(parts, collapse = "&"))
}
get_text <- function(url) {
  old <- options(timeout = max(90L, getOption("timeout", 60L)))
  on.exit(options(old), add = TRUE)
  for (attempt in 1:2) {
    f <- tempfile()
    result <- tryCatch({
      status <- suppressWarnings(utils::download.file(url, f, mode = "wb",
                                      method = "libcurl", quiet = TRUE))
      if (!identical(as.integer(status), 0L)) stop("USGS request failed.")
      if (!file.exists(f)) stop("USGS returned no response file.")
      readLines(f, warn = FALSE, encoding = "UTF-8")
    }, error = function(e) e)
    unlink(f)
    if (!inherits(result, "error")) return(result)
    if (attempt < 2) Sys.sleep(.5)
  }
  stop("The USGS service did not respond successfully. Check the date range or try again.")
}
read_usgs_csv <- function(args) {
  z <- get_text(api_url("query", c(args, list(format = "csv", orderby = "time-asc"))))
  if (!length(z) || !any(nzchar(z))) return(empty_events()[, 1:8])
  x <- tryCatch(read.csv(text = paste(z, collapse = "\n"), stringsAsFactors = FALSE,
                         check.names = FALSE), error = function(e) NULL)
  if (is.null(x) || !all(c("id","time","mag","depth","latitude","longitude") %in% names(x))) {
    stop("USGS returned a response that could not be interpreted as an earthquake catalogue.")
  }
  x
}
count_usgs <- function(args) {
  z <- get_text(api_url("count", args))
  n <- suppressWarnings(as.numeric(trimws(paste(z, collapse = ""))))
  if (length(n) != 1L || !is.finite(n) || n < 0 || n != floor(n)) {
    stop("USGS returned an invalid event count.")
  }
  n
}
date_iso <- function(d) paste0(format(as.Date(d), "%Y-%m-%d"), "T00:00:00")
base_args <- function(p, a, b) {
  vals <- list(starttime = date_iso(a), endtime = date_iso(b),
               minmagnitude = p$mag, eventtype = "earthquake")
  if (!p$world) vals <- c(vals, list(latitude = p$lat, longitude = p$lon,
           maxradiuskm = min(20001.6, p$radius * 1.005 + 1)))
  vals
}

# Each request is kept within the USGS documented time and record limits.
# If a time window contains >= 20,000 events, it is divided across dates.
# A failure stops the entire search instead of presenting partial results as complete.
fetch_catalogue <- function(p, progress = function(x) NULL) {
  start <- p$start
  stop_date <- p$end + 1
  if (p$all_time) {
    progress("Finding the earliest available record matching location and magnitude")
    first <- read_usgs_csv(c(base_args(p, MIN_DATE, stop_date), list(limit = 1L)))
    if (!nrow(first)) return(list(data = empty_events(), excluded = 0L))
    first_day <- as.Date(substr(as.character(first$time[1]), 1, 10))
    if (is.na(first_day)) stop("Could not determine the first catalogue date.")
    start <- max(MIN_DATE, first_day)
  }

  cleaned_sets <- list()
  excluded <- 0L
  retrieved <- 0L
  add_window <- function(a, b) {
    args <- base_args(p, a, b)
    n <- count_usgs(args)
    if (n == 0) return(invisible(NULL))
    if (n >= 20000) {
      if (as.numeric(b-a) <= 1) stop("A single day exceeds the service limit. Increase minimum magnitude or reduce the radius.")
      mid <- a + floor(as.numeric(b-a)/2)
      add_window(a, mid)
      add_window(mid, b)
      return(invisible(NULL))
    }
    d <- read_usgs_csv(c(args, list(limit = 20000L)))
    if (nrow(d) != n) {
      # Re-query once because catalogue revisions may occur between count and download.
      n <- count_usgs(args)
      if (n >= 20000) {
        if (as.numeric(b-a) <= 1) stop("A single day exceeds the service limit. Use narrower filters.")
        mid <- a + floor(as.numeric(b-a)/2)
        add_window(a, mid); add_window(mid, b)
        return(invisible(NULL))
      }
      d <- read_usgs_csv(c(args, list(limit = 20000L)))
      if (nrow(d) != n) stop("The catalogue changed while downloading. Please repeat the search.")
    }
    retrieved <<- retrieved + nrow(d)
    if (retrieved > MAX_RECORDS) stop("This search exceeds the 150,000-event processing limit. Narrow the date range, raise the magnitude threshold, or reduce the radius.")
    cl <- clean_events(d)
    excluded <<- excluded + cl$excluded
    if (nrow(cl$data)) cleaned_sets[[length(cleaned_sets)+1L]] <<- cl$data
    invisible(NULL)
  }
  # 730-day windows satisfy the published worldwide time and count limits,
  # and 1,460-day windows are used for radius queries.
  width <- if (p$world) 730L else 1460L
  a <- start
  while (a < stop_date) {
    b <- min(a + width, stop_date)
    progress(sprintf("Downloading %s to %s (UTC)", format(a), format(b - 1)))
    add_window(a, b)
    a <- b
  }
  if (!length(cleaned_sets)) return(list(data = empty_events(), excluded = excluded))
  x <- do.call(rbind, cleaned_sets)
  repeated <- duplicated(x$id)
  excluded <- excluded + sum(repeated)
  list(data = x[!repeated, , drop = FALSE], excluded = excluded)
}

css <- '
.container-fluid{max-width:1550px;padding:20px;background:#f3f6fa;color:#193149}
body{background:#f3f6fa;font-family:Arial,sans-serif}.hero{background:#132d45;color:white;border-radius:12px;padding:22px 25px;margin-bottom:18px}
.hero h1{margin:4px 0 8px;font-weight:700;font-size:34px}.hero p{color:#cbdbe8;margin:0}
.eyebrow{font-size:11px;letter-spacing:1.8px;color:#a9c5db}.panelbox,.well{background:white;border:1px solid #dce4ed;border-radius:10px;padding:15px;box-shadow:none}
.panelbox{margin-bottom:14px}.panelbox h4{font-weight:700;margin-top:0}.metric{background:white;border:1px solid #dce4ed;border-radius:10px;padding:12px;margin-bottom:14px;min-height:102px}
.metric-label{font-size:11px;letter-spacing:.5px;text-transform:uppercase;color:#536a80}.metric-value{font-size:28px;font-weight:700;color:#153b57;line-height:1.6}
.metric-note{font-size:11px;color:#65778a}.fine{font-size:12px;color:#53677d}.btn-primary{background:#176b74;border-color:#176b74}
.btn-primary:hover,.btn-primary:focus{background:#124e57;border-color:#124e57;color:white}.leaflet-container{border-radius:6px}
.well .control-label{font-weight:600}.section-title{font-size:11px;font-weight:700;letter-spacing:.6px;color:#176b74;margin:12px 0}
.footer{padding:12px 0;font-size:12px;color:#53677d}.status{padding:12px 14px;border-radius:8px;background:#e7f0f5;margin-bottom:14px;color:#153b57;border-left:4px solid #176b74}
.warn{background:#fff2da;border-left-color:#ca8a04}.err{background:#fde9e6;border-left-color:#b94e42}.btn{white-space:normal;margin-bottom:4px}
.shiny-input-container{max-width:100%}.date-picker{width:100%}.small-btns .btn{font-size:11px}
'
metric <- function(label, id, note) div(class = "metric",
  div(class = "metric-label", label), div(class = "metric-value", textOutput(id, inline = TRUE)),
  div(class = "metric-note", note))

ui <- fluidPage(title = "SeismoScope | Earthquake Explorer",
  tags$head(tags$style(HTML(css))),
  div(class = "hero", div(class = "eyebrow", "CIVIL INFRASTRUCTURE ANALYTICS"),
      h1("SeismoScope"), p("Site-Specific Earthquake Intelligence Dashboard"),
      p(style = "margin-top:7px;font-size:12px;", "USGS historical catalogue | Worldwide | On-demand retrieval")),
  sidebarLayout(sidebarPanel(width = 3,
    div(class = "section-title", "01 SITE CONFIGURATION"),
    p(class = "fine", "Enter coordinates or click the map background."),
    numericInput("lat", "Latitude", 35.68, min = -90, max = 90, step = .0001),
    numericInput("lon", "Longitude", 139.69, min = -180, max = 180, step = .0001),
    actionButton("center", "Center Map on Site"),
    div(class = "small-btns", actionButton("tokyo", "Tokyo"), actionButton("lafayette", "Lafayette"),
        actionButton("turkey", "Kahramanmaras"), actionButton("chittagong", "Chattogram")),
    hr(), div(class = "section-title", "02 CATALOGUE & SEARCH"),
    selectInput("period", "Catalogue period",
      choices = c("2023 course snapshot" = "2023", "2015–2024 decade" = "decade",
                  "1900–present" = "century", "Earliest available–present" = "all",
                  "Last 30 days" = "recent", "Custom dates" = "custom"), selected = "2023"),
    conditionalPanel("input.period == 'custom'",
      dateRangeInput("dates", "Date range (UTC)", start = "2015-01-01", end = utc_today(),
                     min = MIN_DATE, max = utc_today(), format = "yyyy-mm-dd")),
    checkboxInput("world", "Worldwide search (ignore radius)", FALSE),
    conditionalPanel("!input.world",
      sliderInput("radius", "Search radius (km)", min = 25, max = 5000,
                  value = 600, step = 25, sep = ",")),
    sliderInput("mag", "Minimum magnitude", min = 2.5, max = 9.5, value = 5, step = .1),
    p(class = "fine", "M 5.0+ is the original baseline. Smaller-event coverage varies by region and era."),
    actionButton("run", "Search USGS Catalogue", class = "btn-primary", width = "100%"),
    p(class = "fine", "For a new location, date, magnitude or radius, click Search. Long searches may take a few minutes."),
    hr(), div(class = "section-title", "03 REFINE & EXPORT"),
    sliderInput("months", "Month range (UTC)", 1, 12, value = c(1,12), step = 1, sep = ""),
    checkboxGroupInput("depth", "Focal depth classification",
      choices = setNames(classes, depth_labels), selected = classes),
    actionButton("reset", "Reset filters"), downloadButton("csv", "Download filtered CSV"),
    p(class = "fine", "Month and depth filters update the retrieved catalogue immediately. All times are UTC.")),
    mainPanel(width = 9,
      uiOutput("status"),
      fluidRow(column(3, metric("Recorded events","count","Matching selected filters")),
               column(3, metric("Maximum magnitude","largest","Largest matching earthquake")),
               column(3, metric("Nearest epicenter","nearest","Distance from selected site")),
               column(3, metric("Shallow events","shallow","Share of matching events"))),
      div(class = "panelbox", h4("Spatial Distribution of Recorded Earthquakes"),
          leafletOutput("map", height = 495),
          div(style="display:flex;gap:15px;align-items:center;flex-wrap:wrap;margin:10px 0;color:#53677d;font-size:12px;",
              strong("Magnitude marker size"),
              lapply(c(3,5,6,7,8), function(v) span(style="display:inline-flex;align-items:center;gap:5px;",
                span(style=sprintf("display:inline-block;width:%.1fpx;height:%.1fpx;border-radius:50%%;background:#64748b;",
                  2*sqrt(9+18*(v-2.5)),2*sqrt(9+18*(v-2.5)))), paste0("M ",v)))),
          p(class = "fine", "Marker size represents magnitude. Marker color represents focal depth. The teal circle represents the selected search radius."),
          textOutput("map_note")),
      fluidRow(column(7, div(class = "panelbox", h4("Magnitude-Frequency Distribution"), plotOutput("hist", height = 275))),
               column(5, div(class = "panelbox", h4("Engineering Summary"), tableOutput("summary")))),
      fluidRow(column(6, div(class = "panelbox", h4("Annual Distribution of Recorded Events"), plotOutput("annual", height = 250))),
               column(6, div(class = "panelbox", h4("Monthly Distribution of Recorded Events"), plotOutput("monthly", height = 250)))),
      div(class = "panelbox", h4("Earthquake Event Inventory"),
          p(class = "fine", "Search, sort and inspect individual records. Full filtered inventory is available in CSV."),
          DTOutput("table")),
      div(class = "panelbox", h4("Engineering Interpretation"), uiOutput("interpret"),
          strong("Scientific limitations"),
          p("This dashboard supports preliminary historical seismicity screening for bridges, roads, railways and building infrastructure. Recorded epicenters, magnitudes and distances do not establish site seismic hazard, ground-motion intensity, liquefaction susceptibility, recurrence rates or design demand. Catalogue completeness varies across geography, time and magnitude. Different reported magnitude types are not necessarily directly comparable. A zero event count does not establish site safety."),
          p("For physical interventions and design decisions, consult current hazard maps, geotechnical investigations, applicable transportation and building codes, and qualified engineering judgment.")))),
  div(class="footer", strong("Developed by Md. Mynul Hossain Chowdhury"), br(),
      "University of Louisiana at Lafayette | Civil Engineering", br(),
      tags$a("Official USGS Earthquake Catalogue", href="https://earthquake.usgs.gov/earthquakes/search/", target="_blank", rel="noopener"),
      " | ", tags$a("USGS API documentation", href=USGS, target="_blank", rel="noopener"))
)

server <- function(input, output, session) {
  params <- reactive({
    req(input$period, input$mag, input$radius, !is.null(input$world),
        !is.null(input$lat), !is.null(input$lon))
    validate(need(is.finite(input$lat) && abs(input$lat) <= 90 &&
                    is.finite(input$lon) && abs(input$lon) <= 180,
                  "Enter valid geographic coordinates."))
    today <- utc_today()
    ds <- switch(input$period,
      "2023" = as.Date(c("2023-01-01", "2023-12-31")),
      "decade" = as.Date(c("2015-01-01", "2024-12-31")),
      "century" = c(as.Date("1900-01-01"), today),
      "all" = c(MIN_DATE, today),
      "recent" = c(today - 29, today),
      "custom" = as.Date(input$dates))
    validate(need(length(ds) == 2L && all(!is.na(ds)) && ds[1] <= ds[2] &&
                    ds[1] >= MIN_DATE && ds[2] <= today, "Select a valid date range."))
    list(lat = as.numeric(input$lat), lon = as.numeric(input$lon), world = isTRUE(input$world),
         radius = as.numeric(input$radius), mag = as.numeric(input$mag),
         start = ds[1], end = ds[2], all_time = identical(input$period, "all"),
         snapshot = identical(input$period, "2023") && input$mag >= 5)
  })
  result <- reactiveVal(NULL)
  err <- reactiveVal(NULL)
  busy <- reactiveVal(FALSE)
  pending <- reactive({
    r <- result()
    if (is.null(r)) return(TRUE)
    !identical(params(), r$p)
  })
  observeEvent(input$run, {
    err(NULL); result(NULL); busy(TRUE)
    tryCatch({
      p <- params()
      withProgress(message = "Retrieving USGS earthquake records", value = 0, {
        if (p$snapshot && !is.null(legacy)) {
          z <- list(data=legacy, excluded=0L)
          origin <- "Original 2023 USGS snapshot"
        } else {
          z <- fetch_catalogue(p, progress=function(msg) setProgress(detail=msg))
          origin <- "USGS catalogue API"
        }
        x <- z$data
        if (nrow(x)) {
          x$distance_km <- haversine(p$lat,p$lon,x$latitude,x$longitude)
          d <- as.Date(x$time, tz="UTC")
          keep <- d >= p$start & d <= p$end & x$mag >= p$mag
          if (!p$world) keep <- keep & x$distance_km <= p$radius
          x <- x[keep,,drop=FALSE]
          x <- x[order(x$distance_km, x$time),,drop=FALSE]
        }
        setProgress(value=1,detail="Preparing maps and summaries")
        result(list(p=p, data=x, excluded=z$excluded, source=origin, accessed=Sys.time()))
        if (p$world) {
          leafletProxy("map") |> setView(lng=0,lat=15,zoom=2)
        } else {
          center(p$lat,p$lon,p$radius)
        }
      })
    }, error=function(e) {
      msg <- conditionMessage(e)
      if (!nzchar(msg)) msg <- "Enter valid site coordinates and dates."
      err(msg)
    })
    busy(FALSE)
  }, ignoreNULL=FALSE)
  output$status <- renderUI({
    if (busy()) return(div(class="status", "Searching USGS. Please wait."))
    if (!is.null(err())) return(div(class="status err", strong("Search unavailable. "), err(),
                                            " No partial results are being displayed."))
    r <- result()
    if (is.null(r)) return(div(class="status", "Select a site and search the catalogue."))
    if (pending()) return(div(class="status warn", strong("Search settings changed. "),
           "Click Search USGS Catalogue to update the results. Previous results are hidden."))
    div(class="status", strong(sprintf("%s to %s UTC", r$p$start,r$p$end)),
        " | ", if (r$p$world) "Worldwide" else sprintf("%g km radius",r$p$radius),
        sprintf(" | %s | %s loaded %s UTC", paste0("M ", r$p$mag, "+"), r$source,
                format(r$accessed,"%Y-%m-%d %H:%M",tz="UTC")))
  })
  filtered <- reactive({
    r <- result()
    validate(need(!is.null(r) && !pending() && !busy(), "Run the catalogue search to view results."))
    x <- r$data
    x[x$month >= input$months[1] & x$month <= input$months[2] &
        x$depth_class %in% input$depth, , drop=FALSE]
  })
  output$count <- renderText(format(nrow(filtered()),big.mark=",",trim=TRUE))
  output$largest <- renderText({x<-filtered();if(nrow(x))sprintf("M %.1f",max(x$mag))else "—"})
  output$nearest <- renderText({x<-filtered();if(nrow(x))sprintf("%.1f km",min(x$distance_km))else "—"})
  output$shallow <- renderText({x<-filtered();if(nrow(x))sprintf("%.0f%%",100*mean(x$depth_class=="Shallow"))else "—"})

  output$map <- renderLeaflet({
    leaflet(options=leafletOptions(worldCopyJump=TRUE,preferCanvas=TRUE)) |>
      addProviderTiles(providers$OpenStreetMap,group="Street map") |>
      addScaleBar(position="bottomleft") |> setView(139.69,35.68,5) |>
      addLegend(position="bottomright",colors=unname(colors),labels=depth_labels,title="Focal depth")
  })
  center <- function(lat,lon,radius) {
    zoom <- max(2,min(12,floor(log2(20000/radius))))
    leafletProxy("map") |> setView(lng=lon,lat=max(-85,min(85,lat)),zoom=zoom)
  }
  set_site <- function(lat,lon) {
    updateNumericInput(session,"lat",value=lat)
    updateNumericInput(session,"lon",value=lon)
    center(lat,lon,input$radius)
  }
  observeEvent(input$map_click, {
    v <- input$map_click
    updateNumericInput(session,"lat",value=round(v$lat,5))
    updateNumericInput(session,"lon",value=round(((v$lng+180)%%360)-180,5))
  })
  observeEvent(input$center,{p<-params();center(p$lat,p$lon,p$radius)})
  observeEvent(input$tokyo,set_site(35.68,139.69))
  observeEvent(input$lafayette,set_site(30.2241,-92.0198))
  observeEvent(input$turkey,set_site(37.5753,36.9228))
  observeEvent(input$chittagong,set_site(22.3569,91.7832))
  observeEvent(input$reset,{
    updateSelectInput(session,"period",selected="2023")
    updateCheckboxInput(session,"world",value=FALSE)
    updateSliderInput(session,"radius",value=600)
    updateSliderInput(session,"mag",value=5)
    updateSliderInput(session,"months",value=c(1,12))
    updateCheckboxGroupInput(session,"depth",selected=classes)
  })
  observe({
    proxy <- leafletProxy("map") |> clearGroup("site") |> clearGroup("events")
    if (is.null(input$lat)||is.null(input$lon)||!is.finite(input$lat)||!is.finite(input$lon)||
        abs(input$lat)>90||abs(input$lon)>180) return()
    lat <- input$lat;lon <- input$lon
    if (!isTRUE(input$world)) {
      proxy <- proxy |> addCircles(lng=lon,lat=lat,radius=input$radius*1000,
        color="#176b74",weight=2,fillOpacity=.04,group="site",options=pathOptions(interactive=FALSE))
    }
    proxy <- proxy |> addCircleMarkers(lng=lon,lat=lat,radius=7,color="#132d45",
      fillColor="#132d45",fillOpacity=1,weight=2,group="site",label="Selected site")
    if (is.null(result()) || pending() || busy()) return()
    x <- filtered()
    if (nrow(x)>MAP_MAX) x<-x[order(-x$mag,x$distance_km),,drop=FALSE][seq_len(MAP_MAX),,drop=FALSE]
    if (nrow(x)) {
      x$map_lon <- lon + ((x$longitude-lon+180)%%360)-180
      pop <- sprintf('<b>%s</b><br>Magnitude %.2f (%s)<br>Depth %.1f km (%s)<br>Epicentral distance %.1f km<br>%s UTC<br><a href="https://earthquake.usgs.gov/earthquakes/eventpage/%s" target="_blank" rel="noopener">USGS event details</a>',
        htmltools::htmlEscape(x$place),x$mag,htmltools::htmlEscape(x$magType),x$depth,
        x$depth_class,x$distance_km,format(x$time,"%Y-%m-%d %H:%M:%S",tz="UTC"),
        htmltools::htmlEscape(x$id,attribute=TRUE))
      proxy |> addCircleMarkers(data=x,lng=~map_lon,lat=~latitude,group="events",
        radius=sqrt(9+18*pmax(0,x$mag-2.5)),color="#ffffff",weight=1,
        fillColor=unname(colors[x$depth_class]),fillOpacity=.85,popup=pop,layerId=~id)
    }
  })
  output$map_note <- renderText({
    n <- nrow(filtered())
    if(n>MAP_MAX) sprintf("Map displays the %s largest events (nearest first for ties). All %s events are included in summaries and downloads.",format(MAP_MAX,big.mark=","),format(n,big.mark=","))
    else sprintf("Map displays all %s matching events. Click a marker for USGS details.",format(n,big.mark=","))
  })
  plot_theme <- theme_minimal(base_size=12)+theme(panel.grid.major.x=element_blank(),
      plot.margin=margin(8,8,8,8))
  output$hist <- renderPlot({
    x<-filtered();validate(need(nrow(x)>0,"No matching events. Broaden the filters."))
    ggplot(x,aes(mag))+geom_histogram(binwidth=.5,boundary=0,closed="left",fill="#267b83",color="white")+
      labs(x="Magnitude (0.5-unit bins)",y="Recorded event count")+plot_theme
  })
  output$annual <- renderPlot({
    x<-filtered();validate(need(nrow(x)>0,"No matching events."))
    r<-result()
    start_year<-if(r$p$all_time) min(x$year) else as.integer(format(r$p$start,"%Y"))
    end_year<-as.integer(format(r$p$end,"%Y"))
    years<-seq(start_year,end_year)
    a<-data.frame(Year=years,Events=as.integer(table(factor(x$year,levels=years))))
    ggplot(a,aes(Year,Events))+geom_col(fill="#267b83",width=.85)+
      labs(x="Calendar year (UTC)",y="Recorded events")+plot_theme
  })
  output$monthly <- renderPlot({
    x<-filtered();validate(need(nrow(x)>0,"No matching events."))
    a<-data.frame(Month=factor(month.abb,levels=month.abb),Events=as.integer(table(factor(x$month,levels=1:12))))
    ggplot(a,aes(Month,Events))+geom_col(fill="#3274B9",width=.75)+
      labs(x="Month of year (pooled across selected years)",y="Recorded event count")+plot_theme
  })
  output$summary <- renderTable({
    x<-filtered();r<-result()
    data.frame(Measure=c("Shallow events","Intermediate events","Deep events","Mean depth (km)",
      "Median magnitude","Nearest epicenter (km)","Oldest matching record","Most recent matching record",
      "Excluded invalid/duplicate records"),
      Value=c(as.character(as.integer(table(factor(x$depth_class,levels=classes)))),
      if(nrow(x))sprintf("%.1f",mean(x$depth))else "—",
      if(nrow(x))sprintf("%.2f",median(x$mag))else "—",
      if(nrow(x))sprintf("%.1f",min(x$distance_km))else "—",
      if(nrow(x))format(min(x$time),"%Y-%m-%d",tz="UTC")else "—",
      if(nrow(x))format(max(x$time),"%Y-%m-%d",tz="UTC")else "—",
      as.character(r$excluded)),stringsAsFactors=FALSE)
  },striped=TRUE,spacing="s",rownames=FALSE)
  output$interpret <- renderUI({
    x<-filtered();r<-result()
    if(!nrow(x)) return(p("No catalogue records meet the selected constraints. Consider a larger radius, broader dates or another magnitude threshold."))
    near<-x[which.min(x$distance_km),,drop=FALSE]
    tagList(p(sprintf("%s earthquakes meet the filters. The closest recorded epicenter is %.1f km from the site, and the largest matching magnitude is %.1f.",
                 format(nrow(x),big.mark=","),near$distance_km,max(x$mag))),
      p("Review the spatial distribution and event inventory to identify relevant historical events and obtain the associated USGS earthquake products. Use these as supporting evidence when planning a detailed, site-specific evaluation."))
  })
  display <- reactive({
    x<-filtered()
    data.frame(Time_UTC=format(x$time,"%Y-%m-%d %H:%M:%S",tz="UTC"),
       Place=x$place,Magnitude=x$mag,Type=x$magType,Depth_km=round(x$depth,2),
       Depth_class=x$depth_class,Distance_km=round(x$distance_km,2),
       Latitude=x$latitude,Longitude=x$longitude,Event_ID=x$id,
       USGS_URL=if(nrow(x)) paste0("https://earthquake.usgs.gov/earthquakes/eventpage/",x$id) else character(),
       stringsAsFactors=FALSE)
  })
  output$table <- renderDT(datatable(display(),rownames=FALSE,
      options=list(pageLength=10,scrollX=TRUE,autoWidth=TRUE)),server=TRUE)
  output$csv <- downloadHandler(
    filename=function(){p<-result()$p;sprintf("SeismoScope_%s_to_%s.csv",p$start,p$end)},
    content=function(file){
      x<-display();p<-result()$p
      # Add the exact query context to each record to support reproducibility.
      x$Site_Latitude<-rep(p$lat,nrow(x));x$Site_Longitude<-rep(p$lon,nrow(x))
      x$Radius_km<-rep(if(p$world)NA_real_ else p$radius,nrow(x))
      x$Selected_Start_UTC<-rep(as.character(p$start),nrow(x))
      x$Selected_End_UTC<-rep(as.character(p$end),nrow(x))
      x$Min_Magnitude<-rep(p$mag,nrow(x));x$Source<-rep(result()$source,nrow(x))
      x$Loaded_UTC<-rep(format(result()$accessed,"%Y-%m-%d %H:%M:%S",tz="UTC"),nrow(x))
      write.csv(x,file,row.names=FALSE,na="")
    })
}
shinyApp(ui,server)
