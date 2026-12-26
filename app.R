

# ============================================================
# SEISMOSCOPE
# Site-Specific Earthquake Intelligence Dashboard
# CIVE 596 - AI Applications in Civil Engineering
# Md. Mynul Hossain Chowdhury
# University of Louisiana at Lafayette
# ============================================================

library(shiny)
library(leaflet)
library(ggplot2)
library(DT) 

# ============================================================
# 1. LOAD AND VALIDATE USGS DATA
# ============================================================

eq <- readRDS("catalog.rds")

stopifnot(
  is.data.frame(eq),
  nrow(eq) > 0,
  all(eq$year == 2023),
  all(eq$mag >= 5),
  all(eq$depth >= 0),
  !anyDuplicated(eq$id)
)

eq$depth_class <- as.character(eq$depth_class)

classes <- c("Shallow", "Intermediate", "Deep")

depth_colors <- c(
  Shallow = "#E76F51",
  Intermediate = "#E9B44C",
  Deep = "#457BBD"
)

palette <- colorFactor(
  palette = unname(depth_colors),
  domain = classes,
  levels = classes
)

# ============================================================
# 2. GEOGRAPHIC DISTANCE CALCULATION
# ============================================================

haversine <- function(lat1, lon1, lat2, lon2) {

  rad <- pi / 180

  a <- sin((lat2 - lat1) * rad / 2)^2 +
    cos(lat1 * rad) *
    cos(lat2 * rad) *
    sin((lon2 - lon1) * rad / 2)^2

  a <- pmax(0, pmin(1, a))

  6371.0088 * 2 * asin(sqrt(a))
}

stopifnot(
  abs(haversine(0, 0, 0, 1) - 111.195) < 0.01,
  haversine(0, 0, 0, 0) == 0
)

# ============================================================
# 3. PROFESSIONAL DASHBOARD STYLING
# ============================================================

css <- "
body {
  background-color: #EFF3F8;
  font-family: Arial, sans-serif;
  color: #18344B;
}

.container-fluid {
  max-width: 1700px;
  padding: 22px;
}

.hero {
  background: linear-gradient(120deg, #10283F, #235A70);
  color: white;
  padding: 25px 30px;
  border-radius: 12px;
  margin-bottom: 20px;
}

.hero h1 {
  font-size: 36px;
  font-weight: 700;
  margin-top: 8px;
}

.eyebrow {
  font-size: 11px;
  letter-spacing: 2px;
  color: #B5D4E4;
  font-weight: bold;
}

.subtitle {
  font-size: 15px;
  color: #D4E5EF;
}

.well {
  background: white;
  border: 1px solid #DCE4ED;
  border-radius: 12px;
  box-shadow: none;
}

.panel-card {
  background: white;
  border: 1px solid #DCE4ED;
  border-radius: 12px;
  padding: 16px;
  margin-bottom: 18px;
}

.panel-card h4 {
  font-weight: 700;
  margin-top: 0;
}

.metric {
  background: white;
  padding: 16px;
  border-radius: 10px;
  border: 1px solid #DCE4ED;
  border-top: 4px solid #168B8C;
  margin-bottom: 18px;
  min-height: 120px;
}

.metric-label {
  font-size: 11px;
  font-weight: bold;
  letter-spacing: 0.5px;
  color: #64748B;
}

.metric-value {
  font-size: 30px;
  font-weight: bold;
  color: #173B55;
  margin-top: 7px;
}

.metric-note {
  font-size: 11px;
  color: #64748B;
  margin-top: 4px;
}

.section-title {
  font-size: 12px;
  letter-spacing: 1px;
  color: #28777D;
  font-weight: bold;
}

.btn-primary {
  background-color: #176B74;
  border-color: #176B74;
}

.btn {
  margin-bottom: 5px;
}

.leaflet-container {
  border-radius: 8px;
}

.small-note {
  font-size: 12px;
  color: #64748B;
  line-height: 1.6;
}

.footer {
  color: #64748B;
  font-size: 12px;
  padding: 15px 0;
}
"

# ============================================================
# 4. REUSABLE KPI COMPONENT
# ============================================================

metric_card <- function(label, id, note) {

  div(
    class = "metric",

    div(
      class = "metric-label",
      label
    ),

    div(
      class = "metric-value",
      textOutput(id, inline = TRUE)
    ),

    div(
      class = "metric-note",
      note
    )
  )
}

# ============================================================
# 5. USER INTERFACE
# ============================================================

ui <- fluidPage(

  tags$head(
    tags$title("SeismoScope | Earthquake Explorer"),
    tags$style(HTML(css))
  ),

  div(
    class = "hero",

    div(
      class = "eyebrow",
      "CIVE 596  /  CIVIL INFRASTRUCTURE ANALYTICS"
    ),

    h1("SeismoScope"),

    div(
      class = "subtitle",
      "Site-Specific Earthquake Intelligence Dashboard"
    ),

    br(),

    p(
      "USGS 2023 Catalogue | Worldwide | Magnitude 5.0+",
      style = "color: #FFFFFF;"
    )
  ),

  sidebarLayout(

    sidebarPanel(

      width = 3,

      div(
        class = "section-title",
        "01  SITE CONFIGURATION"
      ),

      br(),

      p(
        class = "small-note",
        "Enter coordinates or click anywhere on the map background."
      ),

      numericInput(
        "lat",
        "Latitude",
        value = 35.68,
        min = -90,
        max = 90,
        step = 0.0001
      ),

      numericInput(
        "lon",
        "Longitude",
        value = 139.69,
        min = -180,
        max = 180,
        step = 0.0001
      ),

      actionButton(
        "center",
        "Center Map on Site",
        class = "btn-primary",
        width = "100%"
      ),

      br(),

      actionButton(
        "tokyo",
        "Tokyo, Japan",
        width = "100%"
      ),

      actionButton(
        "lafayette",
        "Lafayette, Louisiana",
        width = "100%"
      ),

      actionButton(
        "turkey",
        "Kahramanmaras, Turkiye",
        width = "100%"
      ),

      hr(),

      div(
        class = "section-title",
        "02  EARTHQUAKE FILTERS"
      ),

      br(),

      sliderInput(
        "radius",
        "Search Radius (km)",
        min = 25,
        max = 5000,
        value = 600,
        step = 25
      ),

      sliderInput(
        "magnitude",
        "Minimum Magnitude",
        min = 5,
        max = max(8, ceiling(max(eq$mag))),
        value = 5,
        step = 0.1
      ),

      sliderInput(
        "months",
        "Month Range (UTC)",
        min = 1,
        max = 12,
        value = c(1, 12),
        step = 1,
        sep = ""
      ),

      textOutput("selected_months"),

      br(),

      checkboxGroupInput(
        "depth",
        "Focal Depth Classification",

        choices = c(
          "Shallow (0 to <70 km)" = "Shallow",
          "Intermediate (70 to <300 km)" = "Intermediate",
          "Deep (300 km and above)" = "Deep"
        ),

        selected = classes
      ),

      actionButton(
        "reset",
        "Reset Filters",
        width = "100%"
      ),

      hr(),

      div(
        class = "section-title",
        "03  EXPORT RESULTS"
      ),

      br(),

      downloadButton(
        "download_csv",
        "Download Filtered Data"
      ),

      hr(),

      p(
        class = "small-note",
        "All visualizations update automatically when a filter changes."
      )
    ),

    mainPanel(

      width = 9,

      fluidRow(

        column(
          3,
          metric_card(
            "RECORDED EVENTS",
            "total_count",
            "Matching all selected filters"
          )
        ),

        column(
          3,
          metric_card(
            "MAXIMUM MAGNITUDE",
            "largest",
            "Largest matching earthquake"
          )
        ),

        column(
          3,
          metric_card(
            "NEAREST EPICENTER",
            "nearest",
            "Distance from selected site"
          )
        ),

        column(
          3,
          metric_card(
            "SHALLOW EVENTS",
            "shallow_share",
            "Share of matching events"
          )
        )
      ),

      div(

        class = "panel-card",

        h4("Spatial Distribution of Recorded Earthquakes"),

        textOutput("site_description"),

        br(),

        leafletOutput(
          "map",
          height = "480px"
        ),

        br(),

        tags$div(
          style = "display:flex; gap:18px; align-items:center; flex-wrap:wrap;",

          strong("Magnitude marker size"),

          lapply(c(5, 6, 7, 8), function(m) {

            diameter <- 2 * (4 + (m - 5) * 3)

            tags$span(
              style = "display:inline-flex; align-items:center; gap:6px;",

              tags$span(
                style = sprintf(
                  paste0(
                    "display:inline-block;",
                    "width:%spx;height:%spx;",
                    "background:#64748B;",
                    "border-radius:50%%;"
                  ),
                  diameter,
                  diameter
                )
              ),

              paste("M", m)
            )
          })
        ),

        br(),

        p(
          class = "small-note",
          paste(
            "Marker size represents magnitude.",
            "Marker color represents focal depth.",
            "The teal circle represents the selected search radius."
          )
        )
      ),

      fluidRow(

        column(

          7,

          div(
            class = "panel-card",

            h4("Magnitude-Frequency Distribution"),

            plotOutput(
              "frequency",
              height = "280px"
            )
          )
        ),

        column(

          5,

          div(
            class = "panel-card",

            h4("Engineering Summary"),

            tableOutput("summary")
          )
        )
      ),

      div(

        class = "panel-card",

        h4("Monthly Distribution of Recorded Events"),

        plotOutput(
          "monthly",
          height = "240px"
        )
      ),

      div(

        class = "panel-card",

        h4("Earthquake Event Inventory"),

        p(
          class = "small-note",
          "Search, sort and inspect individual earthquake records."
        ),

        DTOutput("events")
      ),

      div(

        class = "panel-card",

        h4("Engineering Interpretation"),

        textOutput("interpretation"),

        hr(),

        strong("Scientific limitations"),

        p(
          class = "small-note",
          paste(
            "This application supports preliminary historical",
            "seismicity screening only.",
            "A single year of magnitude 5.0+ events cannot",
            "establish earthquake recurrence, seismic risk,",
            "ground acceleration or structural design requirements.",
            "A zero event count does not establish site safety."
          )
        )
      )
    )
  ),

  div(

    class = "footer",

    strong(
      "Developed by Md. Mynul Hossain Chowdhury"
    ),

    br(),

    "Graduate Research Assistant",

    br(),

    "Department of Civil and Environmental Engineering",

    br(),

    "University of Louisiana at Lafayette",

    br(),

    paste(
      "USGS 2023 Earthquake Catalogue |",
      format(nrow(eq), big.mark = ","),
      "validated records"
    ),

    br(),

    tags$a(
      href = "https://earthquake.usgs.gov/earthquakes/search/",
      target = "_blank",
      "Official USGS Earthquake Catalogue"
    )
  )
)

# ============================================================
# 6. SERVER
# ============================================================

server <- function(input, output, session) {

  # Validate selected geographic coordinates

  site <- reactive({

    req(input$lat, input$lon)

    validate(
      need(
        is.finite(input$lat) &&
        input$lat >= -90 &&
        input$lat <= 90,
        "Enter a valid latitude."
      ),

      need(
        is.finite(input$lon) &&
        input$lon >= -180 &&
        input$lon <= 180,
        "Enter a valid longitude."
      )
    )

    list(
      lat = input$lat,
      lon = input$lon
    )
  })

  # Calculate distances and apply all filters

  filtered <- reactive({

    s <- site()

    x <- eq

    x$distance_km <- haversine(
      s$lat,
      s$lon,
      x$latitude,
      x$longitude
    )

    keep <- x$distance_km <= input$radius &
      x$mag >= input$magnitude &
      x$month >= input$months[1] &
      x$month <= input$months[2] &
      x$depth_class %in% input$depth

    x <- x[keep, , drop = FALSE]

    x[order(x$distance_km), , drop = FALSE]
  })

  # Dynamic month labels

  output$selected_months <- renderText({

    paste(
      month.name[input$months[1]],
      "to",
      month.name[input$months[2]]
    )
  })

  # ==========================================================
  # 7. DYNAMIC PERFORMANCE INDICATORS
  # ==========================================================

  output$total_count <- renderText({

    format(
      nrow(filtered()),
      big.mark = ","
    )
  })

  output$largest <- renderText({

    x <- filtered()

    if (nrow(x) == 0) return("N/A")

    sprintf(
      "M %.1f",
      max(x$mag)
    )
  })

  output$nearest <- renderText({

    x <- filtered()

    if (nrow(x) == 0) return("N/A")

    sprintf(
      "%.1f km",
      min(x$distance_km)
    )
  })

  output$shallow_share <- renderText({

    x <- filtered()

    if (nrow(x) == 0) return("N/A")

    sprintf(
      "%.1f%%",
      100 * mean(x$depth_class == "Shallow")
    )
  })

  output$site_description <- renderText({

    s <- site()

    sprintf(
      "Selected site %.4f, %.4f | Search radius %s km | 2023",
      s$lat,
      s$lon,
      format(input$radius, big.mark = ",")
    )
  })

  # ==========================================================
  # 8. INTERACTIVE LEAFLET MAP
  # ==========================================================

  output$map <- renderLeaflet({

    leaflet(
      options = leafletOptions(
        worldCopyJump = TRUE,
        preferCanvas = TRUE
      )
    ) |>

      addProviderTiles(
        providers$OpenStreetMap,
        group = "Light Map"
      ) |>

      addProviderTiles(
        providers$OpenStreetMap,
        group = "Street Map"
      ) |>

      addLayersControl(
        baseGroups = c(
          "Light Map",
          "Street Map"
        ),
        options = layersControlOptions(
          collapsed = TRUE
        )
      ) |>

      addScaleBar(
        position = "bottomleft",
        options = scaleBarOptions(
          imperial = FALSE
        )
      ) |>

      addLegend(
        position = "bottomright",
        colors = unname(depth_colors),
        labels = c(
          "Shallow (0 to <70 km)",
          "Intermediate (70 to <300 km)",
          "Deep (300+ km)"
        ),
        title = "Focal Depth",
        opacity = 1
      ) |>

      setView(
        lng = 139.69,
        lat = 35.68,
        zoom = 5
      )
  })

  # Update the map when filters change

  observe({

    s <- site()

    x <- filtered()

    m <- leafletProxy("map") |>

      clearGroup("Earthquakes") |>

      clearGroup("SelectedSite") |>

      addCircles(
        lng = s$lon,
        lat = s$lat,
        radius = input$radius * 1000,
        color = "#168B8C",
        weight = 2,
        fillColor = "#168B8C",
        fillOpacity = 0.06,
        group = "SelectedSite",
        options = pathOptions(
          interactive = FALSE
        )
      ) |>

      addCircleMarkers(
        lng = s$lon,
        lat = s$lat,
        radius = 7,
        color = "white",
        weight = 2,
        fillColor = "#10283F",
        fillOpacity = 1,
        group = "SelectedSite",
        popup = "Selected Infrastructure Site"
      )

    if (nrow(x) > 0) {

      x$popup <- sprintf(

        paste0(
          "<b>%s</b><br>",
          "Magnitude: %.1f<br>",
          "Depth: %.1f km<br>",
          "Depth class: %s<br>",
          "Epicentral distance: %.1f km<br>",
          "Time (UTC): %s<br>",
          "<a href='https://earthquake.usgs.gov/",
          "earthquakes/eventpage/%s/executive' ",
          "target='_blank'>View official USGS record</a>"
        ),

        htmltools::htmlEscape(x$place),
        x$mag,
        x$depth,
        x$depth_class,
        x$distance_km,
        format(x$time, tz = "UTC"),
        utils::URLencode(x$id, reserved = TRUE)
      )

      m |>

        addCircleMarkers(
          data = x,
          lng = ~longitude,
          lat = ~latitude,
          radius = ~(4 + (mag - 5) * 3),
          color = "#FFFFFF",
          weight = 1,
          fillColor = ~palette(depth_class),
          fillOpacity = 0.85,
          popup = ~popup,
          group = "Earthquakes"
        )
    }
  })

  # Map click updates site coordinates

  observeEvent(input$map_click, {

    click <- input$map_click

    new_lon <- ((click$lng + 180) %% 360) - 180

    updateNumericInput(
      session,
      "lat",
      value = round(click$lat, 5)
    )

    updateNumericInput(
      session,
      "lon",
      value = round(new_lon, 5)
    )
  })

  # Center map on selected site

  center_map <- function(lat, lon) {

    zoom_level <- max(
      2,
      min(
        12,
        floor(log2(20000 / input$radius))
      )
    )

    leafletProxy("map") |>

      setView(
        lng = lon,
        lat = max(-85, min(85, lat)),
        zoom = zoom_level
      )
  }

  observeEvent(input$center, {

    s <- site()

    center_map(s$lat, s$lon)
  })

  # Preset infrastructure study locations

  set_site <- function(lat, lon) {

    updateNumericInput(
      session,
      "lat",
      value = lat
    )

    updateNumericInput(
      session,
      "lon",
      value = lon
    )

    center_map(lat, lon)
  }

  observeEvent(input$tokyo, {
    set_site(35.68, 139.69)
  })

  observeEvent(input$lafayette, {
    set_site(30.2241, -92.0198)
  })

  observeEvent(input$turkey, {
    set_site(37.5753, 36.9228)
  })

  # Reset filtering without changing the selected site

  observeEvent(input$reset, {

    updateSliderInput(
      session,
      "radius",
      value = 600
    )

    updateSliderInput(
      session,
      "magnitude",
      value = 5
    )

    updateSliderInput(
      session,
      "months",
      value = c(1, 12)
    )

    updateCheckboxGroupInput(
      session,
      "depth",
      selected = classes
    )
  })

  # ==========================================================
  # 9. MAGNITUDE-FREQUENCY DISTRIBUTION
  # ==========================================================

  output$frequency <- renderPlot({

    x <- filtered()

    validate(
      need(
        nrow(x) > 0,
        "No matching earthquakes. Adjust the filters."
      )
    )

    ggplot(
      x,
      aes(
        x = mag,
        fill = depth_class
      )
    ) +

      geom_histogram(
        binwidth = 0.5,
        boundary = 5,
        closed = "left",
        color = "white",
        linewidth = 0.5
      ) +

      scale_fill_manual(
        values = depth_colors,
        breaks = classes
      ) +

      scale_x_continuous(
        breaks = seq(5, 9, 0.5)
      ) +

      labs(
        x = "Earthquake Magnitude",
        y = "Recorded Events",
        fill = "Depth Class"
      ) +

      theme_minimal(
        base_size = 12
      ) +

      theme(
        legend.position = "bottom",
        panel.grid.minor = element_blank(),
        axis.title = element_text(
          face = "bold"
        )
      )
  })

  # ==========================================================
  # 10. MONTHLY EARTHQUAKE DISTRIBUTION
  # ==========================================================

  output$monthly <- renderPlot({

    x <- filtered()

    monthly_counts <- data.frame(

      Month = factor(
        month.abb,
        levels = month.abb
      ),

      Count = tabulate(
        x$month,
        nbins = 12
      )
    )

    ggplot(
      monthly_counts,
      aes(
        x = Month,
        y = Count
      )
    ) +

      geom_col(
        fill = "#287D85",
        width = 0.65
      ) +

      geom_text(
        aes(label = Count),
        vjust = -0.4,
        size = 3.5
      ) +

      scale_y_continuous(
        expand = expansion(
          mult = c(0, 0.15)
        )
      ) +

      labs(
        x = "Month of 2023",
        y = "Recorded Events"
      ) +

      theme_minimal(
        base_size = 12
      ) +

      theme(
        panel.grid.minor = element_blank(),
        axis.title = element_text(
          face = "bold"
        )
      )
  })

  # ==========================================================
  # 11. ENGINEERING SUMMARY
  # ==========================================================

  output$summary <- renderTable({

    x <- filtered()

    n <- nrow(x)

    data.frame(

      Indicator = c(
        "Total earthquakes",
        "Shallow events",
        "Intermediate events",
        "Deep events",
        "Mean focal depth",
        "Median magnitude",
        "Mean epicentral distance"
      ),

      Value = c(

        n,

        sum(x$depth_class == "Shallow"),

        sum(x$depth_class == "Intermediate"),

        sum(x$depth_class == "Deep"),

        if (n > 0)
          sprintf("%.1f km", mean(x$depth))
        else "N/A",

        if (n > 0)
          sprintf("%.2f", median(x$mag))
        else "N/A",

        if (n > 0)
          sprintf("%.1f km", mean(x$distance_km))
        else "N/A"
      )
    )

  }, striped = TRUE, bordered = FALSE, spacing = "s")

  # ==========================================================
  # 12. EVENT INVENTORY
  # ==========================================================

  display_data <- reactive({

    x <- filtered()

    data.frame(

      Event_ID = x$id,

      Date_UTC = format(
        x$time,
        "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      ),

      Location = x$place,

      Magnitude = round(
        x$mag,
        2
      ),

      Magnitude_Type = x$magType,

      Depth_km = round(
        x$depth,
        2
      ),

      Depth_Class = x$depth_class,

      Distance_km = round(
        x$distance_km,
        2
      ),

      Latitude = x$latitude,

      Longitude = x$longitude
    )
  })

  output$events <- renderDT({

    datatable(
      display_data(),
      rownames = FALSE,
      escape = TRUE,

      options = list(
        pageLength = 8,
        scrollX = TRUE,
        autoWidth = TRUE
      )
    )
  })

  # ==========================================================
  # 13. DOWNLOAD FILTERED RECORDS
  # ==========================================================

  output$download_csv <- downloadHandler(

    filename = function() {

      paste0(
        "SeismoScope_2023_",
        Sys.Date(),
        ".csv"
      )
    },

    content = function(file) {

      write.csv(
        display_data(),
        file,
        row.names = FALSE
      )
    }
  )

  # ==========================================================
  # 14. DYNAMIC ENGINEERING INTERPRETATION
  # ==========================================================

  output$interpretation <- renderText({

    x <- filtered()

    n <- nrow(x)

    if (n == 0) {

      return(
        paste(
          "No earthquakes match the selected criteria.",
          "This does not imply that the site is free",
          "from seismic hazard."
        )
      )
    }

    sprintf(
      paste(
        "The selected search area contains %d recorded",
        "earthquakes meeting the specified criteria.",
        "The largest matching magnitude is %.1f,",
        "while the nearest epicenter is %.1f km",
        "from the selected site.",
        "Approximately %.1f%% of matching events",
        "are classified as shallow earthquakes.",
        "These observations provide historical seismicity",
        "context for preliminary infrastructure planning",
        "and further site-specific investigation."
      ),
      n,
      max(x$mag),
      min(x$distance_km),
      100 * mean(x$depth_class == "Shallow")
    )
  })
}

# ============================================================
# 15. LAUNCH APPLICATION
# ============================================================

shinyApp(ui = ui, server = server)

shinyApp(ui = ui, server = server)
