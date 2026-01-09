library(shiny)
library(bslib)
library(mapgl)
library(h3o)
library(sf)
library(data.table)
library(dplyr)
library(viridisLite)

# --- Data Loading ---
# Define the URL for the USGS Wind Turbine Database (CSV format)
data_url <- "uswtdb_V8_2_20251210.csv"

# Load data efficiently using data.table
# We only need coordinates, year, capacity, and state for this app
cols_to_keep <- c("t_cap", "p_year", "xlong", "ylat", "t_state")

message("Downloading and loading data from USGS...")
# fread is robust and handles the URL directly
dt <- fread(data_url, select = cols_to_keep)

# Clean data: Remove rows with missing coordinates or invalid year/capacity
dt <- dt[!is.na(xlong) & !is.na(ylat) & !is.na(p_year) & !is.na(t_cap)]
dt <- dt[t_cap > 0 & p_year > 1980] # Basic filtering for valid data

# Convert to SF object once (points)
# We use EPSG:4326 (WGS84) as required by H3 and mapgl
turbines_sf <- st_as_sf(dt, coords = c("xlong", "ylat"), crs = 4326)

# --- UI Definition ---
ui <- page_sidebar(
  theme = bs_theme(bootswatch = "darkly"),
  title = "US Wind Turbine 3D Hexagon Map",
  
  sidebar = sidebar(
    title = "Controls",
    
    sliderInput("year_range", "Year Built:",
                min = min(dt$p_year), 
                max = max(dt$p_year),
                value = c(2000, max(dt$p_year)),
                sep = ""),
    
    sliderInput("h3_res", "H3 Resolution:",
                min = 3, max = 6, value = 4, step = 1,
                helpText("Higher resolution = smaller hexagons (slower render)")),
    
    selectInput("metric", "Color & Height Metric:",
                choices = c("Turbine Count" = "count", 
                            "Total Capacity (MW)" = "capacity")),
    
    hr(),
    p(class = "text-muted", "Data Source: USGS Wind Turbine Database"),
    a(href = "https://energy.usgs.gov/uswtdb/", "Visit USWTDB", target = "_blank")
  ),
  
  # mapgl output fills the remaining space
  maplibreOutput("map", height = "100%")
)

# --- Server Logic ---
server <- function(input, output, session) {
  
  # Reactive: Filter data based on year slider
  filtered_data <- reactive({
    req(input$year_range)
    turbines_sf |>
      filter(p_year >= input$year_range[1],
             p_year <= input$year_range[2])
  })
  
  # Reactive: Aggregate Points to H3 Hexagons
  hex_data <- reactive({
    req(filtered_data(), input$h3_res)
    
    data <- filtered_data()
    res <- input$h3_res
    
    # 1. Get H3 index for each point
    # h3o::h3_from_points takes an sfc column and resolution
    # It creates a vector of H3 indices
    data$h3_index <- h3_from_points(data$geometry, resolution = res)
    
    # 2. Group by H3 index and summarize
    # We convert to data.frame for fast grouping, then back to sf later
    agg <- data |>
      st_drop_geometry() |>
      group_by(h3_index) |>
      summarise(
        count = n(),
        capacity = sum(t_cap, na.rm = TRUE) / 1000, # Convert kW to MW
        .groups = "drop"
      )
    
    # 3. Convert H3 indices back to Polygon geometries
    # h3o provides st_as_sfc method for h3 index vectors
    # We ensure the CRS is 4326
    geoms <- st_as_sfc(agg$h3_index)
    st_crs(geoms) <- 4326
    
    agg$h3_index <- as.character(agg$h3_index)
    
    # 4. Create final sf object
    st_sf(agg, geometry = geoms)
  })
  
  # Render Map
  output$map <- renderMaplibre({
    # Initialize the map. We use a dark style to make colors pop.
    maplibre(
      style = carto_style("dark-matter"),
      center = c(-98.5795, 39.8283), # Center of US
      zoom = 3,
      pitch = 45, # Tilted view for 3D effect
      bearing = 0
    ) 
  })
  
  # Update Map Layers when data changes
  observe({
    req(hex_data())
    
    hexes <- hex_data()
    metric <- input$metric
    
    # Define scaling factors based on metric
    # These heuristics help the visual scaling look good
    if (metric == "count") {
      max_val <- max(hexes$count)
      height_prop <- "count"
      fill_color_expr <- interpolate(
        column = "count",
        values = c(0, max_val * 0.2, max_val * 0.5, max_val),
        stops = c("#440154", "#21908d", "#fde725", "#ffffff")
      )
      height_scale <- 5000 # Multiplier for extrusion height
    } else {
      max_val <- max(hexes$capacity)
      height_prop <- "capacity"
      fill_color_expr <- interpolate(
        column = "capacity",
        values = c(0, max_val * 0.2, max_val * 0.5, max_val),
        stops = c("#000004", "#6a00a8", "#dd513a", "#fcffa4")
      )
      height_scale <- 100 # Multiplier for extrusion height (MW is usually smaller number than count * factor)
    }
    
    # Ensure reasonable extrusion heights
    # We normalize visually: value / max * arbitrary_max_height
    # Mapgl supports expressions, but simple multiplication often works best for quick Shiny apps
    # To make it dynamic, we can modify the height property in the layer definition
    
    maplibre_proxy("map") |>
      clear_layer("hex-layer") |>
      add_fill_extrusion_layer(
        id = "hex-layer",
        source = hexes,
        fill_extrusion_color = fill_color_expr,
        fill_extrusion_height = list(
          "*", 
          list("get", height_prop), 
          max(100, 100000 / max_val) # Dynamic scaling factor based on data range
        ),
        fill_extrusion_opacity = 0.9,
        popup = paste0(
          "<b>H3 Index:</b> ", hexes$h3_index, "<br>",
          "<b>Turbines:</b> ", hexes$count, "<br>",
          "<b>Capacity:</b> ", round(hexes$capacity, 1), " MW"
        )
      ) |>
      fit_bounds(hexes) # Zoom to data extent
  })
}

shinyApp(ui, server)