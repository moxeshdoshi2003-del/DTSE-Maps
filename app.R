# Check for and install required packages if they are not already installed
required_packages <- c("shiny", "leaflet", "readr", "DT", "geosphere")
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

# Load the required libraries
library(shiny)
library(leaflet)
library(readr)
library(DT)
library(geosphere)

# Define the UI for the Shiny app
ui <- navbarPage(
  "Place Plotter",
  
  # Tab 1: Main Application
  tabPanel("Map",
           sidebarLayout(
             sidebarPanel(
               h4("1. Upload CSV File"),
               fileInput("file1", "Choose CSV File",
                         multiple = FALSE,
                         accept = c("text/csv",
                                    "text/comma-separated-values,text/plain",
                                    ".csv")),
               
               hr(),
               
               h4("2. Select Variables"),
               # Dynamic UI for dropdowns will be rendered here
               uiOutput("variable_selectors"),
               
               hr(),
               
               h4("3. Measure Distance"),
               p("Click two points on the map to calculate the distance between them."),
               actionButton("reset_button", "Reset Points"),
               verbatimTextOutput("distance_output")
             ),
             
             mainPanel(
               h3("Interactive Map of Places"),
               p("Hover over the markers to see the place details."),
               leafletOutput("map_plot")
             )
           )
  ),
  
  # Tab 2: Data View
  tabPanel("Data",
           h3("Uploaded Data Preview"),
           p("This table shows the first 10 rows of your uploaded CSV file."),
           DT::dataTableOutput("table_view")
  )
)

# Define the server logic
server <- function(input, output, session) {
  
  # Reactive value to store the clicked points
  clicked_points <- reactiveVal(list())
  
  # Reactive expression to read and store the uploaded data
  uploaded_data <- reactive({
    req(input$file1)
    
    df <- tryCatch({
      read_csv(input$file1$datapath)
    }, error = function(e) {
      stop(safeError(e))
    })
    
    # Store column names for dynamic UI
    column_names <- names(df)
    
    # Check if a column named "latitude" or "lat" exists and set a default
    default_lat <- ""
    if ("latitude" %in% tolower(column_names)) {
      default_lat <- column_names[tolower(column_names) == "latitude"]
    } else if ("lat" %in% tolower(column_names)) {
      default_lat <- column_names[tolower(column_names) == "lat"]
    }
    
    # Check if a column named "longitude" or "lon" exists and set a default
    default_lon <- ""
    if ("longitude" %in% tolower(column_names)) {
      default_lon <- column_names[tolower(column_names) == "longitude"]
    } else if ("lon" %in% tolower(column_names)) {
      default_lon <- column_names[tolower(column_names) == "lon"]
    }
    
    # Check if a column named "place" or "name" exists and set a default
    default_place <- ""
    if ("place" %in% tolower(column_names)) {
      default_place <- column_names[tolower(column_names) == "place"]
    } else if ("name" %in% tolower(column_names)) {
      default_place <- column_names[tolower(column_names) == "name"]
    }
    
    list(data = df, columns = column_names, defaults = list(lat = default_lat, lon = default_lon, place = default_place))
  })
  
  # Render the dynamic dropdown selectors
  output$variable_selectors <- renderUI({
    data_list <- uploaded_data()
    column_names <- data_list$columns
    defaults <- data_list$defaults
    
    wellPanel(
      selectInput("place_col", "Place Column:",
                  choices = c("", column_names),
                  selected = defaults$place),
      
      selectInput("lat_col", "Latitude Column:",
                  choices = c("", column_names),
                  selected = defaults$lat),
      
      selectInput("lon_col", "Longitude Column:",
                  choices = c("", column_names),
                  selected = defaults$lon),
      
      selectInput("tooltip_cols", "Tooltip Variables:",
                  choices = column_names,
                  selected = defaults$place,
                  multiple = TRUE)
    )
  })
  
  # Observe clicks on the map
  observeEvent(input$map_plot_click, {
    click <- input$map_plot_click
    current_points <- isolate(clicked_points())
    
    # Reset if more than two points are already selected
    if (length(current_points) >= 2) {
      current_points <- list()
      output$distance_output <- renderText("")
    }
    
    # Add new click point
    current_points <- c(current_points, list(c(click$lng, click$lat)))
    clicked_points(current_points)
  })
  
  # Observe the reset button
  observeEvent(input$reset_button, {
    clicked_points(list())
    output$distance_output <- renderText("")
  })
  
  # Calculate distance when two points are selected
  observe({
    points_list <- clicked_points()
    if (length(points_list) == 2) {
      p1 <- points_list[[1]]
      p2 <- points_list[[2]]
      
      dist_meters <- distm(p1, p2, fun = distHaversine)
      dist_km <- round(dist_meters / 1000, 2)
      dist_miles <- round(dist_meters * 0.000621371, 2)
      
      output$distance_output <- renderText({
        paste0("Distance: ", dist_km, " km (", dist_miles, " miles)")
      })
    }
  })
  
  # Render the leaflet map
  output$map_plot <- renderLeaflet({
    data_list <- uploaded_data()
    df <- data_list$data
    
    req(input$lat_col, input$lon_col)
    
    # Ensure selected columns exist and are numeric for lat/lon
    if (!all(c(input$lat_col, input$lon_col) %in% names(df))) {
      return(NULL)
    }
    
    lat_col <- input$lat_col
    lon_col <- input$lon_col
    
    # Use a try-catch to handle potential non-numeric data in lat/lon columns
    tryCatch({
      df[[lat_col]] <- as.numeric(df[[lat_col]])
      df[[lon_col]] <- as.numeric(df[[lon_col]])
    }, error = function(e) {
      showNotification("Latitude and Longitude columns must contain numeric data.", type = "error")
      return(NULL)
    })
    
    # Remove rows with NA values in the selected columns
    df <- df[!is.na(df[[lat_col]]) & !is.na(df[[lon_col]]), ]
    
    if (nrow(df) == 0) {
      showNotification("No valid coordinate data found after filtering.", type = "warning")
      return(NULL)
    }
    
    # Create the tooltip content from selected columns
    tooltip_content <- sapply(1:nrow(df), function(i) {
      paste(
        sapply(input$tooltip_cols, function(col) {
          paste0("<strong>", col, ":</strong> ", df[i, col])
        }),
        collapse = "<br/>"
      )
    })
    
    # Get the points clicked by the user
    points_to_plot <- clicked_points()
    
    # Create the map and add markers with labels for hover tooltips
    leaflet_map <- leaflet(data = df) %>%
      addTiles() %>%
      addMarkers(
        ~df[[lon_col]],
        ~df[[lat_col]],
        label = lapply(tooltip_content, HTML)
      )
    
    # Add markers for the clicked points
    if (length(points_to_plot) > 0) {
      leaflet_map <- leaflet_map %>%
        addCircleMarkers(lng = sapply(points_to_plot, `[`, 1), 
                         lat = sapply(points_to_plot, `[`, 2), 
                         color = "red", 
                         radius = 8)
    }
    
    leaflet_map
  })
  
  # Render the data table view
  output$table_view <- DT::renderDataTable({
    data_list <- uploaded_data()
    df <- data_list$data
    
    # Display the first 10 rows
    DT::datatable(head(df, 10), 
                  options = list(
                    pageLength = 10, 
                    dom = 't', # Hide search and other controls
                    scrollX = TRUE
                  ))
  })
  
}

# Run the application
shinyApp(ui = ui, server = server)
