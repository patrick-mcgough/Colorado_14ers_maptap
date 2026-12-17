#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/


library(shiny)
library(leaflet)
library(sf)
library(tigris)
library(dplyr)
library(ggplot2)
library(plotly)

us_states <- states(cb = TRUE)
co <- us_states %>%
  filter(STUSPS == "CO")
co <- st_transform(co, 4326)


raw_arc_peaks <- httr::GET(url = "https://services2.arcgis.com/NaUfJymQDv9Piy8n/ArcGIS/rest/services/Colorado_Fourteeners/FeatureServer/0/query?where=1%3D1&outFields=*&f=geojson")

glimpse(raw_arc_peaks)

unpackin <- httr::content(raw_arc_peaks, as = "text", encoding = "UTF-8")

usable_points <- jsonlite::fromJSON(unpackin)

peaks <- usable_points$features$properties

fourteeners <- data.frame(
  name      = peaks$Mountain_Peak,
  lat       = peaks$Lat,
  lon       = peaks$Long)

random_peak <- function() {
  return(slice_sample(fourteeners, n = 1))}

distance_mi <- function(lon1, lat1, lon2, lat2) {
  guess <- st_as_sf(data.frame(long = lon1, lat = lat1),
                    coords = c("long", "lat"), crs = 4326)
  
  answer <- st_as_sf(data.frame(long = lon2, lat = lat2),
                     coords = c("long", "lat"), crs = 4326)
  
  return(round(as.numeric(st_distance(guess, answer)) / 1609, 1))}

ui <- fluidPage(
  titlePanel("Colorado 14ers MapTap"),
  sidebarLayout(
    sidebarPanel(
      h4(textOutput("prompt")),
      textOutput("score"),
      actionButton("next_btn", "Next peak")),
    mainPanel(
      leafletOutput("map", height = 550),
      plotlyOutput("chart"))))

server <- function(input, output) {
  
  maptap <- reactiveValues(
    peak = random_peak(),
    score = 0,
    mi = numeric(0))
  
  output$prompt <- renderText(paste("Find:", maptap$peak$name))
  output$score <- renderText(paste("distance off:", maptap$score, "mi"))
  
  output$map <- renderLeaflet(
    leaflet() %>%
      addProviderTiles("Esri.WorldImagery") %>%
      addPolygons(data = co, fill = FALSE, color = "red"))
  
  observeEvent(input$map_click, {
    click <- input$map_click
    peak <- maptap$peak
    
    mi <- distance_mi(click$lng, click$lat, peak$lon, peak$lat)
    
    maptap$score <- maptap$score + mi
    maptap$mi <- c(maptap$mi, mi)
    
    leafletProxy("map") %>%
      addCircleMarkers(lng = click$lng, lat = click$lat,
                       color = "yellow", group = "guess") %>%
      addCircleMarkers(lng = peak$lon, lat = peak$lat,
                       color = "yellow", group = "guess") %>%
      addPolylines(lng = c(click$lng, peak$lon),
                   lat = c(click$lat, peak$lat),
                   color = "yellow", group = "guess")})
  
  observeEvent(input$next_btn, {
    leafletProxy("map") %>% clearGroup("guess")
    maptap$peak <- random_peak()})
  
  output$chart <- renderPlotly(
    ggplotly(
      ggplot(data.frame(guess = seq_along(maptap$mi), mi = maptap$mi),
             aes(x = guess, y = mi)) +
        geom_col() +
        labs(title = paste("distance off:", maptap$score, "miles"),
             x = "Guess", y = "miles from peak")))}

shinyApp(ui, server)
