library(shiny)
library(leaflet)
library(shinyjs)

# ----------------------------
# CONFIG
# ----------------------------
geoserver_url <- "http://10.15.10.115:8080/geoserver"

# ----------------------------
# UI
# ----------------------------
ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$style(HTML("
      html, body, #map {
        height: 100%;
        margin: 0;
        padding: 0;
      }

      /* Header */
      #header {
        position: absolute;
        top: 15px;
        left: 50%;
        transform: translateX(-50%);
        z-index: 1000;
        display: flex;
        align-items: center;
        background-color: rgba(0, 98, 104, 0.95);
        padding: 8px 18px;
        border-radius: 8px;
        font-family: 'Franklin Gothic Book', sans-serif;
      }

      #header img {
        height: 50px;
        margin-right: 10px;
      }

      #header h1 {
        font-size: 2em;
        color: white;
        margin: 0;
      }

      /* Error banner */
      #error-banner {
        position: absolute;
        bottom: 25px;
        left: 50%;
        transform: translateX(-50%);
        z-index: 1000;
        background-color: rgba(255,255,255,0.95);
        padding: 12px 22px;
        border-radius: 8px;
        font-size: 1.2em;
        font-weight: bold;
        color: #b30000;
        display: none;
        box-shadow: 0 2px 8px rgba(0,0,0,0.25);
        white-space: nowrap;
      }
    ")),
    
    # ---- JS tile monitoring ----
    tags$script(HTML("
      Shiny.addCustomMessageHandler('monitorTiles', function(message) {

        var mapWidget = HTMLWidgets.find('#map');
        if (!mapWidget) return;
        var map = mapWidget.getMap();

        map.eachLayer(function(layer) {

          if (layer._url && layer._url.includes('geoserver')) {

            let tileLoaded = false;

            layer.on('tileload', function() {
              tileLoaded = true;
              Shiny.setInputValue('tile_success', Math.random());
            });

            layer.on('tileerror', function() {
              if (!tileLoaded) {
                Shiny.setInputValue('tile_error_detected', Math.random());
              }
            });

          }
        });
      });
    "))
  ),
  
  # Header
  div(id = "header",
      img(src = "logo.png", alt = "Logo"),
      h1("Map Explorer")
  ),
  
  # Fullscreen Map
  leafletOutput("map", height = "100vh"),
  
  # Error Banner
  div(id = "error-banner",
      "Error: the GeoTiff you're looking for does not seem to be available"
  )
)

# ----------------------------
# SERVER
# ----------------------------
server <- function(input, output, session) {
  
  # Reactive error state
  streamError <- reactiveVal(FALSE)
  
  # Initial map
  output$map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles("OpenStreetMap") %>%
      setView(lng = 0, lat = 0, zoom = 2)
  })
  
  # React to URL parameters
  observeEvent(session$clientData$url_search, {
    
    query <- parseQueryString(
      sub("^\\?", "", session$clientData$url_search)
    )
    
    workspace <- query$workspace
    layer <- query$layer
    
    # req(workspace, layer)
  
    full_layer_name <- paste0(workspace, ":", layer)
    
    # Hide previous error
    runjs("document.getElementById('error-banner').style.display = 'none';")
    
    # ----------------------------
    # 1️⃣ Check if layer exists
    # ----------------------------
    capabilities_url <- paste0(
      geoserver_url,
      "/ows?service=WMS&version=1.1.1&request=GetCapabilities"
    )
    
    cap <- tryCatch({
      xml2::read_xml(capabilities_url)
    }, error = function(e) NULL)
    
    if (is.null(cap)) {
      runjs("document.getElementById('error-banner').style.display = 'block';")
      return()
    }
    
    layer_nodes <- xml2::xml_find_all(cap, ".//Layer/Layer/Name")
    available_layers <- xml2::xml_text(layer_nodes)
    
    # if (!(full_layer_name %in% available_layers)) {
    #   
    #   # ❌ Layer does not exist
    #   runjs("document.getElementById('error-banner').style.display = 'block';")
    #   return()
    # }
    
    # ----------------------------
    # 2️⃣ Extract bounding box for zoom
    # ----------------------------
    target_node <- layer_nodes[which(xml2::xml_text(xml2::xml_find_all(layer_nodes, "Name")) == full_layer_name)]
    bbox_node <- xml2::xml_find_first(target_node, "BoundingBox[@CRS='EPSG:4326']")
    
    if (is.null(bbox_node)) {
      bbox_node <- xml2::xml_find_first(target_node, "LatLonBoundingBox")
    }
    
    if (!is.null(bbox_node)) {
      xmin <- as.numeric(xml2::xml_attr(bbox_node, "minx") %||% xml2::xml_attr(bbox_node, "minLon"))
      ymin <- as.numeric(xml2::xml_attr(bbox_node, "miny") %||% xml2::xml_attr(bbox_node, "minLat"))
      xmax <- as.numeric(xml2::xml_attr(bbox_node, "maxx") %||% xml2::xml_attr(bbox_node, "maxLon"))
      ymax <- as.numeric(xml2::xml_attr(bbox_node, "maxy") %||% xml2::xml_attr(bbox_node, "maxLat"))
    } else {
      # fallback: center at 0,0 with default zoom
      xmin <- -10; ymin <- -10; xmax <- 10; ymax <- 10
    }
    
    # ----------------------------
    # 3 Layer exists → stream it
    # ----------------------------
    twms_url <- paste0(geoserver_url, "/ows?")
    
    leafletProxy("map") %>%
      clearTiles() %>%
      addProviderTiles("OpenStreetMap") %>%
      addWMSTiles(
        baseUrl = twms_url,
        # layers = full_layer_name,
        layers = paste0(workspace, ":", layer),
        options = WMSTileOptions(
          format = "image/png",
          transparent = TRUE,
          version = "1.1.1",
          srs = "EPSG:3857"
        )
      )%>%
      fitBounds(lng1 = xmin, lat1 = ymin, lng2 = xmax, lat2 = ymax)
    

  }, ignoreInit = FALSE)
  
  # Show error if tiles fail
  observeEvent(input$tile_error_detected, {
    
    streamError(TRUE)
    runjs("document.getElementById('error-banner').style.display = 'block';")
  })
  
  # Hide error if tiles load successfully
  observeEvent(input$tile_success, {
    
    streamError(FALSE)
    runjs("document.getElementById('error-banner').style.display = 'none';")
  })
  
  # # TEST PURPOSES: generate url with parameters
  # shiny::observeEvent(TRUE, {
  # 
  #   shiny::updateQueryString("?workspace=MapUploader_test&layer=SPEEDMIND_WaterDist", mode = "push")
  # 
  # }, ignoreInit = FALSE, once = TRUE)
}

shinyApp(ui, server)