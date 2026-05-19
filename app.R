library(shiny)
library(shinydashboard)
library(httr)
library(readxl)
library(janitor)
library(dplyr)
library(leaflet)
library(sf)
library(geodata)
library(DT)
library(stringi)

cargar_estado_pdc <- function() {
  
  url_excel <- paste0(
    "https://ceplangobpe.sharepoint.com/:x:/s/DNCP1/",
    "IQDrLaqIk2rVQYlmZD2IhgEZAW68TTDw97H7hZ3WlONlG4Q",
    "?download=1"
  )
  
  temp <- tempfile(fileext = ".xlsx")
  respuesta <- GET(url_excel, write_disk(temp, overwrite = TRUE))
  
  if (status_code(respuesta) != 200) {
    stop("No se pudo descargar el Excel desde SharePoint")
  }
  
  read_excel(temp, sheet = "ESTADO_PDC") %>%
    clean_names() %>%
    mutate(
      nombre_departamento = toupper(nombre_departamento),
      nombre_departamento = stri_trans_general(nombre_departamento, "Latin-ASCII"),
      fase_pdc = trimws(fase_pdc),
      periodo_pdc = trimws(as.character(periodo_pdc))
    )
}

datos_pdc <- cargar_estado_pdc()

datos_regional <- datos_pdc %>%
  filter(nivel_gobierno == "2. Gobierno Regional") %>%
  transmute(
    Departamento = nombre_departamento,
    Periodo = periodo_pdc,
    Fase = fase_pdc
  )

mapa_dptos <- geodata::gadm(
  country = "PER",
  level = 1,
  path = tempdir()
) %>%
  st_as_sf() %>%
  mutate(
    Departamento = toupper(NAME_1),
    Departamento = case_when(
      Departamento == "LIMA PROVINCE" ~ "LIMA",
      TRUE ~ Departamento
    ),
    Departamento = stri_trans_general(Departamento, "Latin-ASCII")
  )

ui <- dashboardPage(
  
  dashboardHeader(title = "Monitoreo PDC"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard regional", tabName = "regional", icon = icon("map"))
    ),
    
    checkboxGroupInput(
      "fase",
      "Fase PDC",
      choices = c(
        "Seleccionar todo",
        sort(unique(na.omit(datos_regional$Fase)))
      ),
      selected = c(
        "Seleccionar todo",
        sort(unique(na.omit(datos_regional$Fase)))
      )
    )
  ),
  
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "regional",
        
        fluidRow(
          valueBoxOutput("kpi_total", width = 4),
          valueBoxOutput("kpi_culminado", width = 4),
          valueBoxOutput("kpi_no_culminado", width = 4)
        ),
        
        fluidRow(
          box(
            title = "Mapa regional según fase del PDC",
            width = 8,
            status = "danger",
            solidHeader = TRUE,
            leafletOutput("mapa_regional", height = 620)
          ),
          
          box(
            title = "Estado de PDCR",
            width = 4,
            status = "danger",
            solidHeader = TRUE,
            DTOutput("tabla_regional")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  fases_reales <- sort(unique(na.omit(datos_regional$Fase)))
  
  observeEvent(input$fase, {
    
    if ("Seleccionar todo" %in% input$fase &&
        length(setdiff(fases_reales, input$fase)) > 0) {
      updateCheckboxGroupInput(
        session,
        "fase",
        selected = c("Seleccionar todo", fases_reales)
      )
    }
    
    if (!"Seleccionar todo" %in% input$fase &&
        all(fases_reales %in% input$fase)) {
      updateCheckboxGroupInput(
        session,
        "fase",
        selected = character(0)
      )
    }
    
  }, ignoreInit = TRUE)
  
  datos_filtrados <- reactive({
    fases_sel <- setdiff(input$fase, "Seleccionar todo")
    
    datos_regional %>%
      filter(Fase %in% fases_sel)
  })
  
  resumen_regional <- reactive({
    datos_filtrados() %>%
      distinct(Departamento, Periodo, Fase)
  })
  
  mapa_final <- reactive({
    mapa_dptos %>%
      left_join(
        resumen_regional(),
        by = "Departamento"
      )
  })
  
  output$kpi_total <- renderValueBox({
    valueBox(
      nrow(datos_regional),
      "Gobiernos regionales",
      icon = icon("landmark"),
      color = "red"
    )
  })
  
  output$kpi_culminado <- renderValueBox({
    valueBox(
      sum(datos_regional$Fase == "CULMINADO", na.rm = TRUE),
      "PDC culminados",
      icon = icon("check-circle"),
      color = "green"
    )
  })
  
  output$kpi_no_culminado <- renderValueBox({
    valueBox(
      sum(datos_regional$Fase != "CULMINADO", na.rm = TRUE),
      "PDC no culminados",
      icon = icon("clock"),
      color = "yellow"
    )
  })
  
  output$mapa_regional <- renderLeaflet({
    
    pal <- colorFactor(
      palette = c(
        "#92D050",
        "#0070C0",
        "#FFC000",
        "#ED7D31",
        "#C00000",
        "#7030A0"
      ),
      domain = datos_regional$Fase,
      na.color = "#eeeeee"
    )
    
    leaflet(mapa_final()) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal(Fase),
        color = "#777777",
        weight = 0.7,
        fillOpacity = 0.85,
        popup = ~paste0(
          "<b>Departamento:</b> ", Departamento, "<br>",
          "<b>Periodo:</b> ", Periodo, "<br>",
          "<b>Fase:</b> ", Fase
        )
      ) %>%
      
      addLabelOnlyMarkers(
        lng = ~st_coordinates(st_point_on_surface(geometry))[,1],
        lat = ~st_coordinates(st_point_on_surface(geometry))[,2],
        label = ~Departamento,
        labelOptions = labelOptions(
          noHide = TRUE,
          direction = "center",
          textsize = "7px",
          textOnly = TRUE,
          style = list(
            "font-weight" = "500",
            "color" = "rgba(40,40,40,0.65)",
            "text-shadow" = "none",
            "background" = "transparent",
            "border" = "none",
            "box-shadow" = "none"
          )
        )
      ) %>%
      
      addLegend(
        position = "bottomright",
        pal = pal,
        values = datos_regional$Fase,
        title = "Fase",
        opacity = 1
      )
  })
  
  output$tabla_regional <- renderDT({
    
    resumen_regional() %>%
      arrange(Departamento) %>%
      datatable(
        colnames = c("Dpto", "Periodo", "Fase"),
        rownames = FALSE,
        options = list(
          pageLength = 25,
          searching = FALSE,
          lengthChange = FALSE,
          paging = FALSE,
          info = FALSE,
          scrollY = "560px",
          scrollCollapse = TRUE,
          scrollX = FALSE,
          dom = "t",
          columnDefs = list(
            list(width = "35%", targets = 0),
            list(width = "30%", targets = 1),
            list(width = "35%", targets = 2)
          )
        )
      )
  })
}

shinyApp(ui, server)