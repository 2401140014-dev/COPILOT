
# ============================================================
# TABLERO SHINY | POBLACIÓN DE HIDALGO
# ============================================================

# 1. PAQUETES -------------------------------------------------

paquetes <- c("shiny", "leaflet", "sf", "readxl", "ggplot2", "DT")

faltantes <- setdiff(paquetes, rownames(installed.packages()))

if (length(faltantes) > 0) {
  install.packages(faltantes, repos = "https://cloud.r-project.org")
}

library(shiny)
library(leaflet)
library(sf)
library(readxl)
library(ggplot2)
library(DT)


# 2. ARCHIVOS Y DATOS -----------------------------------------

buscar_archivo <- function(nombre) {
  rutas <- c(nombre, file.path("..", nombre))
  encontradas <- rutas[file.exists(rutas)]
  
  if (length(encontradas) == 0) {
    stop(
      paste("Sube", nombre, "a la carpeta donde guardaste app.R."),
      call. = FALSE
    )
  }
  
  encontradas[1]
}

datos <- as.data.frame(
  read_excel(buscar_archivo("Poblacion_Hidalgo.xlsx"), sheet = "Municipios")
)

mapa <- st_read(buscar_archivo("hidalgo.geojson"), quiet = TRUE)

datos$Clave <- as.character(datos$Clave)
mapa$Clave <- as.character(mapa$Clave)

stopifnot(
  nrow(datos) == 84,
  nrow(mapa) == 84,
  !anyDuplicated(datos$Clave),
  !anyDuplicated(mapa$Clave),
  setequal(datos$Clave, mapa$Clave),
  all(datos$Total == datos$Mujeres + datos$Hombres),
  all(datos$Total > 0)
)

datos <- datos[order(datos$Municipio), ]
fila <- match(mapa$Clave, datos$Clave)

mapa$Municipio <- datos$Municipio[fila]
mapa$Mujeres <- datos$Mujeres[fila]
mapa$Hombres <- datos$Hombres[fila]
mapa$Total <- datos$Total[fila]

rosa <- "#C43276"
azul <- "#216AA5"
tinta <- "#26354A"
colores <- c(Mujeres = rosa, Hombres = azul)

numero <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

porcentaje <- function(x, total) {
  sprintf("%.1f%%", 100 * x / total)
}


# 3. COLORES Y FICHAS DEL MAPA --------------------------------

brecha <- 100 * (mapa$Mujeres - mapa$Hombres) / mapa$Total

leyenda <- c(
  "Más hombres · 5 puntos o más",
  "Más hombres · menos de 5 puntos",
  "Igual cantidad",
  "Más mujeres · menos de 5 puntos",
  "Más mujeres · 5 puntos o más"
)

tonos <- c(azul, "#91BDDF", "#DCDDE3", "#EDADCB", rosa)

mapa$Color <- tonos[ifelse(
  brecha <= -5, 1,
  ifelse(brecha < 0, 2,
         ifelse(brecha == 0, 3, ifelse(brecha < 5, 4, 5)))
)]

fichas <- sprintf(
  paste0(
    "<div style='min-width:175px;line-height:1.8'>",
    "<strong style='font-size:16px'>%s</strong><br>",
    "<span style='color:#A52561'>♀ Mujeres</span> <b>%s</b> (%s)<br>",
    "<span style='color:#195885'>♂ Hombres</span> <b>%s</b> (%s)<br>",
    "<b>Total: %s habitantes</b></div>"
  ),
  htmltools::htmlEscape(mapa$Municipio),
  numero(mapa$Mujeres), porcentaje(mapa$Mujeres, mapa$Total),
  numero(mapa$Hombres), porcentaje(mapa$Hombres, mapa$Total),
  numero(mapa$Total)
)

limites <- st_bbox(mapa)


# 4. DISEÑO VISUAL --------------------------------------------

estilos <- "
  body {
    margin: 0;
    background: #f4f6fa;
    color: #26354a;
    font-family: 'Segoe UI', Arial, sans-serif;
  }
  .tablero { max-width: 1280px; margin: 22px auto 40px; }
  .cabecera {
    padding: 26px 30px;
    background: #203248;
    color: white;
    border-radius: 16px;
    border-bottom: 5px solid transparent;
    background-image:
      linear-gradient(#203248, #203248),
      linear-gradient(90deg, #c43276, #edbad2, #92bedc, #216aa5);
    background-origin: border-box;
    background-clip: padding-box, border-box;
  }
  .cabecera h1 { font-size: 32px; font-weight: 700; margin: 0 0 5px; }
  .cabecera p { margin: 0; color: #e0e8f1; }
  .filtros {
    display: flex; flex-wrap: wrap; align-items: flex-end;
    gap: 12px; margin: 18px 0;
  }
  .filtros .form-group, .filtros .selectize-control { margin-bottom: 0; }
  .filtros .btn { border-radius: 8px; color: #26354a; }
  .zona { margin: 0 0 12px; font-size: 22px; font-weight: 700; }
  .tarjetas {
    display: grid; grid-template-columns: repeat(3,minmax(0,1fr));
    gap: 14px; margin-bottom: 16px;
  }
  .tarjeta, .panel-blanco {
    background: white; border: 1px solid #e1e6ed;
    border-radius: 14px; box-shadow: 0 3px 12px #26354a09;
  }
  .tarjeta { padding: 17px 20px; border-top: 4px solid var(--tono); }
  .etiqueta { color: var(--tono); font-size: 16px; font-weight: 700; }
  .etiqueta i { margin-right: 7px; }
  .valor { font-size: clamp(24px,3vw,38px); font-weight: 700; line-height: 1.3; }
  .nota, .panel-blanco p { color: #58677a; }
  .panel-blanco { padding: 18px; margin-bottom: 16px; min-width: 0; }
  .panel-blanco h3 { font-size: 19px; font-weight: 700; margin: 0 0 6px; }
  .fila-mapa {
    display: grid; grid-template-columns: minmax(0,1.6fr) minmax(0,1fr);
    gap: 16px;
  }
  .leaflet-container { background: #f1f4f8; border-radius: 10px; }
  @media(max-width: 820px) {
    .fila-mapa { grid-template-columns: 1fr; gap: 0; }
    .tarjetas { gap: 6px; }
    .tarjeta { padding: 10px; }
    .etiqueta { font-size: 13px; }
    .nota { font-size: 12px; }
  }
"

tarjeta <- function(titulo, icono, color, valor, detalle) {
  div(
    class = "tarjeta",
    style = paste0("--tono:", color),
    div(class = "etiqueta", icon(icono), titulo),
    div(class = "valor", numero(valor)),
    div(class = "nota", detalle)
  )
}

tema_grafica <- theme_minimal(base_size = 13) +
  theme(
    text = element_text(colour = tinta),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.title.y = element_blank(),
    legend.title = element_blank(),
    legend.position = "bottom",
    plot.margin = margin(10, 18, 8, 8)
  )


# 5. PANTALLA DEL TABLERO -------------------------------------

ui <- fluidPage(
  tags$head(tags$style(HTML(estilos))),
  
  div(
    class = "tablero",
    
    div(
      class = "cabecera",
      h1("Población de Hidalgo"),
      p("Mujeres y hombres en los 84 municipios · Datos ficticios para clase")
    ),
    
    div(
      class = "filtros",
      selectInput(
        "clave", "Selecciona un municipio",
        choices = c(
          "Todo Hidalgo" = "todos",
          setNames(datos$Clave, datos$Municipio)
        ),
        width = "300px"
      ),
      actionButton("inicio", "Ver todo Hidalgo", icon = icon("map"))
    ),
    
    div(class = "zona", textOutput("zona", inline = TRUE)),
    uiOutput("tarjetas"),
    
    div(
      class = "fila-mapa",
      
      div(
        class = "panel-blanco",
        h3("Mapa municipal"),
        p("Haz clic en un municipio para ver ambas cantidades."),
        leafletOutput("municipios", height = "420px")
      ),
      
      div(
        class = "panel-blanco",
        h3("Composición de la población"),
        p("Porcentaje de mujeres y hombres en la zona seleccionada."),
        plotOutput("dona", height = "340px")
      )
    ),
    
    div(
      class = "panel-blanco",
      h3(textOutput("titulo_barras", inline = TRUE)),
      plotOutput("barras", height = "325px")
    ),
    
    div(
      class = "panel-blanco",
      h3("Detalle por municipio"),
      p("Busca por nombre o selecciona una columna para ordenar los datos."),
      DTOutput("tabla")
    )
  )
)


# 6. INTERACTIVIDAD -------------------------------------------

server <- function(input, output, session) {
  
  seleccion <- reactive({
    req(input$clave)
    
    if (input$clave == "todos") {
      datos
    } else {
      datos[datos$Clave == input$clave, , drop = FALSE]
    }
  })
  
  zona <- reactive({
    d <- seleccion()
    if (input$clave == "todos") "Todo Hidalgo" else d$Municipio[1]
  })
  
  resumen <- reactive({
    d <- seleccion()
    
    data.frame(
      Grupo = factor(c("Mujeres", "Hombres"), levels = c("Mujeres", "Hombres")),
      Personas = c(sum(d$Mujeres), sum(d$Hombres))
    )
  })
  
  output$zona <- renderText(zona())
  
  # TARJETAS
  output$tarjetas <- renderUI({
    r <- resumen()
    m <- r$Personas[1]
    h <- r$Personas[2]
    total <- m + h
    
    div(
      class = "tarjetas",
      tarjeta("Mujeres", "female", rosa, m,
              paste(porcentaje(m, total), "de la población")),
      tarjeta("Hombres", "male", azul, h,
              paste(porcentaje(h, total), "de la población")),
      tarjeta("Población total", "users", tinta, total, zona())
    )
  })
  
  # MAPA
  output$municipios <- renderLeaflet({
    leaflet(mapa) |>
      addPolygons(
        layerId = ~Clave,
        fillColor = ~Color,
        fillOpacity = 0.9,
        color = "white",
        weight = 1,
        label = ~Municipio,
        popup = fichas,
        highlightOptions = highlightOptions(
          color = tinta, weight = 3, bringToFront = TRUE
        )
      ) |>
      addLegend(
        position = "bottomleft",
        colors = tonos,
        labels = leyenda,
        title = "Diferencia porcentual",
        opacity = 1
      ) |>
      fitBounds(limites[[1]], limites[[2]], limites[[3]], limites[[4]])
  })
  
  observeEvent(input$municipios_shape_click, {
    clave <- input$municipios_shape_click$id
    req(clave)
    updateSelectInput(session, "clave", selected = clave)
  })
  
  observeEvent(input$inicio, {
    updateSelectInput(session, "clave", selected = "todos")
  })
  
  observeEvent(input$clave, {
    vista <- leafletProxy("municipios") |>
      clearGroup("seleccion") |>
      clearPopups()
    
    if (input$clave == "todos") {
      vista |>
        fitBounds(limites[[1]], limites[[2]], limites[[3]], limites[[4]])
    } else {
      i <- match(input$clave, mapa$Clave)
      municipio <- mapa[i, ]
      b <- st_bbox(municipio)
      
      vista |>
        addPolygons(
          data = municipio,
          group = "seleccion",
          fill = FALSE,
          color = tinta,
          weight = 3,
          options = pathOptions(interactive = FALSE)
        ) |>
        fitBounds(b[[1]], b[[2]], b[[3]], b[[4]]) |>
        addPopups(
          lng = (b[[1]] + b[[3]]) / 2,
          lat = (b[[2]] + b[[4]]) / 2,
          popup = fichas[i]
        )
    }
  }, ignoreInit = TRUE)
  
  # GRÁFICA DE DONA
  output$dona <- renderPlot({
    r <- resumen()
    total <- sum(r$Personas)
    
    par(mar = c(2, 1, 1, 1), bg = "white")
    
    pie(
      r$Personas,
      labels = NULL,
      col = c(rosa, azul),
      border = "white",
      radius = 0.82
    )
    
    symbols(
      0, 0, circles = 0.53,
      inches = FALSE, add = TRUE, bg = "white", fg = "white"
    )
    
    text(0, 0.07, numero(total), font = 2, cex = 1.5, col = tinta)
    text(0, -0.12, "habitantes", cex = 0.9, col = "#58677A")
    
    legend(
      "bottom",
      legend = paste(r$Grupo, porcentaje(r$Personas, total)),
      fill = c(rosa, azul),
      border = NA,
      horiz = TRUE,
      bty = "n",
      cex = 0.9
    )
  })
  
  # GRÁFICA DE BARRAS
  output$titulo_barras <- renderText({
    req(input$clave)
    
    if (input$clave == "todos") {
      "Los seis municipios con mayor población"
    } else {
      paste("Mujeres y hombres en", zona())
    }
  })
  
  output$barras <- renderPlot({
    d <- seleccion()
    
    if (input$clave == "todos") {
      mayores <- head(d[order(-d$Total), ], 6)
      
      comparacion <- data.frame(
        Municipio = factor(
          rep(mayores$Municipio, 2),
          levels = rev(mayores$Municipio)
        ),
        Grupo = rep(c("Mujeres", "Hombres"), each = nrow(mayores)),
        Personas = c(mayores$Mujeres, mayores$Hombres)
      )
      
      ggplot(comparacion, aes(x = Personas, y = Municipio, fill = Grupo)) +
        geom_col(width = 0.62) +
        scale_fill_manual(values = colores, breaks = c("Mujeres", "Hombres")) +
        scale_x_continuous(
          labels = numero,
          expand = expansion(mult = c(0, 0.04))
        ) +
        labs(x = "Habitantes") +
        tema_grafica
      
    } else {
      ggplot(resumen(), aes(x = Personas, y = Grupo, fill = Grupo)) +
        geom_col(width = 0.5) +
        geom_text(
          aes(label = numero(Personas)),
          hjust = -0.15, fontface = "bold", colour = tinta
        ) +
        scale_fill_manual(values = colores) +
        scale_x_continuous(
          labels = numero,
          expand = expansion(mult = c(0, 0.2))
        ) +
        labs(x = "Habitantes") +
        tema_grafica +
        theme(legend.position = "none")
    }
  })
  
  # TABLA CON BUSCADOR
  output$tabla <- renderDT({
    d <- seleccion()
    
    d[["% Mujeres"]] <- d$Mujeres / d$Total
    d[["% Hombres"]] <- d$Hombres / d$Total
    
    datatable(
      d,
      rownames = FALSE,
      class = "stripe hover compact",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        language = list(
          search = "Buscar:",
          lengthMenu = "Mostrar _MENU_ municipios",
          info = "Mostrando _START_ a _END_ de _TOTAL_ municipios",
          infoFiltered = "(de _MAX_ municipios)",
          infoEmpty = "Sin registros",
          zeroRecords = "Sin coincidencias",
          paginate = list(previous = "Anterior", "next" = "Siguiente")
        )
      )
    ) |>
      formatRound(c("Mujeres", "Hombres", "Total"), digits = 0) |>
      formatPercentage(c("% Mujeres", "% Hombres"), digits = 1) |>
      formatStyle(c("Mujeres", "% Mujeres"), color = rosa) |>
      formatStyle(c("Hombres", "% Hombres"), color = azul)
  })
}


# 7. INICIAR EL TABLERO ---------------------------------------

shinyApp(ui = ui, server = server)
