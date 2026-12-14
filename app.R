# =============================================================================
# EcoBici Buenos Aires 2024 — App Shiny (cliente-servidor)
# Requiere haber corrido antes: Rscript etl.R   (genera data/*.rds)
# Ejecutar: Rscript -e 'shiny::runApp(".", launch.browser = TRUE)'
# =============================================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(leaflet); library(data.table)
  library(plotly); library(DT); library(sf); library(httr2)
})

# Puerto fijo de la app (la landing de Astro enlaza a http://127.0.0.1:4039)
options(shiny.host = "127.0.0.1", shiny.port = 4039)

TZ <- "America/Argentina/Buenos_Aires"
if (!file.exists("data/viajes.rds")) stop("Falta data/viajes.rds: ejecuta primero `Rscript etl.R`.")

viajes  <- readRDS("data/viajes.rds")
est     <- readRDS("data/estaciones.rds")
calidad <- readRDS("data/calidad.rds")
setkey(est, id)

F_MIN <- min(viajes$fecha); F_MAX <- max(viajes$fecha)
est_choices <- setNames(est$id, sprintf("%s", est$nombre))[order(est$nombre)]
COL_MODELO  <- c(FIT = "#1f77b4", ICONIC = "#e4572e")
COL_PRIM    <- "#0F7B5F"
DIAS        <- c("Dom", "Lun", "Mar", "Mié", "Jue", "Vie", "Sáb")

fmt_n   <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE)
fmt_min <- function(s) sub(".", ",", sprintf("%.1f min", s / 60), fixed = TRUE)

# Par origen-destino más frecuente: selección inicial de la pestaña de rutas
OD_TOP <- viajes[est_o != est_d, .N, by = .(est_o, est_d)][which.max(N)]
# El slider de la simulación usa un día de referencia en UTC; solo importa la hora
T_REF  <- as.POSIXct("2000-01-01 00:00:00", tz = "UTC")

# Líneas rectas origen-destino como sf (una feature por par)
lineas_od <- function(dt) {
  geom <- lapply(seq_len(nrow(dt)), function(i)
    st_linestring(matrix(c(dt$lon_o[i], dt$lon_d[i], dt$lat_o[i], dt$lat_d[i]), ncol = 2)))
  st_sf(dt, geometry = st_sfc(geom, crs = 4326))
}

# Ruta real en bicicleta por calles (OSRM sobre OpenStreetMap); NULL si falla
ruta_osrm <- function(o, d) {
  url <- sprintf("https://routing.openstreetmap.de/routed-bike/route/v1/driving/%.6f,%.6f;%.6f,%.6f",
                 o$lon, o$lat, d$lon, d$lat)
  tryCatch({
    j <- request(url) |>
      req_url_query(overview = "full", geometries = "geojson") |>
      req_user_agent("ecobici-shiny-app") |>
      req_timeout(10) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
    list(coords = j$routes$geometry$coordinates[[1]], dist = j$routes$distance[1],
         dur = j$routes$duration[1], fuente = "Ruta ciclista por calles (OSRM / OpenStreetMap)")
  }, error = function(e) { message("Enrutador OSRM no disponible: ", conditionMessage(e)); NULL })
}
dist_m <- function(lon1, lat1, lon2, lat2) {
  dx <- (lon1 - lon2) * cos(lat1 * pi / 180) * 111320
  dy <- (lat1 - lat2) * 110540
  sqrt(dx^2 + dy^2)
}

mapa_base <- function() {
  leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
    addTiles(group = "OpenStreetMap") |>
    addProviderTiles(providers$CartoDB.Positron, group = "Claro") |>
    addProviderTiles(providers$CartoDB.DarkMatter, group = "Oscuro") |>
    addLayersControl(baseGroups = c("OpenStreetMap", "Claro", "Oscuro"),
                     options = layersControlOptions(collapsed = TRUE)) |>
    setView(lng = -58.43, lat = -34.605, zoom = 12)
}

# -----------------------------------------------------------------------------
# UI
# -----------------------------------------------------------------------------
filtros <- list(
  dateRangeInput("fechas", "Período", start = F_MIN, end = F_MAX, min = F_MIN, max = F_MAX,
                 language = "es", separator = "a", format = "dd/mm/yyyy"),
  sliderInput("horas", "Hora de inicio", min = 0, max = 23, value = c(0, 23), step = 1, post = " h"),
  checkboxGroupInput("modelo", "Modelo de bicicleta", choices = levels(viajes$modelo),
                     selected = levels(viajes$modelo), inline = TRUE),
  checkboxGroupInput("genero", "Género", inline = TRUE, selected = levels(viajes$genero),
                     choices = c("Masculino" = "MALE", "Femenino" = "FEMALE", "Otro" = "OTHER")),
  helpText("Estos filtros aplican a las pestañas Mapa de uso y Estadísticas.")
)

ui <- page_navbar(
  title = "EcoBici BA 2024",
  theme = bs_theme(version = 5, primary = COL_PRIM, base_font = font_google("Inter")),
  fillable = c("Mapa de uso", "Ruta entre estaciones", "Simulación de un día"),

  nav_panel("Mapa de uso", icon = icon("map-location-dot"),
    layout_sidebar(
      sidebar = sidebar(width = 300, filtros,
        hr(),
        sliderInput("n_rutas", "Rutas más frecuentes a dibujar", min = 0, max = 500, value = 150, step = 10),
        selectizeInput("foco", "Enfocar estación", choices = c("Todas" = "", est_choices),
                       options = list(placeholder = "Todas las estaciones"))
      ),
      layout_columns(fill = FALSE,
        value_box("Recorridos", textOutput("vb_viajes"), showcase = icon("bicycle")),
        value_box("Duración mediana", textOutput("vb_dur"), showcase = icon("stopwatch")),
        value_box("Usuarios distintos", textOutput("vb_usr"), showcase = icon("users")),
        value_box("Estaciones activas", textOutput("vb_est"), showcase = icon("location-dot"))
      ),
      card(full_screen = TRUE, card_body(padding = 0, leafletOutput("mapa", height = "100%")))
    )
  ),

  nav_panel("Ruta entre estaciones", icon = icon("route"),
    layout_sidebar(
      sidebar = sidebar(width = 320,
        selectizeInput("r_o", "Estación de origen", choices = est_choices, selected = OD_TOP$est_o),
        selectizeInput("r_d", "Estación de destino", choices = est_choices, selected = OD_TOP$est_d),
        actionButton("r_go", "Trazar ruta", icon = icon("route"), class = "btn-primary"),
        hr(),
        uiOutput("r_info"),
        hr(),
        h6("Destinos más frecuentes desde el origen"),
        DTOutput("r_top")
      ),
      layout_columns(col_widths = c(8, 4),
        card(full_screen = TRUE, card_body(padding = 0, leafletOutput("mapa_ruta", height = "100%"))),
        card(card_header("Recorridos de este par por hora"), plotlyOutput("r_horas"))
      )
    )
  ),

  nav_panel("Simulación de un día", icon = icon("play"),
    layout_sidebar(
      sidebar = sidebar(width = 300,
        dateInput("s_dia", "Día a simular", value = as.Date("2024-10-15"), min = F_MIN, max = F_MAX,
                  language = "es", format = "dd/mm/yyyy"),
        sliderInput("s_t", "Hora del día", min = T_REF, max = T_REF + (24 * 60 - 5) * 60,
                    value = T_REF + 18 * 3600, step = 5 * 60, timeFormat = "%H:%M", timezone = "+0000",
                    ticks = FALSE, animate = animationOptions(interval = 700, loop = FALSE)),
        helpText("Pulsa ▶ para reproducir el día. Cada punto es una bicicleta en circulación,",
                 "ubicada por interpolación lineal entre la estación de origen y la de destino."),
        hr(),
        uiOutput("s_info")
      ),
      card(full_screen = TRUE, card_body(padding = 0, leafletOutput("mapa_sim", height = "100%")))
    )
  ),

  nav_panel("Estadísticas", icon = icon("chart-column"),
    layout_columns(col_widths = c(12, 6, 6, 4, 4, 4),
      card(card_header("Recorridos por día"), plotlyOutput("g_dia", height = 260)),
      card(card_header("Recorridos por día de la semana y hora"), plotlyOutput("g_heat")),
      card(card_header("Estaciones con más salidas"), plotlyOutput("g_top")),
      card(card_header("Distribución de la duración"), plotlyOutput("g_dur")),
      card(card_header("Género y modelo"), plotlyOutput("g_gen")),
      card(card_header("Edad (usuarios dados de alta en 2024)"), plotlyOutput("g_edad"))
    )
  ),

  nav_panel("Calidad de datos", icon = icon("shield-halved"),
    layout_columns(fill = FALSE,
      value_box("Recorridos originales", fmt_n(calidad$n$viajes_raw), showcase = icon("database")),
      value_box("Recorridos tras el ETL", fmt_n(calidad$n$viajes_limpios), showcase = icon("filter"),
                p(sprintf("%.2f%% conservados", 100 * calidad$n$viajes_limpios / calidad$n$viajes_raw))),
      value_box("Usuarios tras el ETL", fmt_n(calidad$n$usuarios_limpios), showcase = icon("user-check"),
                p(sprintf("de %s originales", fmt_n(calidad$n$usuarios_raw)))),
      value_box("Estaciones", fmt_n(calidad$n$estaciones), showcase = icon("location-dot"))
    ),
    card(fill = FALSE,
      card_header(class = "d-flex justify-content-between align-items-center",
        "Diagrama de araña — calidad antes vs. después del ETL",
        radioButtons("q_escala", NULL, inline = TRUE,
                     choices = c("Escala ampliada" = "zoom", "Escala 0–100" = "full"))),
      layout_columns(col_widths = c(5, 7),
        div(h6(class = "text-center", "Por dimensión"), plotlyOutput("g_arana", height = "480px")),
        div(h6(class = "text-center", "Por regla (18 reglas)"), plotlyOutput("g_arana_reglas", height = "480px"))
      )
    ),
    card(fill = FALSE, card_header("Reglas de calidad evaluadas"), DTOutput("t_reglas")),
    card(fill = FALSE, card_header("Trazabilidad del ETL (registros eliminados por paso)"), DTOutput("t_traza"))
  ),

  nav_spacer(),
  nav_item(tags$small(class = "text-muted", "Datos: GCBA — EcoBici 2024"))
)

# -----------------------------------------------------------------------------
# SERVER
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  # ---- Filtro común --------------------------------------------------------
  filtrado <- reactive({
    req(input$fechas, input$horas)
    d1 <- as.IDate(input$fechas[1]); d2 <- as.IDate(input$fechas[2]); h <- input$horas
    viajes[fecha >= d1 & fecha <= d2 & hora >= h[1] & hora <= h[2] &
             modelo %in% input$modelo & genero %in% input$genero]
  }) |> debounce(400)

  output$vb_viajes <- renderText(fmt_n(nrow(filtrado())))
  output$vb_dur    <- renderText({ f <- filtrado(); if (nrow(f)) fmt_min(median(f$duracion)) else "–" })
  output$vb_usr    <- renderText(fmt_n(uniqueN(filtrado()$id_usuario)))
  output$vb_est    <- renderText(fmt_n(uniqueN(filtrado()$est_o)))

  # ---- Mapa de uso ---------------------------------------------------------
  output$mapa <- renderLeaflet(mapa_base())

  observe({
    f <- filtrado(); foco <- as.integer(input$foco)
    proxy <- leafletProxy("mapa") |> clearGroup("estaciones") |> clearGroup("flujos") |> clearControls() |>
      addLayersControl(baseGroups = c("OpenStreetMap", "Claro", "Oscuro"),
                       overlayGroups = c("estaciones", "flujos"),
                       options = layersControlOptions(collapsed = TRUE))
    if (!nrow(f)) return()

    s <- merge(est[, .(id, nombre, direccion, lon, lat)],
               merge(f[, .(sal = .N), by = .(id = est_o)], f[, .(lle = .N), by = .(id = est_d)],
                     by = "id", all = TRUE), by = "id")
    s[is.na(sal), sal := 0L][is.na(lle), lle := 0L]
    s[, radio := 3 + 14 * sqrt(sal / max(1, max(sal)))]
    s[, popup := sprintf("<b>%s</b><br>%s<br>Salidas: %s<br>Llegadas: %s<br>Balance: %+d",
                         nombre, direccion, fmt_n(sal), fmt_n(lle), lle - sal)]

    od <- f[est_o != est_d, .N, by = .(est_o, est_d)]
    if (length(foco) && !is.na(foco)) od <- od[est_o == foco | est_d == foco]
    od <- od[order(-N)][seq_len(min(.N, input$n_rutas))]

    if (nrow(od)) {
      od[est, on = .(est_o = id), `:=`(lon_o = i.lon, lat_o = i.lat, nom_o = i.nombre)]
      od[est, on = .(est_d = id), `:=`(lon_d = i.lon, lat_d = i.lat, nom_d = i.nombre)]
      lin <- lineas_od(od)
      pal <- colorNumeric("YlOrRd", domain = od$N)
      proxy <- proxy |>
        addPolylines(data = lin, group = "flujos", color = ~pal(N), opacity = 0.75,
                     weight = ~1 + 7 * sqrt(N / max(N)),
                     label = ~sprintf("%s → %s: %s recorridos", nom_o, nom_d, fmt_n(N)),
                     highlightOptions = highlightOptions(weight = 8, color = "#000", bringToFront = TRUE)) |>
        addLegend("bottomright", pal = pal, values = od$N, title = "Recorridos<br>por ruta")
    }
    proxy |>
      addCircleMarkers(data = s, lng = ~lon, lat = ~lat, radius = ~radio, group = "estaciones",
                       stroke = TRUE, weight = 1, color = "#fff", fillColor = COL_PRIM, fillOpacity = 0.85,
                       popup = ~popup, label = ~nombre, layerId = ~paste0("e", id))
  })

  # ---- Ruta entre estaciones ----------------------------------------------
  ruta <- eventReactive(input$r_go, {
    o <- est[J(as.integer(input$r_o))]; d <- est[J(as.integer(input$r_d))]
    r <- if (o$id != d$id) ruta_osrm(o, d) else NULL
    if (is.null(r)) {
      r <- list(coords = cbind(c(o$lon, d$lon), c(o$lat, d$lat)),
                dist = dist_m(o$lon, o$lat, d$lon, d$lat), dur = NA,
                fuente = "Línea recta (enrutador no disponible)")
    }
    hist <- viajes[est_o == o$id & est_d == d$id]
    c(r, list(o = o, d = d, hist = hist))
  }, ignoreNULL = FALSE)

  output$mapa_ruta <- renderLeaflet({
    r <- ruta()
    mapa_base() |>
      addPolylines(lng = r$coords[, 1], lat = r$coords[, 2], color = COL_PRIM, weight = 6, opacity = 0.9) |>
      addCircleMarkers(lng = r$o$lon, lat = r$o$lat, radius = 9, color = "#fff", weight = 2,
                       fillColor = "#2a9d8f", fillOpacity = 1, label = paste("Origen:", r$o$nombre)) |>
      addCircleMarkers(lng = r$d$lon, lat = r$d$lat, radius = 9, color = "#fff", weight = 2,
                       fillColor = "#e76f51", fillOpacity = 1, label = paste("Destino:", r$d$nombre)) |>
      fitBounds(min(r$coords[, 1]), min(r$coords[, 2]), max(r$coords[, 1]), max(r$coords[, 2]))
  })

  output$r_info <- renderUI({
    r <- ruta(); h <- r$hist
    tagList(
      tags$p(tags$b("Fuente: "), r$fuente),
      tags$p(tags$b("Distancia: "), sprintf("%.2f km", r$dist / 1000)),
      if (!is.na(r$dur)) tags$p(tags$b("Tiempo estimado: "), fmt_min(r$dur)),
      tags$p(tags$b("Recorridos reales en 2024: "), fmt_n(nrow(h))),
      if (nrow(h)) tags$p(tags$b("Duración mediana real: "), fmt_min(median(h$duracion)))
    )
  })

  output$r_top <- renderDT({
    o <- as.integer(input$r_o)
    t <- viajes[est_o == o, .N, by = est_d][order(-N)][1:10][est, on = .(est_d = id), nomatch = 0L]
    datatable(t[order(-N), .(Destino = nombre, Recorridos = N, id = est_d)], rownames = FALSE,
              selection = "single", options = list(dom = "t", pageLength = 10,
                                                    columnDefs = list(list(visible = FALSE, targets = 2))))
  })
  observeEvent(input$r_top_rows_selected, {
    o <- as.integer(input$r_o)
    t <- viajes[est_o == o, .N, by = est_d][order(-N)][1:10][est, on = .(est_d = id), nomatch = 0L][order(-N)]
    updateSelectizeInput(session, "r_d", selected = t$est_d[input$r_top_rows_selected])
  })

  output$r_horas <- renderPlotly({
    h <- ruta()$hist[, .N, by = hora][CJ(hora = 0:23), on = "hora"][is.na(N), N := 0L]
    plot_ly(h, x = ~hora, y = ~N, type = "bar", marker = list(color = COL_PRIM)) |>
      layout(xaxis = list(title = "Hora"), yaxis = list(title = "Recorridos")) |> config(displaylogo = FALSE)
  })

  # ---- Simulación ----------------------------------------------------------
  dia <- reactive({
    req(input$s_dia)
    d <- viajes[fecha == as.IDate(input$s_dia), .(inicio, fin, est_o, est_d, modelo)]
    d[est, on = .(est_o = id), `:=`(lon_o = i.lon, lat_o = i.lat)]
    d[est, on = .(est_d = id), `:=`(lon_d = i.lon, lat_d = i.lat)]
    base <- as.numeric(as.POSIXct(paste(input$s_dia, "00:00:00"), tz = TZ))
    d[, `:=`(t0 = (as.numeric(inicio) - base) / 60, t1 = (as.numeric(fin) - base) / 60)]
    d
  })

  output$mapa_sim <- renderLeaflet({
    mapa_base() |>
      addCircleMarkers(data = est, lng = ~lon, lat = ~lat, radius = 3, stroke = FALSE,
                       fillColor = "#555", fillOpacity = 0.6, label = ~nombre) |>
      addLegend("bottomright", colors = COL_MODELO, labels = names(COL_MODELO), title = "Modelo")
  })

  t_min <- reactive(as.numeric(difftime(input$s_t, T_REF, units = "mins")))

  en_ruta <- reactive({
    d <- dia(); t <- t_min()
    a <- d[t0 <= t & t1 > t]
    if (nrow(a)) a[, `:=`(p = (t - t0) / pmax(t1 - t0, 1))][, `:=`(lon = lon_o + p * (lon_d - lon_o),
                                                                    lat = lat_o + p * (lat_d - lat_o))]
    a
  })

  observe({
    a <- en_ruta()
    p <- leafletProxy("mapa_sim") |> clearGroup("bicis")
    if (nrow(a)) p |> addCircleMarkers(data = a, lng = ~lon, lat = ~lat, radius = 5, stroke = FALSE,
                                       fillColor = ~unname(COL_MODELO[as.character(modelo)]),
                                       fillOpacity = 0.9, group = "bicis")
  })

  output$s_info <- renderUI({
    d <- dia(); t <- t_min(); a <- en_ruta()
    tagList(
      h3(sprintf("%02d:%02d", t %/% 60, t %% 60)),
      tags$p(tags$b("Bicis en circulación: "), fmt_n(nrow(a))),
      tags$p(tags$b("Recorridos iniciados hasta ahora: "), fmt_n(d[t0 <= t, .N])),
      tags$p(tags$b("Total del día: "), fmt_n(nrow(d)))
    )
  })

  # ---- Estadísticas --------------------------------------------------------
  pcfg <- function(p) config(p, displaylogo = FALSE)

  output$g_dia <- renderPlotly({
    g <- filtrado()[, .N, by = fecha][order(fecha)]
    plot_ly(g, x = ~as.Date(fecha), y = ~N, type = "scatter", mode = "lines",
            line = list(color = COL_PRIM)) |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Recorridos")) |> pcfg()
  })
  output$g_heat <- renderPlotly({
    g <- filtrado()[, .N, by = .(dow = wday(fecha), hora)]
    m <- dcast(g, dow ~ hora, value.var = "N", fill = 0)
    plot_ly(x = as.integer(names(m)[-1]), y = DIAS[m$dow], z = as.matrix(m[, -1]), type = "heatmap",
            colorscale = "Viridis") |>
      layout(xaxis = list(title = "Hora"), yaxis = list(title = "", categoryorder = "array",
                                                        categoryarray = rev(DIAS))) |> pcfg()
  })
  output$g_top <- renderPlotly({
    g <- filtrado()[, .N, by = est_o][order(-N)][1:15][est, on = .(est_o = id), nomatch = 0L]
    plot_ly(g, y = ~reorder(nombre, N), x = ~N, type = "bar", orientation = "h",
            marker = list(color = COL_PRIM)) |>
      layout(yaxis = list(title = ""), xaxis = list(title = "Salidas")) |> pcfg()
  })
  output$g_dur <- renderPlotly({
    g <- filtrado()[, .N, by = .(min = pmin(duracion %/% 60, 90))][order(min)]
    plot_ly(g, x = ~min, y = ~N, type = "bar", marker = list(color = COL_PRIM)) |>
      layout(xaxis = list(title = "Minutos (90 = 90 o más)"), yaxis = list(title = "Recorridos")) |> pcfg()
  })
  output$g_gen <- renderPlotly({
    g <- filtrado()[, .N, by = .(genero, modelo)]
    plot_ly(g, x = ~genero, y = ~N, color = ~modelo, colors = COL_MODELO, type = "bar") |>
      layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = "Recorridos")) |> pcfg()
  })
  output$g_edad <- renderPlotly({
    g <- filtrado()[!is.na(edad), .N, by = edad][order(edad)]
    plot_ly(g, x = ~edad, y = ~N, type = "bar", marker = list(color = "#e4572e")) |>
      layout(xaxis = list(title = "Edad"), yaxis = list(title = "Recorridos")) |> pcfg()
  })

  # ---- Calidad (gráfico de araña) -----------------------------------------
  # Araña antes/después; `detalle` es el texto completo que se muestra al pasar el ratón
  arana <- function(ejes, antes, despues, detalle = ejes, escala = "zoom") {
    cerrar <- function(x) c(x, x[1])
    rmin <- if (escala == "full") 0 else max(0, floor(min(antes, despues)) - 1)
    hov  <- function(serie) paste0("<b>%{customdata}</b><br>%{r:.3f}%<extra>", serie, "</extra>")
    plot_ly(type = "scatterpolar", mode = "lines+markers") |>
      add_trace(r = cerrar(antes), theta = cerrar(ejes), customdata = cerrar(detalle),
                name = "Antes del ETL", fill = "toself",
                line = list(color = "#e76f51"), marker = list(color = "#e76f51"),
                fillcolor = "rgba(231,111,81,0.25)", hovertemplate = hov("Antes")) |>
      add_trace(r = cerrar(despues), theta = cerrar(ejes), customdata = cerrar(detalle),
                name = "Después del ETL", fill = "toself",
                line = list(color = COL_PRIM), marker = list(color = COL_PRIM),
                fillcolor = "rgba(15,123,95,0.25)", hovertemplate = hov("Después")) |>
      layout(polar = list(radialaxis = list(visible = TRUE, range = c(rmin, 100), ticksuffix = "%",
                                            angle = 90, tickfont = list(size = 10)),
                          angularaxis = list(rotation = 90, direction = "clockwise")),
             margin = list(t = 30, b = 30, l = 60, r = 60),
             legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.08)) |> pcfg()
  }

  output$g_arana <- renderPlotly({
    r <- calidad$resumen
    arana(r$dimension, r$antes, r$despues, escala = input$q_escala)
  })

  output$g_arana_reglas <- renderPlotly({
    q <- copy(calidad$reglas)[, eje := sprintf("%s %d", substr(dimension, 1, 4), seq_len(.N)), by = dimension]
    arana(q$eje, q$antes, q$despues, detalle = sprintf("%s — %s", q$dimension, q$regla),
          escala = input$q_escala)
  })

  output$t_reglas <- renderDT({
    t <- copy(calidad$reglas)[, eje := sprintf("%s %d", substr(dimension, 1, 4), seq_len(.N)), by = dimension]
    t <- t[, .(Eje = eje, Dimensión = dimension, Regla = regla, `Antes (%)` = antes,
                            `Fallas antes` = fallas_antes, `Después (%)` = despues,
                            `Fallas después` = fallas_despues)]
    datatable(t, rownames = FALSE, options = list(dom = "t", pageLength = 50)) |>
      formatRound(c("Antes (%)", "Después (%)"), 3, dec.mark = ",", mark = ".") |>
      formatRound(c("Fallas antes", "Fallas después"), 0, mark = ".") |>
      formatStyle("Fallas antes", color = styleInterval(0, c("inherit", "#c0392b")))
  })

  output$t_traza <- renderDT({
    t <- calidad$traza[, .(Paso = paso, `Filas antes` = filas_antes, `Filas después` = filas_despues,
                           Eliminadas = eliminadas)]
    datatable(t, rownames = FALSE, options = list(dom = "t", pageLength = 20)) |>
      formatRound(2:4, 0, mark = ".")
  })
}

shinyApp(ui, server)
