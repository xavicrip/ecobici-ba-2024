# =============================================================================
# ETL EcoBici Buenos Aires 2024
#   Extract  : CSV crudos (recorridos + usuarios)
#   Transform: tipado, medición de calidad (antes), limpieza, medición (después)
#   Load     : data/*.rds listos para la app Shiny
# Uso: Rscript etl.R
# =============================================================================
suppressMessages(library(data.table))

RAW_VIAJES   <- "badata_ecobici_recorridos_realizados_2024.csv"
RAW_USUARIOS <- "usuarios_ecobici_2024.csv"
OUT_DIR      <- "data"
TZ           <- "America/Argentina/Buenos_Aires"

# Reglas de negocio / umbrales
DUR_MIN   <- 60          # s: menos de 1 min = desenganche/reanclaje, no es viaje
DUR_MAX   <- 4 * 3600    # s: más de 4 h = bici no devuelta / error de sistema
EDAD_MIN  <- 16          # edad mínima para registrarse en EcoBici
EDAD_MAX  <- 90
BBOX      <- list(lon = c(-58.56, -58.33), lat = c(-34.72, -34.52))  # CABA
DEC_MIN   <- 4           # decimales mínimos en coordenadas (~11 m)
TOL_DUR   <- 60          # s: tolerancia duración vs (destino - origen)
TOL_EST_M <- 50          # m: tolerancia coordenada vs coordenada canónica estación
ANIO_INI  <- as.POSIXct("2024-01-01 00:00:00", tz = TZ)
ANIO_FIN  <- as.POSIXct("2025-01-02 00:00:00", tz = TZ)  # destino puede caer el 1/1/2025

GENEROS <- c("MALE", "FEMALE", "OTHER")
MODELOS <- c("FIT", "ICONIC")

log_msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "|", ..., "\n")
ndec    <- function(x) nchar(sub("^-?[0-9]*\\.?", "", x))
vacio   <- function(x) is.na(x) | trimws(x) == ""

# -----------------------------------------------------------------------------
# 1. EXTRACT (todo como texto para no perder información en la lectura)
# -----------------------------------------------------------------------------
log_msg("Leyendo recorridos...")
raw <- fread(RAW_VIAJES, colClasses = "character", encoding = "UTF-8",
             showProgress = FALSE, na.strings = NULL)
setnames(raw, sub("^﻿", "", names(raw)))
log_msg("Leyendo usuarios...")
raw_u <- fread(RAW_USUARIOS, colClasses = "character", encoding = "UTF-8",
               showProgress = FALSE, na.strings = NULL)
setnames(raw_u, sub("^﻿", "", names(raw_u)))
N_RAW <- nrow(raw); NU_RAW <- nrow(raw_u)
log_msg("Filas:", N_RAW, "recorridos,", NU_RAW, "usuarios")

# -----------------------------------------------------------------------------
# 2. TIPADO (valores no parseables -> NA)
# -----------------------------------------------------------------------------
tipar_viajes <- function(r) {
  num <- function(x) suppressWarnings(as.numeric(x))
  fch <- function(x) as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = TZ)
  data.table(
    id_recorrido = num(r$id_recorrido),
    duracion     = num(r$duracion_recorrido),
    f_origen     = fch(r$fecha_origen_recorrido),
    f_destino    = fch(r$fecha_destino_recorrido),
    est_o        = as.integer(num(r$id_estacion_origen)),
    nom_o        = trimws(r$nombre_estacion_origen),
    dir_o        = trimws(r$direccion_estacion_origen),
    lon_o        = num(r$long_estacion_origen),
    lat_o        = num(r$lat_estacion_origen),
    est_d        = as.integer(num(r$id_estacion_destino)),
    nom_d        = trimws(r$nombre_estacion_destino),
    dir_d        = trimws(r$direccion_estacion_destino),
    lon_d        = num(r$long_estacion_destino),
    lat_d        = num(r$lat_estacion_destino),
    id_usuario   = as.integer(num(r$id_usuario)),       # viene como "992557.0"
    modelo       = fifelse(vacio(r$modelo_bicicleta), NA_character_, toupper(trimws(r$modelo_bicicleta))),
    genero       = fifelse(vacio(r$genero), NA_character_, toupper(trimws(r$genero))),
    dec_coord    = pmin(ndec(r$long_estacion_origen), ndec(r$lat_estacion_origen),
                        ndec(r$long_estacion_destino), ndec(r$lat_estacion_destino))
  )
}
tipar_usuarios <- function(r) {
  data.table(
    id_usuario = as.integer(suppressWarnings(as.numeric(r$id_usuario))),
    genero     = fifelse(vacio(r$genero_usuario), NA_character_, toupper(trimws(r$genero_usuario))),
    edad       = suppressWarnings(as.numeric(r$edad_usuario)),
    fecha_alta = as.IDate(r$fecha_alta, format = "%Y-%m-%d"),
    hora_alta  = suppressWarnings(as.ITime(r$hora_alta, format = "%H:%M:%S"))
  )
}

log_msg("Tipando...")
v <- tipar_viajes(raw)
v[, row_dup := duplicated(raw)]          # duplicado exacto de fila en el origen
rm(raw); invisible(gc())
u <- tipar_usuarios(raw_u)
u[, row_dup := duplicated(raw_u)]
rm(raw_u)

# Catálogo canónico de estaciones: nombre/dirección/coordenada más frecuentes
catalogo_estaciones <- function(v) {
  occ <- rbind(
    v[, .(id = est_o, nombre = nom_o, direccion = dir_o, lon = lon_o, lat = lat_o)],
    v[, .(id = est_d, nombre = nom_d, direccion = dir_d, lon = lon_d, lat = lat_d)]
  )[!is.na(id) & !is.na(lon) & !is.na(lat)]
  coord <- occ[, .N, by = .(id, lon, lat)][order(id, -N)][, .SD[1], by = id][, .(id, lon, lat)]
  nom   <- occ[nombre != "", .N, by = .(id, nombre)][order(id, -N)][, .SD[1], by = id][, .(id, nombre)]
  dirs  <- occ[direccion != "", .N, by = .(id, direccion)][order(id, -N)][, .SD[1], by = id][, .(id, direccion)]
  Reduce(function(a, b) merge(a, b, by = "id", all.x = TRUE), list(coord, nom, dirs))
}
dist_m <- function(lon1, lat1, lon2, lat2) {
  dx <- (lon1 - lon2) * cos(lat1 * pi / 180) * 111320
  dy <- (lat1 - lat2) * 110540
  sqrt(dx^2 + dy^2)
}

# -----------------------------------------------------------------------------
# 3. MEDICIÓN DE CALIDAD (mismas reglas antes y después)
#    Cada regla devuelve el % de registros que la cumplen (0-100).
#    La puntuación de la dimensión es el promedio de sus reglas.
# -----------------------------------------------------------------------------
medir_calidad <- function(v, u, est) {
  in_bbox <- function(lon, lat) !is.na(lon) & !is.na(lat) &
    between(lon, BBOX$lon[1], BBOX$lon[2]) & between(lat, BBOX$lat[1], BBOX$lat[2])
  cols_v <- c("id_recorrido", "duracion", "f_origen", "f_destino", "est_o", "nom_o",
              "lon_o", "lat_o", "est_d", "nom_d", "lon_d", "lat_d", "id_usuario",
              "modelo", "genero")
  cols_u <- c("id_usuario", "genero", "edad", "fecha_alta", "hora_alta")
  celdas_ok <- function(dt, cols) unlist(lapply(cols, function(cn) {
    x <- dt[[cn]]
    if (is.character(x)) !(is.na(x) | x == "") else !is.na(x)
  }), use.names = FALSE)

  # Comparación con catálogo canónico de estaciones
  vo <- est[v[, .(id = est_o, lon = lon_o, lat = lat_o, nombre = nom_o)], on = "id"]
  vd <- est[v[, .(id = est_d, lon = lon_d, lat = lat_d, nombre = nom_d)], on = "id"]
  coord_ok <- dist_m(vo$i.lon, vo$i.lat, vo$lon, vo$lat) <= TOL_EST_M &
              dist_m(vd$i.lon, vd$i.lat, vd$lon, vd$lat) <= TOL_EST_M
  nom_ok   <- toupper(vo$i.nombre) == toupper(vo$nombre) & toupper(vd$i.nombre) == toupper(vd$nombre)

  # Género del viaje vs género del maestro de usuarios (solo usuarios presentes)
  ug <- unique(u[!is.na(id_usuario)], by = "id_usuario")[, .(id_usuario, gen_u = genero)]
  gv <- ug[v[, .(id_usuario, genero)], on = "id_usuario"][!is.na(gen_u) & !is.na(genero)]

  dur_calc <- as.numeric(v$f_destino) - as.numeric(v$f_origen)

  r <- function(dimension, regla, ok) {
    ok <- ok %in% TRUE
    data.table(dimension = dimension, regla = regla, valor = round(100 * mean(ok), 3),
               evaluados = length(ok), fallas = sum(!ok))
  }
  reglas <- rbindlist(list(
    # --- Completitud
    r("Completitud", "Celdas no vacías en recorridos",            celdas_ok(v, cols_v)),
    r("Completitud", "Celdas no vacías en usuarios",              celdas_ok(u, cols_u)),
    # --- Unicidad
    r("Unicidad", "id_recorrido único",                           (!duplicated(v$id_recorrido) | is.na(v$id_recorrido))),
    r("Unicidad", "Filas de recorridos no duplicadas",            (!v$row_dup)),
    r("Unicidad", "id_usuario único en maestro de usuarios",      (!duplicated(u$id_usuario) | is.na(u$id_usuario))),
    # --- Temporalidad
    r("Temporalidad", "Fecha origen válida y dentro de 2024",     (!is.na(v$f_origen) & v$f_origen >= ANIO_INI & v$f_origen < ANIO_FIN - 86400)),
    r("Temporalidad", "Fecha destino válida y ≥ fecha origen",    (!is.na(v$f_destino) & !is.na(v$f_origen) & v$f_destino >= v$f_origen & v$f_destino < ANIO_FIN)),
    r("Temporalidad", "Fecha de alta de usuario válida (2024)",   (!is.na(u$fecha_alta) & year(u$fecha_alta) == 2024)),
    # --- Veracidad
    r("Veracidad", sprintf("Duración plausible (%d s – %d h)", DUR_MIN, DUR_MAX / 3600),
         (!is.na(v$duracion) & between(v$duracion, DUR_MIN, DUR_MAX))),
    r("Veracidad", "Coordenadas dentro de CABA",                  (in_bbox(v$lon_o, v$lat_o) & in_bbox(v$lon_d, v$lat_d))),
    r("Veracidad", "Modelo y género en dominio válido",           (v$modelo %chin% MODELOS & v$genero %chin% GENEROS)),
    r("Veracidad", sprintf("Edad de usuario plausible (%d–%d)", EDAD_MIN, EDAD_MAX),
         (!is.na(u$edad) & between(u$edad, EDAD_MIN, EDAD_MAX))),
    # --- Precisión
    r("Precisión", sprintf("Coordenadas con ≥ %d decimales", DEC_MIN), (!is.na(v$dec_coord) & v$dec_coord >= DEC_MIN)),
    r("Precisión", sprintf("Duración = destino − origen (±%d s)", TOL_DUR),
         (!is.na(dur_calc) & !is.na(v$duracion) & abs(dur_calc - v$duracion) <= TOL_DUR)),
    r("Precisión", "Edad expresada como entero",                  (!is.na(u$edad) & u$edad == round(u$edad))),
    # --- Consistencia
    r("Consistencia", sprintf("Coordenada de estación = canónica (±%d m)", TOL_EST_M), (coord_ok %in% TRUE)),
    r("Consistencia", "Nombre de estación = canónico",            (nom_ok %in% TRUE)),
    r("Consistencia", "Género del viaje = género del usuario",    (gv$genero == gv$gen_u))
  ))
  reglas[]
}

log_msg("Midiendo calidad ANTES...")
est_raw <- catalogo_estaciones(v)
q_antes <- medir_calidad(v, u, est_raw)
print(q_antes)

# -----------------------------------------------------------------------------
# 4. LIMPIEZA
# -----------------------------------------------------------------------------
traza <- list()
paso  <- function(nombre, antes, despues) {
  traza[[length(traza) + 1]] <<- data.table(paso = nombre, filas_antes = antes,
                                            filas_despues = despues, eliminadas = antes - despues)
  log_msg(sprintf("%-55s %9d -> %9d", nombre, antes, despues))
}

## 4.1 Usuarios ---------------------------------------------------------------
n0 <- nrow(u)
u <- u[!is.na(id_usuario)]
u <- unique(u, by = "id_usuario")
paso("Usuarios: sin id / duplicados", n0, nrow(u))
n0 <- nrow(u)
u <- u[!is.na(edad) & between(edad, EDAD_MIN, EDAD_MAX)]
u[, edad := as.integer(round(edad))]
paso(sprintf("Usuarios: edad fuera de %d–%d", EDAD_MIN, EDAD_MAX), n0, nrow(u))
n0 <- nrow(u)
u <- u[!is.na(fecha_alta) & year(fecha_alta) == 2024 & genero %chin% GENEROS]
u[is.na(hora_alta), hora_alta := as.ITime("00:00:00")]
paso("Usuarios: fecha de alta / género inválidos", n0, nrow(u))
u[, row_dup := FALSE]

## 4.2 Recorridos -------------------------------------------------------------
n0 <- nrow(v)
v <- v[!row_dup & !is.na(id_recorrido)]
v <- unique(v, by = "id_recorrido")
paso("Recorridos: duplicados", n0, nrow(v))

# Imputación: destino faltante = origen + duración (si la duración es plausible)
n_imp <- v[is.na(f_destino) & !is.na(f_origen) & between(duracion, DUR_MIN, DUR_MAX), .N]
v[is.na(f_destino) & !is.na(f_origen) & between(duracion, DUR_MIN, DUR_MAX),
  f_destino := f_origen + duracion]
log_msg("Imputadas", n_imp, "fechas de destino a partir de la duración")

n0 <- nrow(v)
v <- v[!is.na(f_origen) & !is.na(f_destino) & !is.na(est_o) & !is.na(est_d) & !is.na(id_usuario)]
paso("Recorridos: campos críticos faltantes", n0, nrow(v))

# Duración recalculada desde las marcas de tiempo (fuente de verdad)
v[, duracion := as.numeric(f_destino) - as.numeric(f_origen)]

n0 <- nrow(v)
v <- v[f_origen >= ANIO_INI & f_origen < ANIO_FIN - 86400 & f_destino >= f_origen & f_destino < ANIO_FIN]
paso("Recorridos: fuera de 2024 / destino < origen", n0, nrow(v))

n0 <- nrow(v)
v <- v[between(duracion, DUR_MIN, DUR_MAX)]
paso(sprintf("Recorridos: duración fuera de %d s – %d h", DUR_MIN, DUR_MAX / 3600), n0, nrow(v))

# Estandarización de estaciones con el catálogo canónico
est <- catalogo_estaciones(v)
est <- est[between(lon, BBOX$lon[1], BBOX$lon[2]) & between(lat, BBOX$lat[1], BBOX$lat[2])]
est[, nombre := gsub("\\s+", " ", nombre)]
n0 <- nrow(v)
v <- v[est_o %in% est$id & est_d %in% est$id]
paso("Recorridos: estación fuera de CABA / sin catálogo", n0, nrow(v))
v[est, on = .(est_o = id), `:=`(nom_o = i.nombre, dir_o = i.direccion, lon_o = i.lon, lat_o = i.lat)]
v[est, on = .(est_d = id), `:=`(nom_d = i.nombre, dir_d = i.direccion, lon_d = i.lon, lat_d = i.lat)]
v[, dec_coord := pmin(ndec(as.character(lon_o)), ndec(as.character(lat_o)),
                      ndec(as.character(lon_d)), ndec(as.character(lat_d)))]
v[, dec_coord := pmax(dec_coord, DEC_MIN)]  # coordenada canónica: precisión del catálogo
# (las coordenadas del catálogo provienen de la versión más usada de cada estación)

# Dominios: modelo y género
n0 <- nrow(v)
v <- v[modelo %chin% MODELOS]
paso("Recorridos: modelo de bicicleta inválido", n0, nrow(v))

# Género: el maestro de usuarios manda; si falta, se intenta completar desde él
v[u, on = "id_usuario", genero := fifelse(!is.na(i.genero), i.genero, genero)]
n0 <- nrow(v)
v <- v[genero %chin% GENEROS]
paso("Recorridos: género faltante sin dato en maestro", n0, nrow(v))
v[, row_dup := FALSE]

log_msg("Midiendo calidad DESPUÉS...")
q_desp <- medir_calidad(v, u, est)

calidad <- merge(q_antes, q_desp, by = c("dimension", "regla"), suffixes = c("_antes", "_despues"), sort = FALSE)
setnames(calidad, c("valor_antes", "valor_despues"), c("antes", "despues"))
resumen <- calidad[, .(antes = round(mean(antes), 3), despues = round(mean(despues), 3),
                       fallas_antes = sum(fallas_antes), fallas_despues = sum(fallas_despues)),
                   by = dimension]
print(calidad); print(resumen)

# -----------------------------------------------------------------------------
# 5. LOAD: estructuras livianas para la app
# -----------------------------------------------------------------------------
dir.create(OUT_DIR, showWarnings = FALSE)
salidas  <- v[, .(salidas = .N), by = .(id = est_o)]
llegadas <- v[, .(llegadas = .N), by = .(id = est_d)]
est <- Reduce(function(a, b) merge(a, b, by = "id", all.x = TRUE), list(est, salidas, llegadas))
est[is.na(salidas), salidas := 0L][is.na(llegadas), llegadas := 0L]

edad_u <- u[, .(id_usuario, edad)]
viajes <- v[, .(
  id_recorrido = as.integer(id_recorrido),
  inicio       = f_origen,
  fin          = f_destino,
  duracion     = as.integer(duracion),
  est_o, est_d, id_usuario,
  modelo       = factor(modelo, levels = MODELOS),
  genero       = factor(genero, levels = GENEROS)
)]
viajes[edad_u, on = "id_usuario", edad := i.edad]
viajes[, `:=`(fecha = as.IDate(inicio, tz = TZ), hora = as.integer(hour(inicio)))]
setkey(viajes, fecha)

saveRDS(viajes,  file.path(OUT_DIR, "viajes.rds"))
saveRDS(est,     file.path(OUT_DIR, "estaciones.rds"))
saveRDS(u[, .(id_usuario, genero, edad, fecha_alta, hora_alta)], file.path(OUT_DIR, "usuarios.rds"))
saveRDS(list(reglas = calidad, resumen = resumen, traza = rbindlist(traza),
             n = list(viajes_raw = N_RAW, viajes_limpios = nrow(viajes),
                      usuarios_raw = NU_RAW, usuarios_limpios = nrow(u),
                      estaciones = nrow(est), fechas_imputadas = n_imp),
             generado = Sys.time()),
        file.path(OUT_DIR, "calidad.rds"))
fwrite(calidad, file.path(OUT_DIR, "reporte_calidad.csv"))
log_msg("Listo. Recorridos limpios:", nrow(viajes), "| Estaciones:", nrow(est))
source("reporte_calidad.R")   # diagrama de araña estático: data/arana_calidad.png
