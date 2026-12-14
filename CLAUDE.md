# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Proyecto

Proyecto académico (UTPL): app **Shiny** (R) que recrea el uso de **EcoBici Buenos Aires 2024**. No es un repositorio git. Paquetes: `shiny bslib leaflet data.table plotly DT sf httr2` (no hay `renv`).

## Comandos

```sh
Rscript etl.R                                          # ~2–3 min; regenera data/*.rds, data/reporte_calidad.csv y data/arana_calidad.png
Rscript reporte_calidad.R                              # regenera data/arana_calidad.png y data/resumen_landing.json desde data/calidad.rds
Rscript -e 'shiny::runApp(".", launch.browser = TRUE)' # requiere data/ generado
```

Landing (Astro, en `landing/`): `cd landing && npm run dev` (o `npm run build`). Antes de cada `dev`/`build` el script `scripts/sync-datos.mjs` copia `data/resumen_landing.json` a `landing/src/data/resumen.json`; la URL de la app se define en `PUBLIC_SHINY_URL` (`landing/.env`). Para que los botones funcionen en local, levanta Shiny en http://127.0.0.1:4039: `Rscript -e 'shiny::runApp(".", host = "127.0.0.1", port = 4039)'`.

Prueba headless de la lógica del servidor: `shiny::testServer(shinyAppFile("app.R"), { session$setInputs(...); ... })`.

## Arquitectura

- **`etl.R`** — pipeline en dos fases separadas por la misma función `medir_calidad()`: tipa los CSV (texto → tipos, valores no parseables → NA), mide calidad **antes**, limpia, mide **después**. Cada regla devuelve `valor` (% que cumple), `evaluados` y `fallas`; la puntuación por dimensión (Completitud, Unicidad, Temporalidad, Veracidad, Precisión, Consistencia) es el promedio de sus reglas. Los umbrales están como constantes al inicio del script. Las coordenadas y nombres de estación se reemplazan por un **catálogo canónico** (valor más frecuente por `id`). La duración se recalcula desde las marcas de tiempo. Los recorridos sin género se completan desde el maestro de usuarios; si no está, se descartan.
- **`data/`** (generado, no editar a mano): `viajes.rds` (data.table limpio con `fecha`/`hora` precalculadas, keyed por `fecha`), `estaciones.rds`, `usuarios.rds`, `calidad.rds` (lista: `reglas`, `resumen`, `traza` de filas eliminadas por paso, `n`).
- **`app.R`** — carga los RDS una vez a nivel global (≈3,2 M filas en memoria). Pestañas: Mapa de uso (filtros compartidos con Estadísticas vía el reactive `filtrado()`, actualiza el mapa con `leafletProxy`), Ruta entre estaciones, Simulación de un día (bicis interpoladas en línea recta según el slider animado), Estadísticas, Calidad de datos (gráfico de araña plotly `scatterpolar`).
- **Mapas**: Leaflet con teselas OpenStreetMap/CartoDB (sin API key). Las rutas por calles se piden al OSRM público `routing.openstreetmap.de/routed-bike`; si falla se dibuja línea recta. Los flujos origen-destino del mapa principal son líneas rectas (`sf`).
- La tabla de usuarios solo contiene **altas de 2024**: muchos recorridos son de usuarios más antiguos, por eso la edad es NA en esos viajes y la integridad referencial viaje→usuario no es una regla de calidad.

## Datos

Ambos CSV vienen en UTF-8 **con BOM** (el primer nombre de columna puede leerse como `﻿id_...`; usa `encoding = "UTF-8-BOM"` / `fileEncoding` o limpia el nombre).

### `badata_ecobici_recorridos_realizados_2024.csv` (~800 MB, ~3,56 M filas)
Un recorrido por fila. Columnas: `id_recorrido, duracion_recorrido` (segundos), `fecha_origen_recorrido`, `id/nombre/direccion/long/lat_estacion_origen`, `fecha_destino_recorrido`, `id/nombre/direccion/long/lat_estacion_destino`, `id_usuario, modelo_bicicleta` (`FIT` / `ICONIC`), `genero` (`MALE` / `FEMALE` / `OTHER`, a veces vacío).

- Algunos campos de texto (nombres/direcciones de estación) van entre comillas y contienen comas: no lo parsees con `cut`/split ingenuo; usa un lector CSV real.
- `id_usuario` aparece como float (`992557.0`); conviértelo a entero antes de unir con la tabla de usuarios.
- Las filas **no** están ordenadas por fecha.
- Por su tamaño, no lo cargues completo dentro de la app Shiny en cada arranque: usa `data.table::fread`/`arrow`/`duckdb` y preagrega o guarda un formato columnar (Parquet/RDS) en un paso de preprocesamiento aparte. Para exploración rápida desde la shell, `head` sobre el archivo es suficiente.

### `usuarios_ecobici_2024.csv` (~197 K filas)
Columnas: `id_usuario, genero_usuario` (`MALE`/`FEMALE`/`OTHER`), `edad_usuario, fecha_alta, hora_alta` (fecha y hora de alta separadas).

### Relación
`recorridos.id_usuario` → `usuarios.id_usuario`. Los recorridos ya traen `genero`, pero la edad y la fecha de alta solo están en la tabla de usuarios.
