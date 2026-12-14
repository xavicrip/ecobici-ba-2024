# =============================================================================
# Diagrama de araña estático de la calidad de datos (antes vs. después del ETL)
# Lee data/calidad.rds (generado por etl.R) y escribe data/arana_calidad.png
# Uso: Rscript reporte_calidad.R      (etl.R lo ejecuta al final automáticamente)
# =============================================================================
suppressMessages(library(data.table))

cal <- readRDS("data/calidad.rds")

arana_png <- function(ejes, antes, despues, titulo, rmin) {
  n   <- length(ejes)
  ang <- pi / 2 - 2 * pi * (seq_len(n) - 1) / n           # primer eje arriba, sentido horario
  esc <- function(v) (pmax(v, rmin) - rmin) / (100 - rmin) # radio 0..1
  xy  <- function(v) cbind(esc(v) * cos(ang), esc(v) * sin(ang))

  plot.new(); plot.window(xlim = c(-1.6, 1.6), ylim = c(-1.45, 1.45), asp = 1)
  niveles <- pretty(c(rmin, 100), 4); niveles <- niveles[niveles >= rmin & niveles <= 100]
  for (lv in niveles) {
    r <- esc(lv); polygon(r * cos(ang), r * sin(ang), border = "grey80")
    text(0, r, sprintf("%s%%", format(lv, decimal.mark = ",")), cex = 0.6, col = "grey45", pos = 4)
  }
  segments(0, 0, cos(ang), sin(ang), col = "grey80")
  # Etiquetas alineadas hacia afuera (izquierda/derecha según el lado) para no pisar el polígono
  hadj <- ifelse(abs(cos(ang)) < 0.1, 0.5, ifelse(cos(ang) > 0, 0, 1))
  vadj <- ifelse(abs(sin(ang)) < 0.1, 0.5, ifelse(sin(ang) > 0, 0, 1))
  for (i in seq_len(n)) text(1.07 * cos(ang[i]), 1.07 * sin(ang[i]), ejes[i], adj = c(hadj[i], vadj[i]),
                             cex = if (n > 8) 0.62 else 0.85, xpd = TRUE)

  a <- xy(antes); d <- xy(despues)
  polygon(a, col = adjustcolor("#e76f51", 0.25), border = "#e76f51", lwd = 2)
  polygon(d, col = adjustcolor("#0F7B5F", 0.25), border = "#0F7B5F", lwd = 2)
  points(a, pch = 19, col = "#e76f51", cex = 0.8); points(d, pch = 19, col = "#0F7B5F", cex = 0.8)
  title(titulo, cex.main = 1)
}

r <- cal$resumen
q <- copy(cal$reglas)[, eje := sprintf("%s %d", substr(dimension, 1, 4), seq_len(.N)), by = dimension]
rmin <- max(0, floor(min(r$antes, r$despues, q$antes, q$despues)) - 1)

png("data/arana_calidad.png", width = 2000, height = 1050, res = 160)
par(mfrow = c(1, 2), mar = c(3, 1, 3, 1), oma = c(2.5, 0, 2, 0))
pct2 <- function(x) sub(".", ",", sprintf("%.2f%%", x), fixed = TRUE)
arana_png(sprintf("%s\n%s → %s", r$dimension, pct2(r$antes), pct2(r$despues)),
          r$antes, r$despues, "Por dimensión", rmin)
arana_png(q$eje, q$antes, q$despues, "Por regla (ver data/reporte_calidad.csv)", rmin)
mtext("Calidad de datos EcoBici BA 2024 — antes vs. después del ETL", outer = TRUE, font = 2, cex = 1.2)
par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot.new()
legend("bottom", c("Antes del ETL", "Después del ETL"), fill = adjustcolor(c("#e76f51", "#0F7B5F"), 0.4),
       border = c("#e76f51", "#0F7B5F"), horiz = TRUE, bty = "n", cex = 0.9,
       title = sprintf("Escala radial ampliada: %d%%–100%%", rmin))
invisible(dev.off())
cat("Escrito data/arana_calidad.png\n")

# Resumen en JSON para la landing (Astro lo lee al compilar: landing/src/pages/index.astro)
jsonlite::write_json(
  list(n = cal$n, resumen = cal$resumen, reglas = cal$reglas, traza = cal$traza,
       generado = format(cal$generado, "%Y-%m-%d")),
  "data/resumen_landing.json", auto_unbox = TRUE, pretty = TRUE, digits = NA)
cat("Escrito data/resumen_landing.json\n")
