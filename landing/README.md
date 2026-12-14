# Landing EcoBici BA 2024

Página de presentación (Astro, estática) de la app Shiny del proyecto. La app Shiny se sirve aparte.

```sh
npm install
npm run dev        # http://localhost:4321
npm run build      # genera dist/
```

- Las cifras y el diagrama de araña se leen de `src/data/resumen.json`, que `npm run dev` / `npm run build`
  copian desde `../data/resumen_landing.json` (lo genera `Rscript etl.R` o `Rscript reporte_calidad.R`).
  Versiona `src/data/resumen.json` para poder desplegar solo esta carpeta.
- La URL de los botones "Abrir la app" se define en `PUBLIC_SHINY_URL` (ver `.env.example`).
- Las capturas de `src/assets/capturas/` son pantallas reales de la app; Astro las convierte a WebP al compilar.
