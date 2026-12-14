// Copia el resumen generado por el ETL (../data/resumen_landing.json) a src/data/.
// Se ejecuta antes de `dev` y `build`. Si el ETL no se ha corrido en esta máquina
// (p. ej. en un despliegue que solo contiene landing/), se usa la copia ya versionada.
import { copyFileSync, existsSync } from "node:fs";
import { fileURLToPath } from "node:url";

const origen = fileURLToPath(new URL("../../data/resumen_landing.json", import.meta.url));
const destino = fileURLToPath(new URL("../src/data/resumen.json", import.meta.url));

if (existsSync(origen)) {
  copyFileSync(origen, destino);
  console.log("[sync-datos] resumen del ETL copiado a src/data/resumen.json");
} else if (existsSync(destino)) {
  console.log("[sync-datos] sin ../data/resumen_landing.json; se usa la copia existente");
} else {
  console.error("[sync-datos] falta el resumen: ejecuta `Rscript etl.R` en la raíz del proyecto");
  process.exit(1);
}
