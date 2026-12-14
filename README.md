# Segmentación de hogares bolivianos (EH 2025)
Proyecto final de Minería de Datos 1. Método: k-means. Flujo: CRISP-DM.

**Dashboard:** https://carloscalani-create.github.io/pobreza-bolivia-eh2025/

## Estructura
- `data/eh25.RData`: Encuesta de Hogares 2025 (INE)
- `01_modelo.R`: preparación, modelo y evaluación
- `dashboard.Rmd`: dashboard (genera `docs/index.html`)
- `informe.Rmd` y `referencias.bib`: informe
- `correr.R`: instala paquetes y genera todo

## Reproducir
Abrir R en la carpeta del proyecto y ejecutar `source("correr.R", encoding = "UTF-8")`.

## Uso de IA
Se usó Claude (Anthropic) para proponer el enfoque y redactar código, dashboard, README, referencias y borrador del informe.

## Publicar el dashboard
Subir todo a un repositorio público y activar Settings → Pages → Deploy from a branch → `main`, carpeta `/docs`. Luego reemplazar el enlace de arriba.
