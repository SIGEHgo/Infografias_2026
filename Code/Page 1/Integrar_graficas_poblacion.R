library(openxlsx)
library(dplyr)

# 1. Definir la carpeta donde están los PNG
carpeta_imgs <- "../pobliacion_2026_EIC/piramides_mun"

# 2. Obtener la lista de todas las imágenes
archivos <- list.files(carpeta_imgs, pattern = "\\.png$", full.names = TRUE)

# 3. Extraer la clave numérica del nombre del archivo
cves_numericas <- as.numeric(gsub("^([0-9]+).*", "\\1", basename(archivos)))

# 4. Reconstruir las claves como texto con 3 dígitos (ej. 1 -> "13001")
cves_texto <- sprintf("13%03d", cves_numericas)

# 5. Ordenar archivos y claves
orden <- order(cves_numericas)
archivos <- archivos[orden]
cves_texto <- cves_texto[orden]

# 6. Crear el data.frame base y unir con INF_DEMOGRAF
datos_excel <- data.frame(
  CVEGEO = cves_texto,
  ruta_imagen = archivos,
  stringsAsFactors = FALSE
) |>
  dplyr::left_join(INF_DEMOGRAF, by = dplyr::join_by(CVEGEO))

# 7. Construcción del Excel -----------------------------------------------

wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Piramides")

# --- Columna A: CVEGEO ---
openxlsx::writeData(wb, "Piramides",
                    datos_excel[, "CVEGEO", drop = FALSE],
                    startCol = 1)

# --- Columna B: encabezado de imágenes ---
openxlsx::writeData(wb, "Piramides", "Piramides",
                    startCol = 2, startRow = 1)

# --- Columnas C en adelante: datos de INF_DEMOGRAF ---
# Excluimos ruta_imagen (solo para insertar fotos) y CVEGEO (ya está en A)
cols_datos <- setdiff(names(datos_excel), c("ruta_imagen", "CVEGEO"))

openxlsx::writeData(
  wb, "Piramides",
  datos_excel[, cols_datos, drop = FALSE],
  startCol = 3,
  startRow = 1,
  colNames = TRUE
)

# 8. Estilos --------------------------------------------------------------

# Formato texto para CVEGEO (para que Excel no quite los ceros)
estilo_texto <- openxlsx::createStyle(numFmt = "@")
openxlsx::addStyle(wb, sheet = "Piramides", style = estilo_texto,
                   rows = 2:(nrow(datos_excel) + 1), cols = 1)

# Encabezados en negritas para todas las columnas (A hasta la última de datos)
estilo_header <- openxlsx::createStyle(textDecoration = "bold")
ultima_col <- 2 + length(cols_datos)
openxlsx::addStyle(wb, sheet = "Piramides", style = estilo_header,
                   rows = 1, cols = 1:ultima_col)

# 9. Anchos y alturas -----------------------------------------------------

openxlsx::setColWidths(wb, "Piramides", cols = 1, widths = 15)
openxlsx::setColWidths(wb, "Piramides", cols = 2, widths = 35)  # imágenes
openxlsx::setColWidths(wb, "Piramides",
                       cols = 3:ultima_col, widths = "auto")

openxlsx::setRowHeights(wb, "Piramides",
                        rows = 2:(nrow(datos_excel) + 1),
                        heights = 200)

# 10. Insertar las imágenes ----------------------------------------------

for (i in seq_len(nrow(datos_excel))) {
  openxlsx::insertImage(
    wb       = wb,
    sheet    = "Piramides",
    file     = datos_excel$ruta_imagen[i],
    startRow = i + 1,
    startCol = 2,
    width    = 3,
    height   = 2.5,
    units    = "in",
    dpi      = 300
  )
  if (i %% 10 == 0) message("Insertadas ", i, " imágenes de ", nrow(datos_excel))
}

# 11. Guardar -------------------------------------------------------------

openxlsx::saveWorkbook(wb, "Outputs/Page 1/piramides_canva.xlsx", overwrite = TRUE)