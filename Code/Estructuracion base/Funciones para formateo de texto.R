# Convierte las columnas indicadas a texto para su presentación.
# Los porcentajes ya están en escala de 0 a 100 (12.5 se muestra como "12.5%").
formatear_df = function(df, columnas = character(), porcentaje = NULL, decimales = 2L) {
  if (!is.data.frame(df)) {
    stop("df debe ser un data.frame.", call. = FALSE)
  }
  if (!is.numeric(decimales) || length(decimales) != 1L || !is.null(dim(decimales)) ||
      !is.finite(decimales) || decimales < 0 || decimales != trunc(decimales)) {
    stop("decimales debe ser un entero mayor o igual a cero.", call. = FALSE)
  }
  
  nombres_validos = function(x) {
    is.character(x) && is.null(dim(x)) && !anyNA(x)
  }
  if (!nombres_validos(columnas)) {
    stop("columnas debe ser un vector de nombres sin NA.", call. = FALSE)
  }
  if (!is.null(porcentaje) && !nombres_validos(porcentaje)) {
    stop("porcentaje debe ser NULL o un vector de nombres sin NA.", call. = FALSE)
  }
  
  seleccion = union(columnas, porcentaje)
  faltantes = setdiff(seleccion, names(df))
  if (length(faltantes) > 0L) {
    stop("Columnas inexistentes: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }
  
  for (i in which(names(df) %in% seleccion)) {
    nombre = names(df)[i]
    x = df[[i]]
    if (!is.numeric(x) || !is.null(dim(x))) {
      stop("La columna '", nombre, "' debe ser un vector numérico.", call. = FALSE)
    }
    
    texto = rep(NA_character_, length(x))
    presentes = !is.na(x)
    if (any(presentes)) {
      valores = round(x[presentes], decimales)
      valores[valores == 0] = 0  # Evita mostrar -0 tras el redondeo.
      etiquetas = formatC(valores, format = "f", digits = decimales,
                          big.mark = ",", decimal.mark = ".",
                          drop0trailing = TRUE, preserve.width = "none")
      etiquetas = trimws(etiquetas)
      if (nombre %in% porcentaje) {
        etiquetas = paste0(etiquetas, "%")
      }
      texto[presentes] = etiquetas
    }
    df[[i]] = texto
  }
  df
}