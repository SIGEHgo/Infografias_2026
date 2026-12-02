# Poblacion Ocupada -------------------------------------------------------

source("../../Reutilizables/Postgres_BUIG/conexion_buig.R") ##No durará para siempre

eic_2025_h=DBI::dbReadTable(conn = buig,name = "encuesta_intercensal_2025")
eic_2025_h=eic_2025_h |> 
  dplyr::mutate(CVEGEO=substr(CVEGEO,1,5))
dicc_eic_2025=get_col_descriptions(connection = buig,table_name = "encuesta_intercensal_2025")

extrae_inf_por_municipio = function(
    columnas,
    datos_base = eic_2025_h,
    diccionario_base = dicc_eic_2025
) {
  if (
    !is.character(columnas) ||
    length(columnas) == 0 ||
    anyNA(columnas) ||
    any(!nzchar(columnas))
  ) {
    stop("`columnas` debe ser un vector de nombres de columnas no vacío.")
  }
  
  if (anyDuplicated(columnas)) {
    stop("`columnas` no debe contener nombres repetidos.")
  }
  
  columnas_datos = c("CVEGEO", columnas)
  columnas_faltantes = setdiff(columnas_datos, names(datos_base))
  
  if (length(columnas_faltantes) > 0) {
    stop(
      "No se encontraron en `datos` estas columnas: ",
      paste(columnas_faltantes, collapse = ", ")
    )
  }
  
  columnas_diccionario = c("column_name", "column_description")
  if (!all(columnas_diccionario %in% names(diccionario_base))) {
    stop("`diccionario` debe contener `column_name` y `column_description`.")
  }
  
  datos_apartado = datos_base |> 
    dplyr::select(CVEGEO, dplyr::all_of(columnas))
  
  diccionario_seleccionado = diccionario_base |> 
    dplyr::filter(column_name %in% columnas)
  
  nombres_diccionario = as.character(diccionario_seleccionado$column_name)
  if (anyDuplicated(nombres_diccionario)) {
    stop("El diccionario contiene más de una descripción para alguna columna solicitada.")
  }
  
  columnas_sin_descripcion = setdiff(columnas, nombres_diccionario)
  if (length(columnas_sin_descripcion) > 0) {
    stop(
      "No se encontraron descripciones en el diccionario para: ",
      paste(columnas_sin_descripcion, collapse = ", ")
    )
  }
  
  diccionario_ordenado = diccionario_seleccionado[
    match(columnas, nombres_diccionario),
    ,
    drop = FALSE
  ]
  descripciones = as.character(diccionario_ordenado$column_description)
  
  if (anyNA(descripciones) || any(!nzchar(stringr::str_trim(descripciones)))) {
    stop("El diccionario contiene descripciones vacías para alguna columna solicitada.")
  }
  
  nombres_salida = c("CVEGEO", descripciones)
  if (anyDuplicated(nombres_salida)) {
    stop("Las descripciones deben ser únicas para evitar nombres de columna duplicados.")
  }
  
  names(datos_apartado) = nombres_salida
  
  datos_apartado |> 
    dplyr::mutate(
      CVEGEO = CVEGEO |> 
        as.character() |> 
        substr(start = 1, stop = 5) |> 
        stringr::str_squish()
    )
}

economia = extrae_inf_por_municipio(columnas = c(
  "P_12YMAS",
  "PCN_PEA_F",
  "PCN_PEA_M",
  "PCN_PEA",
  "POCUPADA",
  "PCN_POCUPADA_F",
  "PCN_POCUPADA_M",
  "PCN_PDESOCUP",
  "PCN_POCUP_ENT"
))

economia |> suppressWarnings(as.numeric()) |> 
  dplyr::summarise(
    PEA = `Población de 12 años y más`*`Porcentaje de población de 12 años y más económicamente activa`*100,
    PEA_F = `Población de 12 años y más`*`Porcentaje de hombres de 12 años y más económicamente activos respecto a la población de 12 años y más económicamente activa`*100
                   ,by = CVEGEO)
# Remesas -----------------------------------------------------------------
remesas = readxl::read_excel("Inputs/Page 4/remesas2025.xlsx") |> na.omit()

# Limpiar todas las celdas de texto del renglón 1
remesas[1, ] = remesas[1, ] |>
  dplyr::mutate(dplyr::across(
    dplyr::where(is.character),
    ~ stringr::str_trim(stringr::str_remove(.x, "^Ingresos por Remesas, Distribución por Municipio, Hidalgo,"))
  ))

remesas = remesas |> dplyr::slice(1,8:11) |> 
  dplyr::select(-`Banco de México`) #Elimino columna con fechas no utiles y selecciono renglones de ingresos

remesas = tibble::tibble(
  Municipio = remesas[1, -1] |> as.character() |> stringr::str_trim(),
  Ingresos_Remesas  = unname(colSums(
    remesas[-1, -1] |> 
      dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric)),
    na.rm = TRUE)
    )
)

remesas = remesas |> 
  dplyr::left_join(eic_2025_h |> dplyr::select(CVEGEO,NOM_MUN),
                   by = c("Municipio"="NOM_MUN")) |> 
  dplyr::relocate(CVEGEO) |>
  dplyr::select(-Municipio)

# Sectores Economicos -----------------------------------------------------
sectores_economic = readxl::read_excel("Infografias Base Enero 2026.xlsx") 
sectores_economic |> 
  dplyr::select(
    CVE_MUN,dplyr::contains("Trabajadores")) |> names()# Pagina 4 infografia -----------------------------------------------------

