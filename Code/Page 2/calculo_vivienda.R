#Asume que se tiene el archivo que calcula el rezago habitacional replicando CONAVI (inputs)

source("../../Reutilizables/Postgres_BUIG/conexion_buig.R") ##No durará para siempre

eic_2025_h = DBI::dbReadTable(conn = buig,name = "encuesta_intercensal_2025")
eic_2025_h = eic_2025_h |> 
  dplyr::mutate(CVEGEO=substr(CVEGEO,1,5))
dicc_eic_2025 = get_col_descriptions(connection = buig,table_name = "encuesta_intercensal_2025")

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

viviendas = read.csv("Inputs/Page 2/rezago_habitacional_hidalgo_relativos.csv")
promedio_ocupantes = extrae_inf_por_municipio(columnas = c("PROM_OCUP")) 
viviendas = viviendas |> 
  dplyr::mutate( CVE_MUN = sprintf("13%03d", CVE_MUN)) |> 
  dplyr::rename(CVEGEO = CVE_MUN)|> 
  dplyr::left_join(promedio_ocupantes, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::select(CVEGEO,hacin_relativo,
                rezago_relativo,sustitucion,
                ampliacion_o_reemplazo,mejoramiento,FACTOR,
                `Promedio de ocupantes por vivienda`) |> 
  dplyr::rename(
    `Porcentaje de viviendas en rezago habitacional` = rezago_relativo,
    `Porcentaje de viviendas con hacinamiento` = hacin_relativo,
    `Viviendas con necesidad de sustitución` = sustitucion,
    `Viviendas con necesidad de ampliación` = ampliacion_o_reemplazo,
    `Viviendas con necesidad de mejoramiento` = mejoramiento, 
    `Total de viviendas particulares habitadas` = FACTOR
    )
viviendas |> writexl::write_xlsx("Outputs/Page 2/viviendas.xlsx")
