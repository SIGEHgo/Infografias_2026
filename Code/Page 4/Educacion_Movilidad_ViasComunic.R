# Educacion por municipio -------------------------------------------------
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

educacion = readxl::read_excel("Inputs/Page 4/BD_Educacion_2025_2026.xlsx")
educacion = educacion |> 
  dplyr::mutate(cve_mun = ifelse(!is.na(cve_mun),paste0(13, cve_mun),cve_mun)) |> 
  dplyr::rename(CVEGEO = cve_mun, Municipio = nom_mun) |> 
  dplyr::select(
    -t_plant,
    -dplyr::matches("_hom|_muj|_esc|_cap_trab"),
    dplyr::any_of(c("t_esc", ""))) |> 
  dplyr::relocate(t_esc, .after = Municipio)

## Cobertura por municipio a partir de la EIC y datos de inicio de  --------
micro_eic2025 = "../pobliacion_2026_EIC/dat/eic_micro_municipio.csv" |> read.csv()
micro_eic2025 = micro_eic2025[,-1]
micro_eic2025 = micro_eic2025 |>  dplyr::mutate(SEXO = dplyr::case_when(
  SEXO == 1 ~ "hombres",
  SEXO == 3 ~ "mujeres")) 

niveles_edu = c(
  "3-5 Preescolar",
  "6-11 Primaria",
  "12-14 Secundaria",
  "15-17 Media superior",
  "18-22 Superior"
)

pob_escolar = micro_eic2025 |>
  dplyr::filter(EDAD >= 3, EDAD <= 22) |>
  dplyr::mutate(
    grupo_edu = cut(
      EDAD,
      breaks = c(3, 6, 12, 15, 18, 23),
      right  = FALSE,
      labels = niveles_edu
    )
  ) |>
  dplyr::group_by(CVE_MUN, grupo_edu, .drop = FALSE) |>
  dplyr::summarise(pob = sum(FACTOR, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(
    CVEGEO = paste0("13", stringr::str_pad(CVE_MUN, width = 3, pad = "0"))
  ) |>
  dplyr::select(CVEGEO, grupo_edu, pob) |>
  tidyr::pivot_wider(
    names_from  = grupo_edu,
    values_from = pob,
    values_fill = 0
  ) |>
  dplyr::arrange(CVEGEO)

#Población Analfabeta extraido de la EIC 
pob_analfabeta = extrae_inf_por_municipio(
  columnas = c("P_15YMAS","PCN_P15YM_AN"))
pob_analfabeta = pob_analfabeta |> 
  dplyr::mutate(
    `Porcentaje de población de 15 años y más analfabeta` = 
      suppressWarnings(as.numeric(`Porcentaje de población de 15 años y más analfabeta`))) |>
  dplyr::summarise(t_analfabeta = `Porcentaje de población de 15 años y más analfabeta`*
                     `Población de 15 años y más`/100,.by = CVEGEO)

# Promedio de Escolaridad -------------------------------------------------

prom_esc = extrae_inf_por_municipio(columnas = "GRAPROES")
prom_esc = prom_esc |>
  dplyr::mutate(dplyr::across(
    dplyr::matches("Grado promedio de escolaridad"),
    ~ suppressWarnings(as.numeric(.x)))) |> 
  dplyr::mutate(`Grado promedio de escolaridad Equivalencia` = dplyr::case_when(
    `Grado promedio de escolaridad de la población de 15 años y más` |>  floor() ==  6 ~ "6to grado de Primaria",
    `Grado promedio de escolaridad de la población de 15 años y más` |>  floor() ==  7 ~ "1er año de Secundaria",
    `Grado promedio de escolaridad de la población de 15 años y más` |>  floor() ==  8 ~ "2do año de Secundaria",
    `Grado promedio de escolaridad de la población de 15 años y más` |>  floor() ==  9 ~ "3er año de Secundaria",
    `Grado promedio de escolaridad de la población de 15 años y más` |>  floor() == 10 ~ "1er año de Preparatoria",
    `Grado promedio de escolaridad de la población de 15 años y más` |>  floor() == 11 ~ "2do año de Preparatoria",
    `Grado promedio de escolaridad de la población de 15 años y más` |>  floor() == 12 ~ "3er año de Preparatoria",
    T ~ `Grado promedio de escolaridad de la población de 15 años y más` |>  as.character()
  ))

# Rezago Educativo --------------------------------------------------------
rezago_edu = readxl::read_excel("Examples/Infografia Enero 2026/Infografias Base Enero 2026.xlsx")
rezago_edu = rezago_edu |> dplyr::select(CVE_MUN,`Rezago educativo Personas 2020`) |> dplyr::rename(CVEGEO = CVE_MUN)
educacion = educacion |> 
  dplyr::left_join(pob_escolar, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::mutate(
    cobert_preesc = t_alumn_preesc/`3-5 Preescolar`,
    cobert_prim = t_alumn_prim/`6-11 Primaria` ,
    cobert_sec = t_alumn_sec/`12-14 Secundaria`,
    cobert_med_sup = t_alumn_med_sup/`15-17 Media superior`,
    cobert_educ_sup = t_alumn_educ_sup/`18-22 Superior`) |> 
  dplyr::left_join(pob_analfabeta, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::left_join(prom_esc , by = dplyr::join_by(CVEGEO))|> 
  dplyr::left_join(rezago_edu , by = dplyr::join_by(CVEGEO))
  
# Vias de Comunicación ----------------------------------------------------

vias_comunicacion = readxl::read_excel("Inputs/Page 4/BD_INFOGRAFIA.xlsx")
vias_comunicacion = vias_comunicacion |> 
  dplyr::left_join(educacion |> dplyr::select(CVEGEO,Municipio),
                    by = dplyr::join_by(Municipio)) |>  
  dplyr::relocate(CVEGEO)

# Movilidad (Veiculos) ----------------------------------------------------

movilidad = readxl::read_excel("Inputs/Page 4/BD_INFOGRAFIA.xlsx",sheet = 2)
movilidad = movilidad |> 
  dplyr::left_join(educacion |> dplyr::select(CVEGEO,Municipio),
                    by = dplyr::join_by(Municipio)) |>  
  dplyr::relocate(CVEGEO)
