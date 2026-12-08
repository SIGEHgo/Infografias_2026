# Carga datos de la EIC y función que extrae col por municipio ------------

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

# Educación ---------------------------------------------------------------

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

##Población Analfabeta extraido de la EIC --------------------------------

pob_analfabeta = extrae_inf_por_municipio(
  columnas = c("P_15YMAS","PCN_P15YM_AN"))
pob_analfabeta = pob_analfabeta |> 
  dplyr::mutate(
    `Porcentaje de población de 15 años y más analfabeta` = 
      suppressWarnings(as.numeric(`Porcentaje de población de 15 años y más analfabeta`))) |>
  dplyr::summarise(t_analfabeta = `Porcentaje de población de 15 años y más analfabeta`*
                     `Población de 15 años y más`/100,.by = CVEGEO)

## Promedio de Escolaridad -------------------------------------------------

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

## Rezago Educativo --------------------------------------------------------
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

# Economía ----------------------------------------------------------------

economia = extrae_inf_por_municipio(columnas = c(
  "P_12YMAS",
  "PCN_PEA_F",
  "PCN_PEA_M",
  "PCN_PEA",
  "POCUPADA",
  "PCN_POCUPADA_F",
  "PCN_POCUPADA_M",
  "PCN_PDESOCUP",
  "PCN_POCUP_ENT"))

## Población Ocupada -------------------------------------------------------

economia = economia |>
  dplyr::mutate(
    dplyr::across(dplyr::contains("Porcentaje"),
                  ~ suppressWarnings(as.numeric(.x))),
    POCUPADA_TOTAL = suppressWarnings(as.numeric(
      `Población de 12 años y más económicamente activa ocupada`
    )),
    PDESOCUP = `Población de 12 años y más`*
      `Porcentaje de población de 12 años y más económicamente activa desocupada`/100,
    PEA = `Población de 12 años y más` *
      `Porcentaje de población de 12 años y más económicamente activa` / 100,
    PEA_F = PEA *
      `Porcentaje de mujeres de 12 años y más económicamente activas respecto a la población de 12 años y más económicamente activa` / 100,
    PEA_M = PEA*
      `Porcentaje de hombres de 12 años y más económicamente activos respecto a la población de 12 años y más económicamente activa`/100,
    POCUPADA_F = PEA_F *
      `Porcentaje de mujeres de 12 años y más económicamente activas ocupadas` / 100,
    POCUPADA_M = PEA_M *
      `Porcentaje de hombres de 12 años y más económicamente activos ocupados` / 100,
    POCUP_ENT = `Población de 12 años y más`*
      `Porcentaje de población ocupada de 12 años y más que trabaja en la misma entidad`/100,
    PEA_FORMAT = paste0(formatC(big.mark = ",",format = "d",x = PEA)," (",`Porcentaje de población de 12 años y más económicamente activa`, "%)"),
    POCUPADA_FORMAT = paste0(formatC(big.mark = ",",format = "d",x = POCUPADA_F)," (",`Porcentaje de mujeres de 12 años y más económicamente activas ocupadas`, "%)"),
    POCUPADA_M_FORMAT = paste0(formatC(big.mark = ",",format = "d",x = POCUPADA_M)," (",`Porcentaje de hombres de 12 años y más económicamente activos ocupados`, "%)"),
    POCUPADA_TOTAL_FORMAT = paste0(formatC(big.mark = ",",format = "d",x = POCUPADA_TOTAL)," (",formatC(100*POCUPADA_TOTAL/`Población de 12 años y más`,format = "f",digits = 2), "%)"),
    PDESOCUP_FORMAT = paste0(formatC(big.mark = ",",format = "d",x = PDESOCUP)," (",`Porcentaje de población de 12 años y más económicamente activa desocupada`, "%)"),
    POCUP_ENT_FORMAT = paste0(formatC(big.mark = ",",format = "d",x = POCUP_ENT)," (",`Porcentaje de población ocupada de 12 años y más que trabaja en la misma entidad`, "%)")) |> 
  dplyr::select(
      -`Población de 12 años y más`,
      -`Porcentaje de mujeres de 12 años y más económicamente activas respecto a la población de 12 años y más económicamente activa`,
      -`Porcentaje de hombres de 12 años y más económicamente activos respecto a la población de 12 años y más económicamente activa`,
      -PEA_F,
      -PEA_M)

## Remesas -----------------------------------------------------------------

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
  dplyr::select(-Municipio) |> 
  dplyr::mutate(Porcentaje_remesas = 100*Ingresos_Remesas/sum(Ingresos_Remesas))

## Sectores Economicos -----------------------------------------------------

sectores_economic = readxl::read_excel("Examples/Infografia Enero 2026/Infografias Base Enero 2026.xlsx") 
sectores_economic = sectores_economic |> 
  dplyr::select(CVE_MUN,dplyr::contains("Trabajadores"),`Unidades Económicas`,
    `Unidades Económicas Producción bruta total (millones de pesos)`) |> 
  dplyr::select(-`Numero de Trabajadores`) |> 
  dplyr::rename(CVEGEO = CVE_MUN)

# Generar la pagina 4 de la infografía -----------------------------------------------------

INF_PAGE4 = economia |> 
  dplyr::left_join(remesas, by = dplyr::join_by(CVEGEO)) |>  
  dplyr::left_join(sectores_economic, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::left_join(movilidad |> dplyr::select(-Municipio), by = dplyr::join_by(CVEGEO)) |>  
  dplyr::left_join(vias_comunicacion |> dplyr::select(-Municipio), by = dplyr::join_by(CVEGEO)) |> 
  dplyr::left_join(educacion |> dplyr::select(-dplyr::contains("-"),-`anio pub`,-`anio rev`,-mes), by = dplyr::join_by(CVEGEO)) |> 
  dplyr::relocate(Municipio,.after = CVEGEO)

INF_PAGE4 |> writexl::write_xlsx("Outputs/Page 4/Pagina4.xlsx")

