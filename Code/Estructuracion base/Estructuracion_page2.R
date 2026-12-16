page2 = "Outputs/Hojas/Hoja 2.xlsx" |> 
  readxl::read_excel()

roberto = "Inputs/Page 2/Roberto viviendas.xlsx" |> 
  readxl::read_excel()


roberto = roberto |> 
  dplyr::select(
    CVEGEO, 
    `Total de viviendas particulares habitadas`,
    `Viviendas con necesidad de mejoramiento`,
    `Porcentaje de viviendas en rezago habitacional`,
    `Promedio de ocupantes por vivienda`,
    `Porcentaje de viviendas con hacinamiento`,
    `Viviendas con necesidad de sustitución`,
    `Viviendas con necesidad de ampliación`
  )

roberto = roberto |> 
  dplyr::left_join(
    y = page2,
    by = "CVEGEO"
  )


hoja2 = roberto

hoja2 = hoja2  |> 
  dplyr::select(-`NO APLICA`, -`TERCER NIVEL`, -`CLAVE DEL MUNICIPIO`)


columnas = hoja2 |>  names()

columnas_porcentaje = grep(pattern = "Porcentaje|%", x = columnas, value = T)

columnas_normal = c(
  "Total de viviendas particulares habitadas",
  "Viviendas con necesidad de mejoramiento",
  "Promedio de ocupantes por vivienda",
  "Viviendas con necesidad de sustitución",
  "Viviendas con necesidad de ampliación",
  "Población afiliada a servicios de salud",
  "PRIMER NIVEL",
  "SEGUNDO NIVEL",
  "Personal Medico Total",
  "IMSS",
  "ISSSTE",
  "PEMEX",
  "IMSS.BIENESTAR",
  "SSA",
  "DIF",
  "camas",
  "Ingreso Corriente Promedio Trimestral por Hogar 2024",
  "Carencia por acceso a la seguridad social Personas 2020",
  "Carencia por acceso a la alimentación Personas 2020",
  "Pobreza Personas 2020",
  "Pobreza extrema Personas 2020",
  "Vulnerables por ingreso Personas 2020"
)




hoja2 = hoja2 |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(c(columnas_normal, columnas_porcentaje)),
      .fns = ~ .x |>  as.numeric()
    )
  )


hoja2 = hoja2 |> 
  dplyr::mutate(
    `Porcentaje de viviendas en rezago habitacional` = `Porcentaje de viviendas en rezago habitacional`*100,
    `Porcentaje de viviendas con hacinamiento` = `Porcentaje de viviendas con hacinamiento`*100
  )

hoja1 = "Outputs/Hojas/Hoja 1.xlsx" |>  readxl::read_excel() 

hoja1 = hoja1 |> 
  dplyr::select(CVEGEO, NOMGEO)


hoja2 = hoja2 |> 
  dplyr::left_join(
    y = hoja1,
    by = "CVEGEO"
  ) |> 
  dplyr::relocate(NOMGEO, .after = CVEGEO)

source("Code/Estructuracion base/Funciones para formateo de texto.R")


hoja2 = formatear_df(
  df = hoja2, 
  columnas = columnas_normal, 
  porcentaje = columnas_porcentaje
  )


hoja2 = hoja2 |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::everything(),
      .fns = ~ tidyr::replace_na(as.character(.x), "Sin dato")
    )
  )


hoja2 |>  openxlsx::write.xlsx("Outputs/Hojas_canva/Hoja 2.xlsx")
