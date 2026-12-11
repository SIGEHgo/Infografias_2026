# piramides = "Outputs/Hojas/Hoja 1 Piramides.xlsx" |> 
#   readxl::read_excel()
# 
# piramides |>  openxlsx::write.xlsx("../../../../Piramides.xlsx")


datos = "Outputs/Hojas/Hoja 1.xlsx" |>  
  readxl::read_excel()

datos = datos |> 
  dplyr::select(
    CVEGEO, 
    NOMGEO,
    superficie_km2,
    densidad_hab_km2,
    locs_Urbana,
    locs_Rural,
    POBTOT,
    porcentaje_POBTOT,
    pob_urbana,
    porcentaje_pob_urbana,
    pob_rural,
    porcentaje_pob_rural,
    Mujeres,
    `Porcentaje de la Población Mujeres`,
    Hombres,
    `Porcentaje de la Población Hombres`,
    `Población Infantil 0-14`,
    `Población Juvenil 15-29`,
    `Población de 60 y más`,
    `Población Mayor de 18`,
    `Población de 3 años y más que habla lengua indígena`,
    `Porcentaje de población de 3 años y más que habla lengua indígena`,
    `Población que se considera indígena`,
    `Porcentaje de población que se considera indígena`,
    POB_NAC_OTRO_PAIS,
    PORC_POB_NAC_OTRO_PAIS,
    PRINCIPAL_ENTIDAD_DESCRIPCION_1:PRINCIPAL_ENTIDAD_VALOR_3,
    ind_int_migrat_2020,
    gra_int_migrat_2020,
    TASA_NATALIDAD,
    TASA_MORT,
    TASA_CRECI_NAT,
    tasa_fecundidad,
    TCT,
    `Población con discapacidad`,
     `Población con algún problema o condición mental`
    )


datos = datos |> 
  dplyr::rename(
    `Superficie territorial (km2)` = superficie_km2,
    `Densidad de población (habitantes por km2)` = densidad_hab_km2,
    `Número de localidades urbanas` = locs_Urbana,
    `Número de localidades rurales` = locs_Rural,
    `Población total` = POBTOT,
    `Porcentaje de la población total` = porcentaje_POBTOT,
    `Población urbana` = pob_urbana,
    `Porcentaje de población urbana` = porcentaje_pob_urbana,
    `Población rural` = pob_rural,
    `Porcentaje de población rural` = porcentaje_pob_rural,
    `Población femenina` = Mujeres,
    `Porcentaje de población femenina` = `Porcentaje de la Población Mujeres`,
    `Población masculina` = Hombres,
    `Porcentaje de población masculina` = `Porcentaje de la Población Hombres`,
    `Población infantil de 0 a 14 años` = `Población Infantil 0-14`,
    `Población joven de 15 a 29 años` = `Población Juvenil 15-29`,
    `Población adulta mayor de 60 años y más` = `Población de 60 y más`,
    `Población mayor de 18 años` = `Población Mayor de 18`,
    `Población de 3 años y más hablante de alguna lengua indígena` = `Población de 3 años y más que habla lengua indígena`,
    `Porcentaje de población de 3 años y más hablante de alguna lengua indígena` = `Porcentaje de población de 3 años y más que habla lengua indígena`,
    `Población que se autoadscribe como indígena` = `Población que se considera indígena`,
    `Porcentaje de población que se autoadscribe como indígena` = `Porcentaje de población que se considera indígena`,
    `Población nacida en otro país` = POB_NAC_OTRO_PAIS,
    `Porcentaje de población nacida en otro país` = PORC_POB_NAC_OTRO_PAIS,
    `Primera entidad federativa principal` = PRINCIPAL_ENTIDAD_DESCRIPCION_1,
    `Valor correspondiente a la primera entidad federativa principal` = PRINCIPAL_ENTIDAD_VALOR_1,
    `Segunda entidad federativa principal` = PRINCIPAL_ENTIDAD_DESCRIPCION_2,
    `Valor correspondiente a la segunda entidad federativa principal` = PRINCIPAL_ENTIDAD_VALOR_2,
    `Tercera entidad federativa principal` = PRINCIPAL_ENTIDAD_DESCRIPCION_3,
    `Valor correspondiente a la tercera entidad federativa principal` = PRINCIPAL_ENTIDAD_VALOR_3,
    `Índice de intensidad migratoria 2020` = ind_int_migrat_2020,
    `Grado de intensidad migratoria 2020` = gra_int_migrat_2020,
    `Tasa de natalidad` = TASA_NATALIDAD,
    `Tasa de mortalidad` = TASA_MORT,
    `Tasa de crecimiento natural de la población` = TASA_CRECI_NAT,
    `Tasa de fecundidad` = tasa_fecundidad,
    `Tasa de crecimiento total de la población` = TCT,
    `Población con discapacidad` = `Población con discapacidad`,
    `Población con algún problema o condición mental` = `Población con algún problema o condición mental`
  )



datos = datos |>
  dplyr::mutate(
    dplyr::across(
      .cols = `Población infantil de 0 a 14 años`:`Población mayor de 18 años`,
      .fns = ~ (.x / `Población total`) * 100,
      .names = "Porcentaje de {.col |> stringr::str_to_lower()}"
    )
  )



datos |>  names() = datos |>  names() |>  stringr::str_squish()

datos = datos |> 
  dplyr::relocate(
    `Porcentaje de población infantil de 0 a 14 años`:`Porcentaje de población mayor de 18 años`, .after = `Población mayor de 18 años`
  )

datos = datos |> 
  dplyr::mutate(
    `Número de localidades` = `Número de localidades urbanas` + `Número de localidades rurales`
  ) |> 
  dplyr::relocate(`Número de localidades`, .before = `Número de localidades urbanas`) |> 
  dplyr::mutate(
    `Porcentaje de población femenina` = `Porcentaje de población femenina`*100,
    `Porcentaje de población masculina` = `Porcentaje de población masculina`*100
  )




source("Code/Estructuracion base/Funciones para formateo de texto.R")

columnas = datos |>  names()

columnas_porcentaje = grep("porcentaje", columnas, value = T, ignore.case = T)

columnas_porcentaje = columnas_porcentaje[-which(
  columnas_porcentaje %in% 
    c("Porcentaje de la población total",
      "Porcentaje de población urbana",
      "Porcentaje de población rural")
  )]

columnas_formato = columnas[-which(
  columnas %in% 
    c("CVEGEO",
      "NOMGEO",
      "Porcentaje de la población total",
      "Porcentaje de población urbana",
      "Porcentaje de población rural",
      columnas_porcentaje,
      "Primera entidad federativa principal",
      "Segunda entidad federativa principal",
      "Tercera entidad federativa principal",
      "Valor correspondiente a la primera entidad federativa principal",
      "Valor correspondiente a la segunda entidad federativa principal",
      "Valor correspondiente a la tercera entidad federativa principal",
      "Grado de intensidad migratoria 2020"
    )
)]


datos = datos |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(c(columnas_porcentaje, columnas_formato)),
      .fns = ~ .x |>  as.numeric()
    )
  )


columnas_tasa = grep("tasa", columnas, value = T, ignore.case = T)

datos = datos |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(columnas_tasa),
      .fns = ~ dplyr::if_else(condition = .x == 0, true = NA, false = .x)
    )
  )


datos = datos |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(c("Población de 3 años y más hablante de alguna lengua indígena", "Población que se autoadscribe como indígena")),
      .fns = ~ .x |>  round(digits = 0)
    )
  )



#### Comienzo del formateado ####


datos = formatear_df(
  df = datos,
  porcentaje = columnas_porcentaje,
  columnas = columnas_formato
)


datos = datos |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::everything(),
      .fns = ~ tidyr::replace_na(as.character(.x), "Sin dato")
    )
  )


datos = datos |> 
  dplyr::mutate(
    dplyr::across(
      .cols = c(`Primera entidad federativa principal`, `Segunda entidad federativa principal`, `Tercera entidad federativa principal`),
      .fns = ~ dplyr::if_else(condition = .x == "Veracruz de Ignacio de la Llave", true = "Veracruz", false = .x)
    )
  )


source("Code/Page 3/Excel to Image.R")

excel = imagenes_a_excel(carpeta = "Outputs/Hojas/Graficos/Hoja 1/")

df_excel = openxlsx::readWorkbook(
  xlsxFile = excel,
  sheet = "Hoja 1",
  skipEmptyCols = FALSE
) |> 
  dplyr::left_join(datos, by = "CVEGEO")


openxlsx::writeData(
  wb = excel,
  sheet = "Hoja 1",
  x = df_excel
)


excel |>  openxlsx::saveWorkbook(file = "Outputs/Hojas_canva/Hoja 1.xlsx", overwrite = T)
