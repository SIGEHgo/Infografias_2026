#### Pagina 3 ####

#### Vivienda ####

  # vivienda = "Inputs/Page 2/rezago_habitacional_hidalgo_relativos.csv" |> 
  #   read.csv()
  # 
  # vivienda = vivienda |> 
  #   dplyr::


#### Seguridad ####




#### Secretariado ####

source("../../Importantes_documentos_usar/Conexion_Postgres_CITNOVA.R")

secretariado = DBI::dbReadTable(
  conn = buig, 
  name = "Incidencia del fuero común Secretariado Hidalgo 2025"
  )


secretariado = secretariado |> 
  dplyr::mutate(
    Tipo.de.delito = dplyr::if_else(
      condition = Tipo.de.delito == "Robo",
      true = Subtipo.de.delito,
      false = Tipo.de.delito
    )
  )


secretariado = secretariado |> 
  dplyr::group_by(Cve..Municipio, Municipio, Tipo.de.delito) |> 
  dplyr::summarise(
    Total = Total |> sum(na.rm = T)
  ) |> 
  dplyr::ungroup()


secretariado = secretariado |> 
  tidyr::pivot_wider(
    names_from = Tipo.de.delito,
    values_from = Total
  )


secretariado = secretariado |> 
  dplyr::mutate(
    `Total de delitos` =  rowSums(dplyr::across(Aborto:`Violencia familiar`), na.rm = TRUE)
  ) |>  
  dplyr::relocate(`Total de delitos`, .after = Municipio)



secretariado = secretariado |> 
  dplyr::relocate(Homicidio, .after = `Total de delitos`) |> 
  dplyr::relocate(Secuestro, .after = Homicidio) |> 
  dplyr::relocate(Lesiones, .after = Secuestro) |> 
  dplyr::relocate(Extorsión, .after = Lesiones) |> 
  dplyr::relocate(Feminicidio, .after = Extorsión) |> 
  dplyr::relocate(Narcomenudeo, .after = Feminicidio) |> 
  dplyr::relocate(`Robo a casa habitación`, .after = Narcomenudeo) |> 
  dplyr::relocate(`Robo de vehículo automotor`, .after = `Robo a casa habitación`) |> 
  dplyr::relocate(`Robo a negocio`, .after = `Robo de vehículo automotor`) |>
  dplyr::relocate(`Violación simple`, .after = `Robo a negocio`) |> 
  dplyr::relocate(`Violación equiparada`, .after = `Violación simple`) |> 
  dplyr::relocate(`Violencia familiar`, .after = `Violación equiparada`)



secretariado = secretariado |> 
  dplyr::mutate(
    `Otros delitos` = rowSums(dplyr::across(Aborto:`Violencia de género en todas sus modalidades distinta a la violencia familiar`), na.rm = TRUE)
  ) |> 
  dplyr::relocate(`Otros delitos`, .after = `Violencia familiar`)


secretariado = secretariado |> 
  dplyr::select(`Cve..Municipio`:`Otros delitos`)

secretariado = secretariado |> 
  dplyr::rename(Violación = `Violación simple`) |> 
  dplyr::mutate(
    Violación = Violación + `Violación equiparada`
  ) |> 
  dplyr::select(-`Violación equiparada`) |> 
  dplyr::relocate(Violación, .after = `Robo a negocio`)|> 
  dplyr::rename(CVEGEO = Cve..Municipio)|> 
  dplyr::select(-Municipio)


secretariado = secretariado |> 
  dplyr::mutate(
    CVEGEO = CVEGEO |>  as.numeric()
  ) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(
    CVEGEO = CVEGEO |>  as.character()
  )




#### Personal de seguridad activo ####}

personal_seguridad = "Inputs/Page 3/Personal de seguridad activo/conjunto_de_datos_rec_huma_sp_cngmd2025_csv/conjunto_de_datos/m3s1p33_cngmd2025.csv" |> 
  read.csv()

personal_seguridad = personal_seguridad |> 
  dplyr::filter(cve_ent == 13) |> 
  dplyr::group_by(cvegeo) |> 
  dplyr::summarise(
    `Personal de seguridad` = sexostt |> as.numeric() |>  sum(na.rm = T),
    `Personal de seguridad Hombres` = sexos1 |>  as.numeric() |>  sum(na.rm = T),
    `Personal de seguridad Mujeres` = sexos2 |>  as.numeric() |>  sum(na.rm = T),
    
  )

personal_seguridad = personal_seguridad |> 
  dplyr::rename(CVEGEO = cvegeo)

personal_seguridad = personal_seguridad |> 
  dplyr::mutate(CVEGEO = CVEGEO |> as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())




#### Puestas a disposicion de personas ####

disposicion = "Inputs/Page 3/Puestas a disposicion/conjunto_de_datos_puesta_disposic_cngmd2025_csv/conjunto_de_datos/m3s2p1_cngmd2025.csv" |> 
  read.csv()

disposicion = disposicion |> 
  dplyr::filter(cve_ent == 13)  |> 
  dplyr::filter(aniorefe_d == 2)

disposicion = disposicion |> 
  dplyr::select(cvegeo, pudisptt, pudisp1, pudisp2) |> 
  dplyr::rename(
    CVEGEO = cvegeo,
    `Puestas a disposicion total`= pudisptt,
    `Puestas a disposicion ante la autoridad de justicia civica` = pudisp1,
    `Puestas a disposicion ante el ministerio publico` = pudisp2
  ) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())

#### Llamadas recibidas al 911 durante 2025 ####

llamadas = "Inputs/Page 3/Llamadas 911/conjunto_de_datos_centro_aten_sist_telef_cngmd2025_csv/conjunto_de_datos/m3s1p145b_cngmd2025.csv" |> 
  read.csv()

llamadas = llamadas |> 
  dplyr::filter(cve_ent == 13) |>
  dplyr::mutate(cvegeo = cvegeo |>  as.numeric()) |> 
  dplyr::arrange(cvegeo) |> 
  dplyr::mutate(cvegeo = cvegeo |>  as.character())


llamadas = llamadas |> 
  dplyr::mutate(llamad1 = llamad1 |>  as.numeric()) |> 
  dplyr::group_by(cvegeo)  |> 
  dplyr::summarise(`Llamadas 911 procedentes`= llamad1 |>  sum(na.rm = T)) |> 
  dplyr::ungroup() |> 
  dplyr::rename(CVEGEO = cvegeo)


#### Justicia ####

justicia_disposicion = "Inputs/Page 3/Justicia/Infografías_nov_2026.xlsx" |> 
  readxl::read_excel(sheet = 5)

justicia_disposicion = justicia_disposicion |> 
  dplyr::select(
    `Clave INEGI`, 
    `Procedimientos \r\nadministrativos`, 
    `A disposición de la \r\npolicía municipal`,
    `A disposición de la \r\npolicía estatal`,
    `A disposición de la \r\nGuardia Nacional`
  ) |> 
  dplyr::mutate(`Clave INEGI` = `Clave INEGI` |>  as.numeric()) |> 
  dplyr::arrange(`Clave INEGI`) |> 
  dplyr::mutate(`Clave INEGI` = `Clave INEGI` |> as.character()) |> 
  dplyr::rename(
    `CVEGEO` = `Clave INEGI`,
    `Procedimientos administrativos` = `Procedimientos \r\nadministrativos`,
    `A disposición de la policía municipal` = `A disposición de la \r\npolicía municipal`,
    `A disposición de la policía estatal` = `A disposición de la \r\npolicía estatal`,
    `A disposición de la Guardia Nacional` = `A disposición de la \r\nGuardia Nacional`
  )


#### Control Interno y Corrupcion ####

faltas_administrativas = "Inputs/Page 3/Control Interno y Anticorrupcion/cngmd2025_ctrl_int.xlsx" |> 
  readxl::read_excel(sheet = 13)

faltas_administrativas = faltas_administrativas |> 
  dplyr::select(`INEGI. Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México 2025. Tabulados básicos`, ...6) |> 
  dplyr::filter(!is.na(...6))

faltas_administrativas |>  names() = faltas_administrativas[1,]

faltas_administrativas = faltas_administrativas |> 
  dplyr::filter(stringr::str_starts(string = CVEGEO, pattern = "13")) |> 
  dplyr::filter(CVEGEO != "13000") |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())


faltas_administrativas = faltas_administrativas |> 
  dplyr::mutate(
    Total = dplyr::if_else(condition = Total == "-", true = "No se sabe", false = Total)
  ) |> 
  dplyr::rename(`Informes por faltas administrativas cometidas por servidores públicos` = Total)


















servidores_sancionados = "Inputs/Page 3/Control Interno y Anticorrupcion/cngmd2025_ctrl_int.xlsx" |> 
  readxl::read_excel(sheet = 16)

servidores_sancionados = servidores_sancionados |> 
  dplyr::select(`INEGI. Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México 2025. Tabulados básicos`, ...6) |> 
  dplyr::filter(!is.na(...6))


servidores_sancionados |>  names() = servidores_sancionados[1,]

servidores_sancionados = servidores_sancionados |> 
  dplyr::filter(stringr::str_starts(string = CVEGEO, pattern = "13")) |> 
  dplyr::filter(CVEGEO != "13000") |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())

servidores_sancionados = servidores_sancionados |> 
  dplyr::mutate(
    Total = dplyr::if_else(condition = Total == "-", true = "No se sabe", false = Total)
  ) |> 
  dplyr::rename(`Personas servidoras públicas sancionadas` = Total)















denuncias_incuplimiento = "Inputs/Page 3/Control Interno y Anticorrupcion/cngmd2025_ctrl_int.xlsx" |> 
  readxl::read_excel(sheet = 8)

denuncias_incuplimiento = denuncias_incuplimiento |> 
  dplyr::select(`INEGI. Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México 2025. Tabulados básicos`, ...6)

denuncias_incuplimiento = denuncias_incuplimiento |> 
  dplyr::select(`INEGI. Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México 2025. Tabulados básicos`, ...6) |> 
  dplyr::filter(!is.na(...6))
  

denuncias_incuplimiento |>  names() = denuncias_incuplimiento[1,]

denuncias_incuplimiento = denuncias_incuplimiento |> 
  dplyr::filter(stringr::str_starts(string = CVEGEO, pattern = "13")) |> 
  dplyr::filter(CVEGEO != "13000") |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())

denuncias_incuplimiento = denuncias_incuplimiento |> 
  dplyr::mutate(
    Total = dplyr::if_else(condition = Total == "-", true = "No se sabe", false = Total)
  ) |> 
  dplyr::rename(`Denuncias por incumplimiento de obligaciones del personal público` = Total)

#### Medio ambiente ####

#### Plantas ####

plantas_tratamiento = "Inputs/Page 3/Agua potable y Sanamiento/cngmd2025_agua_saneam.xlsx" |> 
  readxl::read_excel(sheet = 39)

plantas_tratamiento = plantas_tratamiento |> 
  dplyr::select(`INEGI. Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México 2025. Tabulados básicos`, ...8) |> 
  dplyr::filter(!is.na(...8))

plantas_tratamiento  |>  names() = plantas_tratamiento[1,]
  

plantas_tratamiento = plantas_tratamiento |> 
  dplyr::filter(stringr::str_starts(CVEGEO, "13")) |> 
  dplyr::filter(CVEGEO != "13000") |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character()) |> 
  dplyr::rename(`Plantas de tratamiento de aguas residuales operando` = `Plantas de tratamiento de aguas residuales municipales`)

plantas_tratamiento |>  names() = plantas_tratamiento |>  names() |>  stringr::str_squish()



#### Puntos de descarga ####

puntos_descarga = "Inputs/Page 3/Agua potable y Sanamiento/cngmd2025_agua_saneam.xlsx" |> 
  readxl::read_excel(sheet = 44)

puntos_descarga = puntos_descarga |> 
  dplyr::select(`INEGI. Censo Nacional de Gobiernos Municipales y Demarcaciones Territoriales de la Ciudad de México 2025. Tabulados básicos`, ...6)

puntos_descarga |>  names() = puntos_descarga[3,]

puntos_descarga = puntos_descarga |> 
  dplyr::filter(stringr::str_starts(CVEGEO, "13")) |> 
  dplyr::filter(CVEGEO != "13000") |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character()) |> 
  dplyr::rename(`Puntos de descarga de aguas residuales municipales sin tratamiento` = Total)

puntos_descarga |>  names() = puntos_descarga |>  names() |>  stringr::str_squish()

#### Areas Naturales ####

areas = "Inputs/Page 3/Areas naturales/Tablas_paginas_15_y_16_ROP_PCEANP_2026.xlsx" |> 
  readxl::read_excel()

areas |>  names() = areas[2,]

areas = areas |> 
  dplyr::filter(!is.na(`Categoría y Nombre`)) |> 
  dplyr::slice(-1) |> 
  dplyr::mutate(
    `Categoría y Nombre` = `Categoría y Nombre` |> 
      gsub(pattern = "^ZPE\\b", replacement = "Zona de Preservación Ecológica") |> 
      gsub(pattern = "^REE\\b", replacement = "Reserva Ecológica Estatal") |>
      gsub(pattern = "^PE\\b", replacement = "Parque Estatal") |>
      stringr::str_squish()
  )


mun = "../../Importantes_documentos_usar/Municipios/municipiosjair.shp" |> 
  sf::read_sf() |>  
  sf::st_drop_geometry() |>  
  dplyr::select(CVEGEO, NOM_MUN) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())

homologar_areas = fuzzyjoin::stringdist_join(
    x = areas |>  dplyr::select(Municipio),
    y = mun |>  dplyr::select(NOM_MUN, CVEGEO),
    by = c("Municipio" = "NOM_MUN"),
    mode = "left",
    ignore_case = F,
    method = "jw",
    max_dist = 99,
    distance_col = "distancia"
  ) |> 
  dplyr::group_by(Municipio) |> 
  dplyr::slice_min(order_by = distancia, n = 1) |> 
  unique() |> 
  dplyr::ungroup()
  

homologar_areas = homologar_areas |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character()) |> 
  dplyr::select(-distancia)

areas = areas |> 
  dplyr::left_join(
    y = homologar_areas,
    by = "Municipio"
  )

areas = areas |> 
  dplyr::select(CVEGEO, `Categoría y Nombre`, `Sup. (Ha)`) |> 
  dplyr::mutate(`Sup. (Ha)` = `Sup. (Ha)` |>  as.numeric()) |> 
  dplyr::rename(`Area natural protegida`= `Categoría y Nombre`) 

areas_longitud = areas |> 
  dplyr::mutate(
    longitud = `Area natural protegida` |> nchar()
  )


areas = areas |> 
  dplyr::group_by(CVEGEO) |> 
  dplyr::mutate(
    numero = dplyr::row_number()
  ) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character()) |> 
  dplyr::ungroup()


areas_conteo = areas |> 
  dplyr::group_by(CVEGEO) |> 
    dplyr::summarise(
      `Area natural protegida` = paste0(`Area natural protegida`, collapse = ", "),
      `Superficie en Ha` = paste0(`Sup. (Ha)`, collapse = ", "),
      `Numero de areas naturales protegidas` = dplyr::n(),
      `Superficie en Ha total` = sum(`Sup. (Ha)`, na.rm = T)
    )


areas_conteo = areas_conteo |> 
  dplyr::select(CVEGEO, `Numero de areas naturales protegidas`)

areas_conteo |>  openxlsx::write.xlsx("Outputs/Hojas/Hoja 3 Areas conteo.xlsx")


areas = areas |> 
  dplyr::rename(`Area natural protegida Ha` = `Sup. (Ha)`) |> 
  tidyr::pivot_wider(
    id_cols = CVEGEO,
    names_from = numero,
    values_from = c(`Area natural protegida`,
                    `Area natural protegida Ha`),
    names_glue = "{.value} {numero}",
    names_vary = "slowest",
    names_sort = TRUE
  )




# areas = areas|> 
#   dplyr::group_by(CVEGEO) |> 
#   dplyr::summarise(
#     `Area natural protegida` = paste0(`Area natural protegida`, collapse = ", "),
#     `Superficie en Ha` = paste0(`Sup. (Ha)`, collapse = ", "),
#     `Numero de areas naturales protegidas` = dplyr::n(),
#     `Superficie en Ha total` = sum(`Sup. (Ha)`, na.rm = T)
#   )
#  

#### Recoleccion de residuos solidos ####

residuos = "Inputs/Page 3/Residuos solidos urbanos/cngmd2025_resid_solid.xlsx" |> 
  readxl::read_excel(sheet = 6) |> 
  dplyr::select(dplyr::where(~ !all(is.na(.))))  #Borrar las columnas que son todo NA



residuos |>  names() = paste(
  residuos[4,] |>  
    as.vector() |>  
    zoo::na.locf(na.rm = T) |>  
    unlist() |>  
    as.character(),
  residuos[5,]
) |> 
  gsub(pattern = "NA", replacement = "") |>
  gsub(pattern = "\r\n|\r|\n", replacement = " ") |> 
  stringr::str_squish()
  
  

residuos = residuos |> 
  dplyr::filter(CVE_ENT == "13") |> 
  dplyr::select(CVEGEO, `Cantidad promedio diaria de residuos sólidos urbanos recolectados`:`Sistema de recolección Sistema de contenedores`) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |> as.character()) |> 
  dplyr::filter(CVEGEO != "13000")
  




#### Acuiferos ####

sf::st_read(buig, "acuiferos_disponibilidad_municipal_hidalgo_2023") -> acuiferos
acuiferos = acuiferos |> 
  dplyr::select(CVE_MUN,NOM_ACUIFERO,disp.media.anual.hm3.y,X._MUN_ACUIFERO) |> 
  dplyr::arrange(dplyr::desc(X._MUN_ACUIFERO)) |> 
  dplyr::group_by(CVE_MUN) |> 
  dplyr::slice_head(n=1) |> 
  dplyr::mutate(CVEGEO=paste0("13",as.character(sprintf("%03d",CVE_MUN)))) |> 
  dplyr::mutate(disp.media.anual.hm3.y=as.character(round(disp.media.anual.hm3.y,2))) |> 
  dplyr::mutate(disp.media.anual.hm3.y=ifelse(as.numeric(disp.media.anual.hm3.y)<0,
                                              paste0(disp.media.anual.hm3.y, " (en déficit)"),
                                              disp.media.anual.hm3.y)) |> 
  dplyr::relocate(CVEGEO) |> 
  dplyr::ungroup() |> 
  dplyr::select(-CVE_MUN,-X._MUN_ACUIFERO)



acuiferos = acuiferos |> 
  dplyr::rename(
    `Disponibilidad Media Anual Acuifero` = disp.media.anual.hm3.y
  )



#### Hoja 3 ####

hoja3 = secretariado |> 
  dplyr::left_join(
    y = llamadas,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = personal_seguridad,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = disposicion,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = justicia_disposicion,
    by = "CVEGEO"
  ) |>
  dplyr::left_join(
    y = faltas_administrativas,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = servidores_sancionados,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = denuncias_incuplimiento,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = plantas_tratamiento,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = puntos_descarga,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = areas,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = residuos,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = acuiferos,
    by = "CVEGEO"
  )





source("Code/Page 3/Excel to Image.R")


excel = imagenes_a_excel("Outputs/Hojas/Hoja 3/Img/")




df_excel = openxlsx::readWorkbook(
  xlsxFile = excel,
  sheet = "Hoja 1",
  skipEmptyCols = FALSE
) |> 
  dplyr::left_join(hoja3, by = "CVEGEO")



openxlsx::writeData(
  wb = excel,
  sheet = "Hoja 1",
  x = df_excel
)


excel |>  openxlsx::saveWorkbook(file = "Outputs/Hojas/Hoja 3.xlsx", overwrite = T)


