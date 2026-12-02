
# Agropecuario ------------------------------------------------------------

pecuaria = "Inputs/Page 5/Cierre de la Producción Pecuaria 2025.csv" |> 
  read.csv()


pecuaria = pecuaria |> 
  dplyr::filter(Cveestado == 13)


pecuaria = pecuaria |> 
  dplyr::mutate(
    CVEGEO = paste0(Cveestado, Cvempio |>  stringr::str_pad(width = 3, side = "left", pad = "0")) 
  ) |> 
  dplyr::select(
    CVEGEO, Nomespecie, Nomproducto, Volumen:Asacrificado
    )


pecuaria = pecuaria |> 
  dplyr::mutate(
    Producto = paste(Nomespecie, Nomproducto) |>  stringr::str_squish()
  ) |> 
  dplyr::select(-Nomespecie, -Nomproducto) |> 
  dplyr::relocate(Producto, .after = CVEGEO)


pecuaria = pecuaria |> 
  dplyr::mutate(CVEGEO = CVEGEO |> as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())



pecuaria = pecuaria |> 
  tidyr::pivot_wider(
    id_cols = CVEGEO,
    names_from = Producto,
    values_from = c(Volumen, Peso, Precio, Valor, Asacrificado),
    names_glue = "{Producto} { .value }"
  )


pecuaria = pecuaria |> 
  dplyr::select(
    CVEGEO,
    `Bovino Ganado en Pie Volumen`, `Bovino Ganado en Pie Valor`,
    `Porcino Ganado en Pie Volumen`, `Porcino Ganado en Pie Valor`,
    `Ovino Ganado en Pie Volumen`, `Ovino Ganado en Pie Valor`,
    `Caprino Ganado en Pie Volumen`, `Caprino Ganado en Pie Valor`,
    `Ave Ganado en Pie Volumen`, `Ave Ganado en Pie Valor`,
    `Guajolote Ganado en Pie Volumen`, `Guajolote Ganado en Pie Valor`
    )

#### Agricola ####


agricola = "Inputs/Page 5/Cierre_agricola_mun_2025.csv" |> 
  read.csv(fileEncoding = "latin1")

agricola = agricola |> 
  dplyr::filter(Idestado == 13) |> 
  dplyr::mutate(
    CVEGEO = paste0(Idestado, Idmunicipio |> stringr::str_pad(width = 3, side = "left", pad = "0"))
  ) |> 
  dplyr::select(
    CVEGEO, Nomcicloproductivo, Nommodalidad, Nomunidad, Nomcultivo:Valorproduccion 
    )


agricola_modalidad = agricola |> 
  dplyr::select(CVEGEO, Nommodalidad, Sembrada, Cosechada, Valorproduccion)|> 
  dplyr::group_by(CVEGEO, Nommodalidad) |> 
  dplyr::summarise_all(.funs = sum) |> 
  dplyr::ungroup()

agricola_modalidad = agricola_modalidad |> 
  tidyr::pivot_wider(
    id_cols = CVEGEO,
    names_from = Nommodalidad,
    values_from = Sembrada:Valorproduccion,
    names_glue = "{Nommodalidad} { .value}",
    names_vary = "slowest",
    values_fill = 0
  )



agricola = agricola |> 
  dplyr::mutate(
    Nomcultivo = Nomcultivo |>  
      gsub(pattern = "\\(.*", replacement = "") |> 
      stringr::str_squish() |> 
      paste0(" (", Nomunidad, ")") |> 
      stringr::str_squish()
  )

agricola = agricola |> 
  dplyr::group_by(CVEGEO, Nomcultivo) |> 
  dplyr::summarise(
    Sembrada = Sembrada |>  sum(na.rm = T),
    Cosechada = Cosechada |>  sum(na.rm = T),
    Volumenproduccion = Volumenproduccion |>  sum(na.rm = T),
    Valorproduccion = Valorproduccion |>  sum(na.rm = T)
  ) |> 
  dplyr::ungroup()


agricola = agricola |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO, Nomcultivo) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())


agricola_total = agricola |> 
  dplyr::group_by(CVEGEO) |> 
  dplyr::summarise(
    `Sembrada Total` = Sembrada |>  sum(na.rm = T),
    `Cosechada Total` = Cosechada |>  sum(na.rm = T),
    `Volumen produccion Total` = Volumenproduccion |>  sum(na.rm = T), 
    `Valor produccion Total` = Valorproduccion |>  sum(na.rm = T)
  ) |> 
  dplyr::ungroup()

agricola = agricola |> 
  tidyr::pivot_wider(
     id_cols = CVEGEO,
     names_from = Nomcultivo,
     values_from = Sembrada:Valorproduccion,
     names_glue = "{Nomcultivo} { .value}",
     names_vary = "slowest",
     values_fill = 0
   )


#### Agricultura a Cielo abierto ####

cielo_abierto = "Inputs/Page 5/Cielo abierto.xlsx" |>  readxl::read_excel()

cielo_abierto = cielo_abierto |> 
  dplyr::filter(!is.na(...2)) |> 
  dplyr::select(-`Año: 2025`, -...2) |> 
  dplyr::slice(-1)

cielo_abierto |>  names() = c("Municipio", "Cielo Sembrada", "Cielo Cosechada", "Cielo Valor Produccion")


mun = "../../Importantes_documentos_usar/Municipios/municipiosjair.shp" |>  
  sf::read_sf() |> 
  sf::st_drop_geometry() |>  
  dplyr::select(CVEGEO, NOM_MUN)


mun$NOM_MUN[which(!mun$NOM_MUN %in% cielo_abierto$Municipio)] 

cielo_abierto = cielo_abierto |> 
  dplyr::mutate(
    Municipio = dplyr::case_when(
      Municipio == "Atotonilco El Grande" ~ "Atotonilco el Grande",
      Municipio == "Mineral de La Reforma" ~ "Mineral de la Reforma",
      T ~ Municipio
    )
  )

cielo_abierto = cielo_abierto |> 
  dplyr::inner_join(
      y = mun,
      by = c("Municipio" = "NOM_MUN")
    )

cielo_abierto = cielo_abierto |> 
  dplyr::relocate(CVEGEO, .before = Municipio) |> 
  dplyr::select(-Municipio)




#### Agricultura protegida ####

protegida = "Inputs/Page 5/Agricultura protegida.xlsx" |>  
  readxl::read_excel()

protegida = protegida |> 
  dplyr::filter(!is.na(...2))|> 
  dplyr::select(-`Año: 2025`, -...2) |> 
  dplyr::slice(-1)

protegida |>  names() = c("Municipio", "Protegida Sembrada", "Protegida Cosechada", "Protegida Valor Produccion")

protegida = protegida |> 
  dplyr::mutate(
    Municipio = dplyr::case_when(
      Municipio == "Atotonilco El Grande" ~ "Atotonilco el Grande",
      Municipio == "Mineral de La Reforma" ~ "Mineral de la Reforma",
      T ~ Municipio
    )
  )

protegida = protegida |> 
  dplyr::inner_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
  )

protegida = protegida |> 
  dplyr::relocate(
    CVEGEO, .before = Municipio
  ) |> 
  dplyr::select(-Municipio)




#### Leche ####

leche = "Inputs/Page 5/Leche bovino.xlsx" |>  
  readxl::read_excel()

leche = leche |> 
  dplyr::filter(!is.na(...2)) |> 
  dplyr::filter(`Leche Bovino` != "Total") |> 
  dplyr::slice(-c(1,2))

leche = leche |> 
  dplyr::select(`Leche Bovino`, ...2, ...4) |> 
  dplyr::rename(
    Municipio = `Leche Bovino`,
    `Leche produccion` = ...2,
    `Leche valor de produccion` = ...4
  ) 


leche = leche |> 
  dplyr::mutate(
    Municipio = dplyr::case_when(
      Municipio == "Atotonilco El Grande" ~ "Atotonilco el Grande",
      Municipio == "Mineral de La Reforma" ~ "Mineral de la Reforma",
      T ~ Municipio
    )
  )



leche = leche |> 
  dplyr::left_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
  ) |> 
  dplyr::select(CVEGEO, `Leche produccion`, `Leche valor de produccion`)


#### Huevos ####

huevos = "Inputs/Page 5/Huevo para plato.xlsx" |>  
  readxl::read_excel()

huevos = huevos |> 
  dplyr::filter(!is.na(...2 )) |> 
  dplyr::filter(`Huevo para plato` != "Total")

huevos = huevos |> 
  dplyr::slice(-1) |> 
  dplyr::select(`Huevo para plato`,...2, ...4) |> 
  dplyr::rename(
    Municipio = `Huevo para plato`,
    `Huevo produccion` = ...2,
    `Huevo valor de produccion` = ...4
  )

huevos = huevos |> 
  dplyr::mutate(
    Municipio = dplyr::case_when(
      Municipio == "Atotonilco El Grande" ~ "Atotonilco el Grande",
      Municipio == "Mineral de La Reforma" ~ "Mineral de la Reforma",
      T ~ Municipio
    )
  )

huevos = huevos |> 
  dplyr::left_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
  ) |> 
  dplyr::relocate(CVEGEO, .before = Municipio) |> 
  dplyr::select(-Municipio)






#### Unidades de producción y número de viviendas con cría y explotación de animales ####

explotacion = "Inputs/Page 5/Unidades y viviendas y explotacion.xlsx" |> 
  readxl::read_excel()

explotacion = explotacion |> 
  dplyr::filter(`INEGI. Censo Agropecuario 2022` == "13 HGO")

explotacion = explotacion |> 
  dplyr::filter(
    ! ...4 %in% c("Unidades de producción con cría de animales", "Viviendas con cría de animales")
  )

explotacion = explotacion |> 
  dplyr::select(...4, ...5)


explotacion = explotacion |> 
  dplyr::rename(
    Municipio = ...4,
    `Unidades de producción y viviendas con cría y explotación de animales`= ...5
  ) |> 
  dplyr::filter(Municipio != "Hidalgo") |> 
  dplyr::mutate(
    Municipio = Municipio |>  
      gsub(pattern = " De La ", replacement = " de la ") |>
      gsub(pattern = " De ", replacement = " de ") |> 
      gsub(pattern = " Del ", replacement = " del ") |> 
      gsub(pattern = " El ", replacement = " el ") |> 
      stringr::str_squish()
  )


explotacion = explotacion |> 
  dplyr::left_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
  ) |> 
  dplyr::relocate(CVEGEO, .before = Municipio) |> 
  dplyr::select(-Municipio)


#### Unidades de produccion agricola activas ####

produccion_agricola = "Inputs/Page 5/Unidades de produccion agricola.xlsx" |>  
  readxl::read_excel()

produccion_agricola = produccion_agricola |> 
  dplyr::filter(`INEGI. Censo Agropecuario 2022` == "13 HGO")|> 
  dplyr::filter(!is.na(...2))

produccion_agricola = produccion_agricola |> 
  dplyr::select(...2, ...4) |> 
  dplyr::rename(
    Municipio = ...2,
    `Unidades de producción agropecuaria activas` = ...4
  )


mun = "../../Importantes_documentos_usar/Municipios/municipiosjair.shp" |> 
  sf::read_sf() |> 
  sf::st_drop_geometry()

mun = mun |> 
  dplyr::select(CVEGEO, NOM_MUN)


produccion_agricola = produccion_agricola |> 
  dplyr::left_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
  )

produccion_agricola = produccion_agricola |> 
  dplyr::select(CVEGEO, `Unidades de producción agropecuaria activas`)

produccion_agricola = produccion_agricola |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())







#### Hoteles y Moteles ####

hoteles = "Inputs/Page 5/Hotele_Moteles.xlsx" |>  
  readxl::read_excel()

hoteles = hoteles |> 
  dplyr::select(
    dplyr::where(fn = ~ !all(is.na(.)))
  )

hoteles = hoteles |> 
  dplyr::filter(
    !is.na(...5) 
  )

hoteles = hoteles |> 
  dplyr::select(-...4) 

hoteles |>  names() = hoteles[1,] |> 
  gsub(pattern = "-\r?\n[ \t]*", replacement = "") |> 
  stringr::str_squish()



hoteles = hoteles |> 
  dplyr::slice(-c(1:2)) |> 
  dplyr::left_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
      )



all((hoteles$CVEGEO |>  is.na()) == F)

hoteles = hoteles |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character()) |> 
  dplyr::relocate(CVEGEO, .before = Municipio) |> 
  dplyr::select(-Municipio, -Total)

#### Restaurantes ####

restaurantes = "Inputs/Page 5/Bares.xlsx" |> 
  readxl::read_excel()

restaurantes = restaurantes |> 
  dplyr::select(
    dplyr::where(fn = ~ !all(is.na(.)))
  ) |> 
  dplyr::filter(!is.na(...5)) |> 
  dplyr::select(-c(...2, ...4))

restaurantes |>  names() = restaurantes[1,] |> 
  gsub(pattern = "-\r?\n[ \t]*", replacement = "") |> 
  gsub(pattern = "\r?\n[ \t]*", replacement = "") |> 
  stringr::str_squish()

restaurantes = restaurantes |> 
  dplyr::slice(-c(1:2)) |> 
  dplyr::select(-`a/`, -`b/`, -Total) 

restaurantes = restaurantes |> 
  dplyr::left_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
  ) |> 
  dplyr::relocate(CVEGEO, .before = Municipio)


all((restaurantes$CVEGEO |>  is.na()) == F)

#### Cultura ####

bibliotecas = "Inputs/Page 5/Cultura bibliotecas.xlsx" |> 
  readxl::read_excel()

bibliotecas = bibliotecas |> 
  dplyr::filter(!is.na(...5)) |> 
  dplyr::select(`Bibliotecas públicas, personal ocupado, títulos, libros en existencia, consultas realizadas y usuarios por municipio`,
                ...5)

bibliotecas |>  names() = bibliotecas[1, ] |>  
  gsub(pattern = "-\r\n", replacement = "") |>  
  stringr::str_squish() 

bibliotecas = bibliotecas |> 
  dplyr::slice(-c(1:2))


mun = "../../Importantes_documentos_usar/Municipios/municipiosjair.shp" |> 
  sf::read_sf() |>  
  sf::st_drop_geometry() |>  
  dplyr::select(CVEGEO, NOM_MUN)


bibliotecas = bibliotecas |> 
  dplyr::left_join(
    y = mun,
    by = c("Municipio" = "NOM_MUN")
  ) |> 
  dplyr::relocate(CVEGEO, .before = Municipio) |> 
  dplyr::select(-Municipio)



#### Centro y unidades deportivas ####

deportivas = "../../Importantes_documentos_usar/Infografias Base Enero 2026.xlsx" |> 
  readxl::read_excel()


deportivas = deportivas |>  
  dplyr::select(CVE_MUN, `Centros y unidades deportivas`)  |> 
  dplyr::rename(CVEGEO = CVE_MUN)






#### Hoja 5 ####


hoja_5 = mun |> 
  dplyr::select(CVEGEO) |> 
  dplyr::left_join(
    y = hoteles,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = restaurantes,
    by = "CVEGEO"
  ) |> 
  dplyr::select(-Municipio) |> 
  dplyr::left_join(
    y = bibliotecas,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = deportivas,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = produccion_agricola,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = agricola_modalidad,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = cielo_abierto,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = protegida,
    by = "CVEGEO"
  )|> 
  dplyr::left_join(
    y = explotacion,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = leche,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = huevos,
    by = "CVEGEO"
  ) |> 
  dplyr::left_join(
    y = pecuaria,
    by = "CVEGEO"
  )



hoja_5 = hoja_5 |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())


hoja_5 |>  openxlsx::write.xlsx("Outputs/Hojas/Hoja5.xlsx")


