hoja3 = "Outputs/Hojas/Hoja 3.xlsx" |>  
  readxl::read_excel()


hoja3 = hoja3 |> 
  dplyr::select(-Imagen)



datos = "../../Importantes_documentos_usar/Municipios/municipiosjair.shp" |> 
  sf::read_sf() |>  sf::st_drop_geometry() |> 
  dplyr::select(CVEGEO, NOM_MUN) 


hoja3 = hoja3 |>  
  dplyr::left_join(
    y = datos,
    by = "CVEGEO"
  ) |> 
  dplyr::relocate(NOM_MUN, .after = CVEGEO)

source("Code/Estructuracion base/Funciones para formateo de texto.R")

columnas = hoja3 |>  names()


columnas


columnas_normal = c(
  "Total de delitos",
  "Homicidio",
  "Secuestro",
  "Lesiones",
  "Extorsión",
  "Feminicidio",
  "Narcomenudeo", 
  "Robo a casa habitación",
  "Robo de vehículo automotor",
  "Robo a negocio",
  "Violación",
  "Violencia familiar",
  "Otros delitos",
  "Llamadas 911 procedentes",
  "Personal de seguridad",
  "Personal de seguridad Hombres",
  "Personal de seguridad Mujeres",
  "Puestas a disposicion total" ,
  "Puestas a disposicion ante la autoridad de justicia civica",
  "Puestas a disposicion ante el ministerio publico",
  "Procedimientos administrativos",
  "A disposición de la policía municipal",
  "A disposición de la policía estatal",
  "A disposición de la Guardia Nacional",
  "Informes por faltas administrativas cometidas por servidores públicos",
  "Personas servidoras públicas sancionadas",
  "Denuncias por incumplimiento de obligaciones del personal público",
  "Plantas de tratamiento de aguas residuales operando",
  "Puntos de descarga de aguas residuales municipales sin tratamiento",
  "Area natural protegida Ha 1",
  "Area natural protegida Ha 2",
  "Area natural protegida Ha 3",
  "Area natural protegida Ha 4",
  "Area natural protegida Ha 5",
  "Cantidad promedio diaria de residuos sólidos urbanos recolectados",
  "Sistema de recolección Casa por casa",
  "Sistema de recolección En un punto de recolección establecido",
  "Sistema de recolección Sistema de contenedores"
)


hoja3 = hoja3 |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(columnas_normal),
      .fns = ~ .x |>  as.numeric()
    )
  )


hoja3 = formatear_df(
  df = hoja3, 
  columnas = columnas_normal
)

hoja3 = hoja3 |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(
        c(
          "Area natural protegida Ha 1",
          "Area natural protegida Ha 2",
          "Area natural protegida Ha 3",
          "Area natural protegida Ha 4",
          "Area natural protegida Ha 5"
        )
      ),
      .fns = ~ paste(.x, "ha")
    )
  )

hoja3 = hoja3 |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(
        c(
          "Area natural protegida Ha 1",
          "Area natural protegida Ha 2",
          "Area natural protegida Ha 3",
          "Area natural protegida Ha 4",
          "Area natural protegida Ha 5"
        )
      ),
      .fns = ~ dplyr::if_else(condition = .x == "NA ha", true = "", false = .x)
    )
  )

areas = "Outputs/Hojas/Hoja 3 Areas conteo.xlsx" |> 
  readxl::read_excel()

hoja3 = hoja3 |> 
  dplyr::left_join(
    y = areas,
    by = "CVEGEO"
  )

hoja3 = hoja3 |> 
  dplyr::relocate(`Numero de areas naturales protegidas`, .after = `Area natural protegida Ha 5`)


hoja3 = hoja3 |> 
  dplyr::mutate(
    `Numero de areas naturales protegidas` = dplyr::if_else(
      condition = `Numero de areas naturales protegidas` |>  is.na(),
      true = 0,
      false = `Numero de areas naturales protegidas`
    ) 
  )



source("Code/Page 3/Excel to Image.R")


excel = imagenes_a_excel("Outputs/Hojas/Graficos/Hoja 3/")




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


excel |>  openxlsx::saveWorkbook(file = "Outputs/Hojas_canva/Hoja 3.xlsx", overwrite = T)

