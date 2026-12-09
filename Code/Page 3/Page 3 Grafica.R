datos = "Outputs/Mapbiomas/MAPBIOMAS Cobertura por grupo 1985-2025.xlsx" |> 
  readxl::read_excel() 

datos = datos |> 
  dplyr::filter(AÑO == 2025)|> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.numeric()) |> 
  dplyr::arrange(CVEGEO) |> 
  dplyr::mutate(CVEGEO = CVEGEO |>  as.character())

datos = datos |> 
  tidyr::pivot_longer(
    cols = Farming:`Water body`,
    names_to = "Grupo",
    values_to = "Valores"
  )


datos = datos |> 
  dplyr::mutate(
    Grupo = dplyr::case_when(
      Grupo == "Farming" ~ "Agropecuario", # Área agrícola
      Grupo == "Forest" ~ "Bosque",
      Grupo == "Natural herbaceous and shrub vegetation" ~ "Vegetación herbácea y arbustiva",
      Grupo == "Non vegetated area" ~ "No vegetado",
      Grupo == "Not observed" ~ "No observado",
      Grupo == "Water body" ~ "Cuerpo de agua",
      T ~ Grupo
    )
  )


CVEGEO_var = datos$CVEGEO |>  unique()




source("Code/Page 3/Codigo grafica.R")





for (i in 1:length(CVEGEO_var)) {
  
  
  cat("Vamos en i = ", i, "que es", CVEGEO_var[i], "\n")
  
  ejemplo = datos |> 
    dplyr::filter(CVEGEO == CVEGEO_var[i]) 
  
  ejemplo = ejemplo |> 
    dplyr::mutate(
      Etiqueta  =  ((Valores/`AREA TOTAL`)*100) |>  round(digits = 2)
    ) |> 
    dplyr::select(Grupo, Valores, Etiqueta)
  
  grafica = grafica_pastel(
    datos = ejemplo, 
    titulo = "Distribución de la cobertura del suelo"
    )
  
  #grafica
  
  ggsave(
    paste0("Outputs/Hojas/Hoja 3/", CVEGEO_var[i] , ".png"),
    plot = grafica,
    width = 17, height = 12.6, units = "cm",
    dpi = 600,
    bg = "transparent"
  )
  
}
















