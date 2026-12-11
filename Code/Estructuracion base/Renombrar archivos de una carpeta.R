carpeta = "Outputs/Hojas/Graficos/Hoja 1/"

archivos = list.files(carpeta, pattern = "\\.png$")

nuevos = paste0(
  "13", 
  archivos |> 
    gsub(pattern = "_piramide\\.png$", replacement = "") |>  
    stringr::str_squish() |> 
    as.integer() |> 
    sprintf(fmt = "%03d"),
  ".png"
)

file.rename(
  file.path(carpeta, archivos),
  file.path(carpeta, nuevos)
)


