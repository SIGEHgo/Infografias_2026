imagenes_a_excel = function(carpeta) {
  
  archivos = list.files(
    path = carpeta,
    pattern = "\\.(png|jpg|jpeg)$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(archivos) == 0) {
    stop("No se encontraron imágenes en la carpeta indicada.")
  }
  
  df_imagenes = data.frame(
    CVEGEO = archivos |> basename() |> tools::file_path_sans_ext(),
    ruta_imagen = archivos
  )
  
  excel = openxlsx::createWorkbook()
  
  openxlsx::addWorksheet(wb = excel, sheetName = "Hoja 1")
  
  df_excel = df_imagenes |> 
    dplyr::select(-ruta_imagen) |> 
    dplyr::mutate(Imagen = "")
  
  openxlsx::writeData(
    wb = excel,
    sheet = "Hoja 1",
    x = df_excel
  )
  
  columna_imagen = which(names(df_excel) == "Imagen")
  
  openxlsx::setColWidths(
    wb = excel,
    sheet = "Hoja 1",
    cols = columna_imagen,
    widths = 10
  )
  
  openxlsx::setRowHeights(
    wb = excel,
    sheet = "Hoja 1",
    rows = seq_len(nrow(df_imagenes)) + 1,
    heights = 70
  )
  
  for (i in seq_len(nrow(df_imagenes))) {
    
    ruta = df_imagenes$ruta_imagen[i]
    
    if (!is.na(ruta) && file.exists(ruta)) {
      
      openxlsx::insertImage(
        wb = excel,
        sheet = "Hoja 1",
        file = ruta,
        startRow = i + 1,
        startCol = columna_imagen,
        width = 2.2,
        height = 2.2,
        units = "cm"
      )
      
    }
    
  }
  
  return(excel)
  
}

