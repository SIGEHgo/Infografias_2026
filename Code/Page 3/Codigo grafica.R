library(ggplot2)

# Una fila por cobertura. Etiqueta admite porcentajes en escala 0-100 o texto.
# Los tamaños de los porcentajes y de la simbología se expresan en puntos.
grafica_pastel <- function(datos, titulo = "Land cover distribution",
                           porcentaje_minimo = 0,
                           tam_porcentajes = 15, tam_simbologia = 13) {
  paleta_es <- c(
    "Agropecuario"                              = "#DDB466",
    "Bosque"                                   = "#4DBA95",
    "Vegetación herbácea y arbustiva"  = "#A9C68C",
    "No vegetado"                      = "#C8BCAF",
    "No observado"                             = "#89939C",
    "Cuerpo de agua"                           = "#326D89"
  )
  paleta_en <- setNames(unname(paleta_es), c(
    "Farming", "Forest", "Natural herbaceous and shrub vegetation",
    "Non vegetated area", "Not observed", "Water body"
  ))
  paleta <- c(paleta_es, paleta_en)
  
  if (!all(c("Grupo", "Valores", "Etiqueta") %in% names(datos))) {
    stop("La tabla debe incluir las columnas Grupo, Valores y Etiqueta.")
  }
  if (!is.numeric(datos$Valores) || any(!is.finite(datos$Valores)) ||
      any(datos$Valores < 0) || sum(datos$Valores) <= 0) {
    stop("Los valores deben ser finitos y no negativos, y su suma debe ser positiva.")
  }
  if (anyDuplicated(datos$Grupo) || any(!datos$Grupo %in% names(paleta))) {
    stop("Usa una fila por cobertura y los nombres de Grupo indicados en paleta.")
  }
  if (!is.numeric(porcentaje_minimo) || length(porcentaje_minimo) != 1L ||
      !is.finite(porcentaje_minimo) || porcentaje_minimo < 0 || porcentaje_minimo > 100) {
    stop("porcentaje_minimo debe ser un valor entre 0 y 100.")
  }
  
  datos <- datos[order(datos$Valores, decreasing = TRUE), , drop = FALSE]
  grupos <- as.character(datos$Grupo)
  sectores <- datos[datos$Valores > 0, , drop = FALSE]
  if (is.numeric(sectores$Etiqueta)) {
    if (any(!is.finite(sectores$Etiqueta))) {
      stop("Cada sector debe tener un porcentaje finito en Etiqueta.")
    }
    decimales <- formatC(sectores$Etiqueta, format = "f", digits = 2, decimal.mark = ".")
    sectores$Etiqueta <- paste0(sub("0$", "", decimales), " %")
  }
  sectores$fraccion <- sectores$Valores / sum(sectores$Valores)
  sectores$fin <- 2 * pi * cumsum(sectores$fraccion)
  sectores$inicio <- c(0, head(sectores$fin, -1))
  
  # Dibujar los sectores desde las 12, en sentido horario.
  arcos <- lapply(seq_len(nrow(sectores)), function(i) {
    puntos <- max(3, ceiling(360 * sectores$fraccion[i]) + 1)
    angulo <- seq(sectores$inicio[i], sectores$fin[i], length.out = puntos)
    x <- sin(angulo)
    y <- cos(angulo)
    if (nrow(sectores) > 1L) {
      x <- c(0, x)
      y <- c(0, y)
    }
    data.frame(Grupo = as.character(sectores$Grupo[i]), x = x, y = y)
  })
  pastel <- do.call(rbind, arcos)
  pastel$Grupo <- factor(pastel$Grupo, levels = grupos)
  
  # Cada conector empieza en el centro del arco correspondiente.
  et <- sectores[100 * sectores$fraccion >= porcentaje_minimo, , drop = FALSE]
  medio <- (et$inicio + et$fin) / 2
  et$x <- sin(medio)
  et$y <- cos(medio)
  et$lado <- ifelse(et$x < 0, -1, 1)
  et$y_texto <- 1.13 * et$y
  
  # Distribuir los textos de cada lado en orden y con espacio vertical suficiente.
  for (lado in c(-1, 1)) {
    filas <- which(et$lado == lado)
    if (length(filas) < 2L) next
    filas <- filas[order(et$y_texto[filas])]
    espacio <- 0.20 * tam_porcentajes / 15
    techo <- 1.18 - rev(seq_along(filas) - 1) * espacio
    alturas <- pmin(et$y_texto[filas], techo)
    for (i in seq_along(alturas)[-1]) {
      alturas[i] <- max(alturas[i], alturas[i - 1] + espacio)
    }
    et$y_texto[filas] <- alturas
  }
  et$x_codo <- et$lado * pmax(0.14, 1.12 * abs(et$x),
                              sqrt(pmax(0, 1.12^2 - et$y_texto^2)))
  et$x_fin <- et$x_codo + 0.10 * et$lado
  et$x_texto <- et$x_fin + 0.045 * et$lado
  
  # Salir del borde antes de dirigir cada conector hacia su etiqueta.
  salida <- transform(et, x = 1.06 * x, y = 1.06 * y)
  codos <- transform(et, x = x_codo, y = y_texto)
  conectores <- rbind(et, salida, codos)
  
  ggplot() +
    geom_polygon(
      data = pastel, aes(x, y, group = Grupo, fill = Grupo),
      colour = "white", linewidth = 0.35, show.legend = TRUE,
      key_glyph = draw_key_point
    ) +
    geom_path(
      data = conectores, aes(x, y, group = Grupo, colour = Grupo),
      linewidth = 0.45, show.legend = FALSE
    ) +
    geom_segment(
      data = et, aes(x_codo, y_texto, xend = x_fin, yend = y_texto, colour = Grupo),
      linewidth = 0.45, show.legend = FALSE
    ) +
    geom_text(
      data = et, aes(x_texto, y_texto, label = Etiqueta, hjust = (1 - lado) / 2),
      colour = "white", size = tam_porcentajes / ggplot2::.pt, family = "sans"
    ) +
    scale_colour_manual(values = paleta, guide = "none") +
    scale_fill_manual(
      values = paleta, limits = grupos, labels = scales::label_wrap(22),
      guide = guide_legend(ncol = 2, byrow = TRUE,
                           override.aes = list(shape = 22, size = 4,
                                               stroke = 0, colour = NA))
    ) +
    coord_fixed(xlim = c(-1.85, 1.85), ylim = c(-1.28, 1.28), expand = FALSE) +
    labs(title = titulo, fill = NULL) +
    theme_void(base_family = "sans", base_size = 11) +
    theme(
      text = element_text(colour = "white"),
      plot.title = element_text(colour = "white", size = 15, face = "bold",
                                hjust = 0.5, margin = margin(b = 8)),
      legend.position = "bottom",
      legend.text = element_text(colour = "white", size = tam_simbologia, lineheight = 1),
      legend.key.size = grid::unit(4, "mm"),
      legend.margin = margin(t = 3),
      plot.background = element_blank(),
      panel.background = element_blank(),
      legend.background = element_blank(),
      legend.key = element_blank(),
      plot.margin = margin(10, 12, 10, 12)
    )
}
