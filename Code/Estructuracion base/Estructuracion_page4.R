hoja4 = "Outputs/Hojas/Hoja 4.xlsx" |>  
  readxl::read_excel()


hoja4 |> names()


hoja4 = hoja4 |> 
  dplyr::rename(
    # Empleo y población económicamente activa
    `Población total de 12 años y más ocupada` =
      POCUPADA_TOTAL,
    
    `Población de 12 años y más desocupada` =
      PDESOCUP,
    
    `Población de 12 años y más económicamente activa` =
      PEA,
    
    `Población femenina de 12 años y más ocupada` =
      POCUPADA_F,
    
    `Población masculina de 12 años y más ocupada` =
      POCUPADA_M,
    
    `Población ocupada de 12 años y más que trabaja en la misma entidad federativa` =
      POCUP_ENT,
    
    # Indicadores de empleo con formato
    `Población de 12 años y más económicamente activa (con formato)` =
      PEA_FORMAT,
    
    `Población de 12 años y más ocupada (con formato)` =
      POCUPADA_FORMAT,
    
    `Población masculina de 12 años y más ocupada (con formato)` =
      POCUPADA_M_FORMAT,
    
    `Población total de 12 años y más ocupada (con formato)` =
      POCUPADA_TOTAL_FORMAT,
    
    `Población de 12 años y más desocupada (con formato)` =
      PDESOCUP_FORMAT,
    
    `Población ocupada de 12 años y más que trabaja en la misma entidad federativa (con formato)` =
      POCUP_ENT_FORMAT,
    
    # Remesas
    `Ingresos por remesas` =
      Ingresos_Remesas,
    
    `Porcentaje de ingresos por remesas` =
      Porcentaje_remesas,
    
    # Sectores económicos
    `Porcentaje de trabajadores en el sector primario` =
      `Trabajadores del Sector Primario%`,
    
    `Porcentaje de trabajadores en el sector secundario` =
      `Trabajadores en el Sector secundario%`,
    
    `Porcentaje de trabajadores en el sector terciario dedicado al comercio` =
      `Trabajadores del sector Terciario(Comercio)%`,
    
    `Porcentaje de trabajadores en el sector terciario dedicado a los servicios` =
      `Trabajadores del sector Terciario(Servicios)`,
    
    # Unidades económicas
    `Total de unidades económicas` =
      `Unidades Económicas`,
    
    `Producción bruta total de las unidades económicas (millones de pesos)` =
      `Unidades Económicas Producción bruta total (millones de pesos)`,
    
    # Infraestructura carretera
    `Longitud de la red de carreteras federales` =
      `Carreteras Federales`,
    
    `Longitud de la red de carreteras estatales` =
      `Carreteras estatales`,
    
    `Longitud de la red de brechas mejoradas` =
      `Brechas mejoradas`,
    
    `Longitud de la red de caminos rurales` =
      `Caminos rurales`,
    
    # Educación general
    `Total de escuelas` =
      t_esc,
    
    `Total de alumnos` =
      t_alumn,
    
    `Total de docentes` =
      t_docent,
    
    # Educación preescolar
    `Total de planteles de educación preescolar` =
      t_plant_preesc,
    
    `Total de alumnos de educación preescolar` =
      t_alumn_preesc,
    
    `Total de docentes de educación preescolar` =
      t_docent_preesc,
    
    # Educación primaria
    `Total de planteles de educación primaria` =
      t_plant_prim,
    
    `Total de alumnos de educación primaria` =
      t_alumn_prim,
    
    `Total de docentes de educación primaria` =
      t_docent_prim,
    
    # Educación secundaria
    `Total de planteles de educación secundaria` =
      t_plant_sec,
    
    `Total de alumnos de educación secundaria` =
      t_alumn_sec,
    
    `Total de docentes de educación secundaria` =
      t_docent_sec,
    
    # Educación media superior
    `Total de planteles de educación media superior` =
      t_plant_med_sup,
    
    `Total de alumnos de educación media superior` =
      t_alumn_med_sup,
    
    `Total de docentes de educación media superior` =
      t_docent_med_sup,
    
    # Educación superior
    `Total de planteles de educación superior` =
      t_plant_educ_sup,
    
    `Total de alumnos de educación superior` =
      t_alumn_educ_sup,
    
    `Total de docentes de educación superior` =
      t_docent_educ_sup,
    
    # Cobertura educativa
    `Cobertura de educación preescolar` =
      cobert_preesc,
    
    `Cobertura de educación primaria` =
      cobert_prim,
    
    `Cobertura de educación secundaria` =
      cobert_sec,
    
    `Cobertura de educación media superior` =
      cobert_med_sup,
    
    `Cobertura de educación superior` =
      cobert_educ_sup,
    
    # Analfabetismo, escolaridad y rezago educativo
    `Total de personas analfabetas` =
      t_analfabeta,
    
    `Equivalencia del grado promedio de escolaridad` =
      `Grado promedio de escolaridad Equivalencia`,
    
    `Total de personas en situación de rezago educativo en 2020` =
      `Rezago educativo Personas 2020`
  )


hoja4 = hoja4 |> 
  dplyr::relocate(
    `Total de escuelas`:`Total de docentes de educación superior`, .after = Municipio
  )

hoja4 |>  names()


hoja4  = hoja4 |> 
  dplyr::relocate(
    `Longitud de la red de carreteras`:`Longitud de la red de caminos rurales`, .after = `Total de docentes de educación superior`
  )

hoja4 = hoja4 |> 
  dplyr::relocate(
    `Cobertura de educación preescolar`:`Total de personas en situación de rezago educativo en 2020`, .after = `Total de docentes de educación superior`
  )

hoja4 |>  names()


hoja4 = hoja4 |> 
  dplyr::relocate(
    c(`Ingresos por remesas`, `Porcentaje de ingresos por remesas`), .after = dplyr::last_col()
  )

hoja4 |>  names()




columnas_normal <- c(
  "Total de escuelas",
  "Total de alumnos",
  "Total de docentes",
  "Total de planteles de educación preescolar",
  "Total de alumnos de educación preescolar",
  "Total de docentes de educación preescolar",
  "Total de planteles de educación primaria",
  "Total de alumnos de educación primaria",
  "Total de docentes de educación primaria",
  "Total de planteles de educación secundaria",
  "Total de alumnos de educación secundaria",
  "Total de docentes de educación secundaria",
  "Total de planteles de educación media superior",
  "Total de alumnos de educación media superior",
  "Total de docentes de educación media superior",
  "Total de planteles de educación superior",
  "Total de alumnos de educación superior",
  "Total de docentes de educación superior",
  "Total de personas analfabetas",
  "Grado promedio de escolaridad de la población de 15 años y más",
  "Total de personas en situación de rezago educativo en 2020",
  "Longitud de la red de carreteras",
  "Longitud de la red de carreteras federales",
  "Longitud de la red de carreteras estatales",
  "Longitud de la red de brechas mejoradas",
  "Longitud de la red de caminos rurales",
  "Población total de 12 años y más ocupada",
  "Población de 12 años y más desocupada",
  "Población de 12 años y más económicamente activa",
  "Población femenina de 12 años y más ocupada",
  "Población masculina de 12 años y más ocupada",
  "Población ocupada de 12 años y más que trabaja en la misma entidad federativa",
  # "Población de 12 años y más económicamente activa (con formato)",
  # "Población de 12 años y más ocupada (con formato)",
  # "Población masculina de 12 años y más ocupada (con formato)",
  # "Población total de 12 años y más ocupada (con formato)",
  # "Población de 12 años y más desocupada (con formato)",
  "Total de unidades económicas",
  "Producción bruta total de las unidades económicas (millones de pesos)",
  "Automóviles particulares en circulación",
  "Camiones de pasajeros en circulación",
  "Accidentes de tránsito registrados en el último año",
  "Ingresos por remesas"
)


columnas_porcentajes = c(
  "Cobertura de educación preescolar",
  "Cobertura de educación primaria",
  "Cobertura de educación secundaria",
  "Cobertura de educación media superior",
  "Cobertura de educación superior",
  "Porcentaje de población de 12 años y más económicamente activa",
  "Población de 12 años y más económicamente activa ocupada",
  "Porcentaje de mujeres de 12 años y más económicamente activas ocupadas",
  "Porcentaje de hombres de 12 años y más económicamente activos ocupados",
  "Porcentaje de población de 12 años y más económicamente activa desocupada",
  "Porcentaje de población ocupada de 12 años y más que trabaja en la misma entidad",
  "Porcentaje de trabajadores en el sector primario",
  "Porcentaje de trabajadores en el sector secundario",
  "Porcentaje de trabajadores en el sector terciario dedicado al comercio",
  "Porcentaje de trabajadores en el sector terciario dedicado a los servicios",
  "Porcentaje de ingresos por remesas"
)


hoja4 = hoja4 |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::any_of(c(columnas_normal, columnas_porcentajes)),
      .fns = ~ .x |>  as.numeric()
    )
  )


source("Code/Estructuracion base/Funciones para formateo de texto.R")

hoja4 = formatear_df(
  df = hoja4, 
  columnas = columnas_normal,
  porcentaje = columnas_porcentajes
)


hoja4 = hoja4 |> 
  dplyr::mutate(
    dplyr::across(
      .cols = dplyr::everything(),
      .fns = ~ dplyr::if_else(
        condition = .x |>  is.na(),
        true = "Sin dato",
        false = .x
      )
    )
  )


hoja4 |>  openxlsx::write.xlsx("Outputs/Hojas_canva/Hoja 4.xlsx")
