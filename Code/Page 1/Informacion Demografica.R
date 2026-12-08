#### Propuesta de trabajo ####
### Definimos grupos de variables. Por ejemplo, 
  ### Hoja 1 - Información Geográfica,
  ### Hoja 1 - Información Demográfica,
  ### Hoja 1 - Información Migratoria

### Al inicio, se consumen las fuentes de información. Propongo que se utilice el BUIE/BUIG

#### Hoja 1 - Información Geográfica ####

#source("../../Reutilizables/Postgres_BUIG/conexion_buie.R") ##Contraseña va a cambiar cada mes
source("../../Reutilizables/Postgres_BUIG/conexion_buig.R") ##No durará para siempre

cartografia_13_mun_2025=st_read(buig,"cartografia_13_mun_2025")
cartografia_13_loc_2025=st_read(buig,"cartografia_13_loc_2025")
eic_2025_h=DBI::dbReadTable(conn = buig,name = "encuesta_intercensal_2025")
eic_2025_h=eic_2025_h |> 
  dplyr::mutate(CVEGEO=substr(CVEGEO,1,5))
dicc_eic_2025=get_col_descriptions(connection = buig,table_name = "encuesta_intercensal_2025")
micro_eic_2025_h=dplyr::tbl(src = buig,"microdatos_encuesta_intercensal_2025")
nacimientos_2025=DBI::dbReadTable(conn = buig,name = "estadistica_nacimientos_2025")
regiones=st_read(buig,"regionalizacion")
microdatos_catalogo_ent_pais=st_read(buig,'microdatos_catalogo_ent_pais')
microdatos_catalogo_ent_pais$DESCRIPCION[microdatos_catalogo_ent_pais$DESCRIPCION=='México']='Estado de México'
conapo_intensidad_migratoria_municipal=st_read(buig,'conapo_intensidad_migratoria_municipal')
hoja_1=list()
hoja_1[['info_geo']]=cartografia_13_mun_2025 |> 
  dplyr::select(CVEGEO,NOMGEO) |> 
  st_drop_geometry() |> 
  dplyr::left_join(y = regiones |> dplyr::select(nom_mun,region) |> st_drop_geometry(),
                   by=dplyr::join_by(NOMGEO==nom_mun))
### dicc_eic_2025 contiene todas las variables disponibles de la EIC. 
### Agregamos las variables
##### superficie ######
hoja_1[['info_geo']]=hoja_1[['info_geo']] |> 
  dplyr::left_join(
    y=cartografia_13_mun_2025 |> 
      dplyr::select(CVEGEO,geometry) |> 
      dplyr::mutate(superficie_km2=round(as.numeric(sf::st_area(geometry))/(1000**2) ,2)) |> 
      st_drop_geometry(),
    by=dplyr::join_by(CVEGEO)
  )
##### densidad ######
hoja_1[['info_geo']]=hoja_1[['info_geo']] |> 
  dplyr::left_join(
    cartografia_13_mun_2025 |> 
      dplyr::select(CVEGEO,geometry) |> 
      dplyr::mutate(superficie_km2=round(as.numeric(sf::st_area(geometry))/(1000**2) ,2)) |> 
      st_drop_geometry() |> 
      dplyr::left_join(y = eic_2025_h |> dplyr::select(CVEGEO,POBTOT) ,by=dplyr::join_by(CVEGEO)) |> 
      dplyr::mutate(densidad_hab_km2=round(POBTOT/superficie_km2,2)) |> 
      dplyr::select(CVEGEO,densidad_hab_km2,POBTOT),
    by=dplyr::join_by(CVEGEO)
  )
##### localidades ######
hoja_1[['info_geo']]=hoja_1[['info_geo']] |> 
  dplyr::left_join(
    cartografia_13_loc_2025 |> 
      st_drop_geometry() |> 
      dplyr::mutate(CVEGEO=substr(CVEGEO,1,5)) |> 
      dplyr::group_by(CVEGEO,AMBITO) |> 
      dplyr::count() |> 
      tidyr::pivot_wider(names_from = AMBITO,names_prefix = "locs_",values_from = n),
    by=dplyr::join_by(CVEGEO)
  )
##### población ######
POBTOT_HGO=eic_2025_h$POBTOT |> sum()
hoja_1[['info_geo']]=hoja_1[['info_geo']] |> 
  dplyr::left_join(
    micro_eic_2025_h |> 
      dplyr::select(CVEGEO,CVE_MUN,LOC50K,FACTOR,TAMLOC) |> 
      dplyr::mutate(TAMLOC_2500=ifelse(TAMLOC==1,'rural','urbana')) |> 
      dplyr::group_by(CVEGEO,TAMLOC_2500) |> 
      dplyr::summarise(FACTOR=sum(FACTOR)) |> 
      tidyr::pivot_wider(names_from = TAMLOC_2500,names_prefix = "pob_",
                         values_from = FACTOR,values_fill = 0) |>
      dplyr::collect() |> 
      dplyr::mutate(CVEGEO=as.character(CVEGEO)), 
    by=dplyr::join_by(CVEGEO)
  ) |> 
  dplyr::mutate(porcentaje_POBTOT=paste0(round(100*POBTOT/POBTOT_HGO,2),"%"),
                porcentaje_pob_rural= paste0(round(100*pob_rural/POBTOT,2),"%"),
                porcentaje_pob_urbana=paste0((100-round(100*pob_rural/POBTOT,2)),"%")## Para que siempre sume 100
                )

# Hoja 1 - Indicadores demográficos ---------------------------------------

hoja_1[['info_demo']]=hoja_1[['info_geo']] |> 
  dplyr::select(CVEGEO)
### Hoja 1 - Información Migratoria ----
hoja_1[['info_migratoria']]=cartografia_13_mun_2025 |> 
  dplyr::select(CVEGEO,NOMGEO) |> 
  st_drop_geometry() |> 
  dplyr::left_join(y = regiones |> dplyr::select(nom_mun,region) |> st_drop_geometry(),
                   by=dplyr::join_by(NOMGEO==nom_mun))

hoja_1[['info_migratoria']]=hoja_1[['info_migratoria']] |> 
  dplyr::left_join(
    micro_eic_2025_h |> 
      dplyr::select(CVEGEO,ENT_PAIS_RES_5A,MUN_RES_5A,CAUSA_MIG_C,FACTOR) |> 
      dplyr::group_by(CVEGEO,ENT_PAIS_RES_5A) |> 
      dplyr::summarise(FACTOR=sum(FACTOR)) |> 
      dplyr::collect() |> 
      dplyr::mutate(CVEGEO=as.character(CVEGEO)) |> 
      dplyr::ungroup() |> 
      dplyr::filter(!is.na(ENT_PAIS_RES_5A) & (ENT_PAIS_RES_5A)!=13 & ENT_PAIS_RES_5A<900) |> 
      dplyr::group_by(CVEGEO) |> 
      dplyr::summarise(POB_NAC_OTRO_PAIS=sum(FACTOR,na.rm = T)),
    by=dplyr::join_by(CVEGEO)
  )
hoja_1[['info_migratoria']]=hoja_1[['info_migratoria']] |> 
  dplyr::left_join(
    hoja_1[['info_geo']] |> dplyr::select(CVEGEO,POBTOT),
    by=dplyr::join_by(CVEGEO)
  ) |> 
  dplyr::mutate(POBTOT=round(100*POB_NAC_OTRO_PAIS/POBTOT,5) ) |> 
  dplyr::rename(PORC_POB_NAC_OTRO_PAIS=POBTOT)
hoja_1[['info_migratoria']]=hoja_1[['info_migratoria']] |> 
  dplyr::left_join(
    micro_eic_2025_h |> 
      dplyr::select(CVEGEO,ENT_PAIS_RES_5A,MUN_RES_5A,CAUSA_MIG_C,FACTOR) |> 
      dplyr::group_by(CVEGEO,ENT_PAIS_RES_5A) |> 
      dplyr::summarise(FACTOR=sum(FACTOR)) |> 
      dplyr::collect() |> 
      dplyr::mutate(CVEGEO=as.character(CVEGEO)) |> 
      dplyr::ungroup() |> 
      dplyr::filter(!is.na(ENT_PAIS_RES_5A) & 
                      (ENT_PAIS_RES_5A)!=13 & 
                      ENT_PAIS_RES_5A<900) |> 
      dplyr::left_join(y = microdatos_catalogo_ent_pais,by = dplyr::join_by(ENT_PAIS_RES_5A==CLAVE)) |> 
      dplyr::group_by(CVEGEO) |> 
      dplyr::arrange(dplyr::desc(FACTOR)) |> 
      dplyr::slice_head(n=3) |> dplyr::group_by(CVEGEO) |> 
      dplyr::mutate(row_number=dplyr::row_number())|> 
      dplyr::rename(VALOR=FACTOR) |> 
      tidyr::pivot_wider(id_cols = CVEGEO,
                         names_from = row_number,
                         values_from = c(DESCRIPCION,VALOR),##Falta renombrar los códigos por el nombre de la entidad
                         names_glue = "PRINCIPAL_ENTIDAD_{.name}"), 
    by=dplyr::join_by(CVEGEO)
  )

hoja_1[['info_migratoria']]=hoja_1[['info_migratoria']] |> 
  dplyr::left_join(y = hoja_1[['info_geo']] |> dplyr::select(CVEGEO,POBTOT),
                   by = dplyr::join_by(CVEGEO)) |> 
  dplyr::mutate(PRINCIPAL_ENTIDAD_VALOR_1=paste0(PRINCIPAL_ENTIDAD_VALOR_1,' (',round(100*PRINCIPAL_ENTIDAD_VALOR_1/POBTOT,2),'%)' )) |> 
  dplyr::mutate(PRINCIPAL_ENTIDAD_VALOR_2=paste0(PRINCIPAL_ENTIDAD_VALOR_2,' (',round(100*PRINCIPAL_ENTIDAD_VALOR_2/POBTOT,2),'%)' )) |> 
  dplyr::mutate(PRINCIPAL_ENTIDAD_VALOR_3=paste0(PRINCIPAL_ENTIDAD_VALOR_3,' (',round(100*PRINCIPAL_ENTIDAD_VALOR_3/POBTOT,2),'%)' )) |> 
  dplyr::mutate(dplyr::across(.cols = POB_NAC_OTRO_PAIS:POBTOT,.fns = ~ tidyr::replace_na(as.character(.x), "Sin dato")))

hoja_1[['info_migratoria']]$PRINCIPAL_ENTIDAD_VALOR_1[hoja_1[['info_migratoria']]$PRINCIPAL_ENTIDAD_VALOR_1=='NA (NA%)']='Sin dato'
hoja_1[['info_migratoria']]$PRINCIPAL_ENTIDAD_VALOR_2[hoja_1[['info_migratoria']]$PRINCIPAL_ENTIDAD_VALOR_2=='NA (NA%)']='Sin dato'
hoja_1[['info_migratoria']]$PRINCIPAL_ENTIDAD_VALOR_3[hoja_1[['info_migratoria']]$PRINCIPAL_ENTIDAD_VALOR_3=='NA (NA%)']='Sin dato'

hoja_1[['info_migratoria']]=hoja_1[['info_migratoria']] |> 
  dplyr::left_join(y=conapo_intensidad_migratoria_municipal |> 
                     dplyr::filter(cve_ent==13) |> 
                     dplyr::select(cve_mun,iim_dp2,gim_dp2) |>
                     dplyr::mutate(CVEGEO=as.character(cve_mun)) |> 
                     dplyr::select(-cve_mun) |> 
                     dplyr::rename(ind_int_migrat_2020=iim_dp2,
                                   gra_int_migrat_2020=gim_dp2),by=dplyr::join_by(CVEGEO)) |> 
  dplyr::select(-POBTOT)
#1. Tasa de natalidad ----------------------------------------------------
### Fórmula:
  ### 1000* Num_nacimientos en un año determinado / tot_pob(hombres y mujeres) (por cada 1000 habitantes)
tasa_natalidad = eic_2025_h |>
  dplyr::distinct(CVEGEO, POBTOT) |>
  dplyr::collect() |>
  dplyr::mutate(CVEGEO = as.character(CVEGEO)) |>
  dplyr::left_join(
    y = micro_eic_2025_h |>
      dplyr::select(CVEGEO, HIJOS_NAC_VIVOS, FACTOR, FECHA_NAC_A) |>
      dplyr::filter(!is.na(FECHA_NAC_A), FECHA_NAC_A == 2025) |>
      dplyr::group_by(CVEGEO) |>
      dplyr::summarise(
        HIJOS_NAC_VIVOS = sum(HIJOS_NAC_VIVOS * FACTOR, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::collect() |>
      dplyr::mutate(CVEGEO = as.character(CVEGEO)),
    by = "CVEGEO"
  ) |>
  dplyr::mutate(
    HIJOS_NAC_VIVOS = tidyr::replace_na(HIJOS_NAC_VIVOS, 0),
    tasa_natalidad  = 1000 * HIJOS_NAC_VIVOS / POBTOT
  )
#2.Tasa de fecundidad ----------------------------------------------------
### Fórmula:  
### 1000* Num_nacimientos / tot_pob(solo mujeres en edad fertil) (por cada 1000 habitantes(mujeres))
tasa_fecundidad = eic_2025_h |>
  dplyr::distinct(CVEGEO, P_15A49_F) |>
  dplyr::collect() |>
  dplyr::mutate(CVEGEO = as.character(CVEGEO)) |>
  dplyr::left_join(
    y = micro_eic_2025_h |>
      dplyr::select(CVEGEO, HIJOS_NAC_VIVOS, FACTOR, FECHA_NAC_A) |>
      dplyr::filter(!is.na(FECHA_NAC_A), FECHA_NAC_A == 2025) |>
      dplyr::group_by(CVEGEO) |>
      dplyr::summarise(
        HIJOS_NAC_VIVOS = sum(HIJOS_NAC_VIVOS * FACTOR, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::collect() |>
      dplyr::mutate(CVEGEO = as.character(CVEGEO)),
    by = "CVEGEO"
  ) |>
  dplyr::mutate(
    HIJOS_NAC_VIVOS = tidyr::replace_na(HIJOS_NAC_VIVOS, 0),
    tasa_fecundidad  = 1000 * HIJOS_NAC_VIVOS / P_15A49_F
  )
#3. Tasa de Mortalidad ---------------------------------------------------
#Formula: TM= (Defun_de_Habitantes/PobTotal)*1000
defunciones = sf::st_read("Inputs/Page 1/defunciones_base_datos_2025_dbf /DEFUN25.dbf")

defunciones_hgo = defunciones |> 
  dplyr::filter(ENT_RESID == "13") |> # Personas que vivian en Hidalgo
  dplyr::mutate(CVEGEO = paste0(ENT_RESID,MUN_RESID)) |> # Clave Geo
  dplyr::group_by(CVEGEO) |> 
  dplyr::summarise(DEFUN_MUN = dplyr::n()) |> #Cuenta personas por municipio
  dplyr::left_join(y = eic_2025_h |> dplyr::select(CVEGEO,POBTOT) ,by=dplyr::join_by(CVEGEO)) |> 
  dplyr::mutate(TASA_MORT = 1000*DEFUN_MUN/POBTOT) #Tasa de Mortalidad

#4. Tasa de Crecimiento Natural ---------------------------------------------
#Formula: TCN = Tasa_Bruta_Natalidad - Tasa_Bruta_Mortalidad (esto es por cada 1000 hab)
tasa_crecimiento_nat = tasa_natalidad |> dplyr::select(CVEGEO,tasa_natalidad) |> 
  dplyr::rename(TASA_NATALIDAD = tasa_natalidad) |> 
  dplyr::left_join(defunciones_hgo |> dplyr::select(CVEGEO,TASA_MORT),
                 by = dplyr::join_by(CVEGEO)) |> 
  dplyr::mutate(TASA_CRECI_NAT = TASA_NATALIDAD - TASA_MORT)

#5. Tasa de Crecimiento Total -----------------------------------------------
# Formula: TCT = 100*(POB2026-POB2025)/POB2025
crecimiento = read.csv("Inputs/Page 1/pobproy_quinq1.csv")
crecimiento_h = crecimiento |> 
  dplyr::filter(NOM_ENT == "Hidalgo", ANO %in% c(2025, 2026)) |> 
  dplyr::group_by(CLAVE, ANO) |> 
  dplyr::summarise(POBTOT = sum(POB_TOTAL, na.rm = TRUE), .groups = "drop") |> 
  tidyr::pivot_wider(
    names_from  = ANO,
    values_from = POBTOT,
    names_prefix = "POB_"
  ) |> 
  dplyr::mutate(TCT = 100*(POB_2026 - POB_2025) / POB_2025)
crecimiento_h$CLAVE = as.character(crecimiento_h$CLAVE)
crecimiento_h = crecimiento_h |> dplyr::rename(CVEGEO = CLAVE)
#6. Poblacion con discapacidad y condiciones mentales -----------------------
#funcion recuperada de Code/Page2/Vivienda (Lalo 2026) pues la inf. se encuentra en la EIC
extrae_inf_por_municipio = function(
    columnas,
    datos_base = eic_2025_h,
    diccionario_base = dicc_eic_2025
) {
  if (
    !is.character(columnas) ||
    length(columnas) == 0 ||
    anyNA(columnas) ||
    any(!nzchar(columnas))
  ) {
    stop("`columnas` debe ser un vector de nombres de columnas no vacío.")
  }
  
  if (anyDuplicated(columnas)) {
    stop("`columnas` no debe contener nombres repetidos.")
  }
  
  columnas_datos = c("CVEGEO", columnas)
  columnas_faltantes = setdiff(columnas_datos, names(datos_base))
  
  if (length(columnas_faltantes) > 0) {
    stop(
      "No se encontraron en `datos` estas columnas: ",
      paste(columnas_faltantes, collapse = ", ")
    )
  }
  
  columnas_diccionario = c("column_name", "column_description")
  if (!all(columnas_diccionario %in% names(diccionario_base))) {
    stop("`diccionario` debe contener `column_name` y `column_description`.")
  }
  
  datos_apartado = datos_base |> 
    dplyr::select(CVEGEO, dplyr::all_of(columnas))
  
  diccionario_seleccionado = diccionario_base |> 
    dplyr::filter(column_name %in% columnas)
  
  nombres_diccionario = as.character(diccionario_seleccionado$column_name)
  if (anyDuplicated(nombres_diccionario)) {
    stop("El diccionario contiene más de una descripción para alguna columna solicitada.")
  }
  
  columnas_sin_descripcion = setdiff(columnas, nombres_diccionario)
  if (length(columnas_sin_descripcion) > 0) {
    stop(
      "No se encontraron descripciones en el diccionario para: ",
      paste(columnas_sin_descripcion, collapse = ", ")
    )
  }
  
  diccionario_ordenado = diccionario_seleccionado[
    match(columnas, nombres_diccionario),
    ,
    drop = FALSE
  ]
  descripciones = as.character(diccionario_ordenado$column_description)
  
  if (anyNA(descripciones) || any(!nzchar(stringr::str_trim(descripciones)))) {
    stop("El diccionario contiene descripciones vacías para alguna columna solicitada.")
  }
  
  nombres_salida = c("CVEGEO", descripciones)
  if (anyDuplicated(nombres_salida)) {
    stop("Las descripciones deben ser únicas para evitar nombres de columna duplicados.")
  }
  
  names(datos_apartado) = nombres_salida
  
  datos_apartado |> 
    dplyr::mutate(
      CVEGEO = CVEGEO |> 
        as.character() |> 
        substr(start = 1, stop = 5) |> 
        stringr::str_squish()
    )
}

POB_DISC_CONDMENTAL = extrae_inf_por_municipio(
  columnas = c(
  "PCLIM_PMEN",
  "PCON_DISC"
  )
)

# Datos de ploblacion por edad --------------------------------------------

POBLACION = extrae_inf_por_municipio(
  columnas = c(
    "POBFEM",
    "POBMAS",
    "POBTOT",
    "PCN_P3YM_HLI",
    "PCN_POB_IND"))

POBLACION <- POBLACION |>
  dplyr::mutate(
    dplyr::across(
      c(`Porcentaje de población de 3 años y más que habla lengua indígena`,
        `Porcentaje de población que se considera indígena`),
      ~ suppressWarnings(as.numeric(.x))
    )
  ) |>
  dplyr::mutate(
    `Población de 3 años y más que habla lengua indígena` =
      `Población en viviendas particulares habitadas` *
      `Porcentaje de población de 3 años y más que habla lengua indígena` / 100,
    `Población que se considera indígena` =
      `Población en viviendas particulares habitadas` *
      `Porcentaje de población que se considera indígena` / 100
  )
#codigo para extraer la informacion por grupos de la EIC
micro_eic2025 <- "Inputs/Page 1/eic_micro_municipio.csv" |> read.csv()

pob_municipio <- micro_eic2025 |>
  dplyr::mutate(
    inf_0_14   = EDAD >= 0  & EDAD <= 14,
    jov_15_29  = EDAD >= 15 & EDAD <= 29,
    may_18     = EDAD >= 18,
    may_60     = EDAD >= 60
  ) |>
  dplyr::group_by(CVE_MUN) |>
  dplyr::summarise(
    `Población Infantil 0-14`  = sum(FACTOR[inf_0_14],  na.rm = TRUE),
    `Población Juvenil 15-29` = sum(FACTOR[jov_15_29], na.rm = TRUE),
    `Población Mayor de 18`    = sum(FACTOR[may_18],    na.rm = TRUE),
    `Población de 60 y más`    = sum(FACTOR[may_60],    na.rm = TRUE),
    .groups = "drop") |> 
  dplyr::mutate(CVE_MUN = sprintf("13%03d", as.integer(CVE_MUN))) |> 
  dplyr::rename(CVEGEO = CVE_MUN)

POBLACION = POBLACION |> 
  dplyr::left_join(pob_municipio, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::mutate(
    `Porcentaje de la Población Hombres` = Hombres/`Población en viviendas particulares habitadas`,
    `Porcentaje de la Población Mujeres` = Mujeres/`Población en viviendas particulares habitadas`
  )
# Agrupa toda la inf demografica en un solo objeto ------------------------
INF_DEMOGRAF = tasa_crecimiento_nat |> 
  dplyr::left_join(tasa_fecundidad,by = dplyr::join_by(CVEGEO)) |> 
  dplyr::left_join(crecimiento_h, by = dplyr::join_by(CVEGEO)) |>
  dplyr::left_join(POB_DISC_CONDMENTAL, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::left_join(POBLACION, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::left_join(hoja_1[["info_geo"]], by = dplyr::join_by(CVEGEO)) |> 
  dplyr::left_join(hoja_1[["info_migratoria"]] |> dplyr::select(-NOMGEO,-region), by = dplyr::join_by(CVEGEO))

INF_DEMOGRAF = INF_DEMOGRAF |> 
  dplyr::select(-c(
    P_15A49_F, HIJOS_NAC_VIVOS,POB_2025,
    POB_2026,`Población en viviendas particulares habitadas`))
names(INF_DEMOGRAF)

INF_DEMOGRAF |> writexl::write_xlsx(path = "Outputs/Page 1/Inf_Demografica.xlsx")
