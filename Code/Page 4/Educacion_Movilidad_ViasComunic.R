# Educacion por municipio -------------------------------------------------

educacion = readxl::read_excel("Inputs/Page 4/BD_Educacion_2025_2026.xlsx")
educacion = educacion |> 
  dplyr::mutate(cve_mun = ifelse(!is.na(cve_mun),paste0(13, cve_mun),cve_mun)) |> 
  dplyr::rename(CVEGEO = cve_mun, Municipio = nom_mun)

micro_eic2025 <- "../pobliacion_2026_EIC/dat/eic_micro_municipio.csv" |> read.csv()
micro_eic2025 <- micro_eic2025[,-1]
micro_eic2025<- micro_eic2025 |>  dplyr::mutate(SEXO = dplyr::case_when(
  SEXO == 1 ~ "hombres",
  SEXO == 3 ~ "mujeres")) 

niveles_edu <- c(
  "3-5 Preescolar",
  "6-11 Primaria",
  "12-14 Secundaria",
  "15-17 Media superior",
  "18-22 Superior"
)

pob_escolar = micro_eic2025 |>
  dplyr::filter(EDAD >= 3, EDAD <= 22) |>
  dplyr::mutate(
    grupo_edu = cut(
      EDAD,
      breaks = c(3, 6, 12, 15, 18, 23),
      right  = FALSE,
      labels = niveles_edu
    )
  ) |>
  dplyr::group_by(CVE_MUN, grupo_edu, .drop = FALSE) |>
  dplyr::summarise(pob = sum(FACTOR, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(
    CVEGEO = paste0("13", stringr::str_pad(CVE_MUN, width = 3, pad = "0"))
  ) |>
  dplyr::select(CVEGEO, grupo_edu, pob) |>
  tidyr::pivot_wider(
    names_from  = grupo_edu,
    values_from = pob,
    values_fill = 0
  ) |>
  dplyr::arrange(CVEGEO)

educacion = educacion |> 
  dplyr::left_join(pob_escolar, by = dplyr::join_by(CVEGEO)) |> 
  dplyr::mutate(
    cobert_preesc = t_alumn_preesc/`3-5 Preescolar`,
    cobert_prim = t_alumn_prim/`6-11 Primaria` ,
    cobert_sec = t_alumn_sec/`12-14 Secundaria`,
    cobert_med_sup = t_alumn_med_sup/`15-17 Media superior`,
    cobert_educ_sup = t_alumn_educ_sup/`18-22 Superior`
  )

cobertura_estatal = na.omit(educacion) |> 
  dplyr::summarise(
    cobert_preesc = sum(t_alumn_preesc)/sum(`3-5 Preescolar`),
    cobert_prim = sum(t_alumn_prim)/sum(`6-11 Primaria`) ,
    cobert_sec = sum(t_alumn_sec)/sum(`12-14 Secundaria`),
    cobert_med_sup = sum(t_alumn_med_sup)/sum(`15-17 Media superior`),
    cobert_educ_sup = sum(t_alumn_educ_sup)/sum(`18-22 Superior`)
  )
# Vias de Comunicación ----------------------------------------------------

vias_comunicacion = readxl::read_excel("Inputs/Page 4/BD_INFOGRAFIA.xlsx")
vias_comunicacion = vias_comunicacion |> 
  dplyr::left_join(educacion |> dplyr::select(CVEGEO,Municipio),
                    by = dplyr::join_by(Municipio)) |>  
  dplyr::relocate(CVEGEO)

# Movilidad (Veiculos) ----------------------------------------------------

movilidad = readxl::read_excel("Inputs/Page 4/BD_INFOGRAFIA.xlsx",sheet = 2)
movilidad = movilidad |> 
  dplyr::left_join(educacion |> dplyr::select(CVEGEO,Municipio),
                    by = dplyr::join_by(Municipio)) |>  
  dplyr::relocate(CVEGEO)