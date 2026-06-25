pacman::p_load("dplyr", "tidyr", "readxl", "stringi", "stringr", "lubridate")


readxl::excel_sheets("../Escritorio/Entradas_2025.xlsx")

entrada_2025 =
  readxl::read_excel("../Escritorio/Entradas_2025.xlsx",
                     sheet = "Entradas total") %>% 
  janitor::clean_names()

entrada_2026 =
  readxl::read_excel("../Escritorio/Entradas_2026.xlsx",
                     sheet = "Entradas total") %>% 
  janitor::clean_names()

puntos_aduanas = 
  read_excel("../Escritorio/puntos_internamiento_aduanas.xlsx") %>% 
  janitor::clean_names() %>% 
  mutate(aduana = gsub("(?i)aduana de(l|) ", "", aduana)) %>% 
  mutate(aduana = case_when(str_detect(aduana, "(?i)aeropuerto.+?int.+?(ciudad|cd).+?m.xico") ~ "A.I.C.M.",
                            T ~ aduana))

df =
  entrada_2025 %>% 
  bind_rows(entrada_2026) %>% 
  left_join(puntos_aduanas) %>% 
  mutate(
    mes_date = my(
      paste(
        recode(mes,
               Enero = "01",
               Febrero = "02",
               Marzo = "03",
               Abril = "04",
               Mayo = "05",
               Junio = "06",
               Julio = "07",
               Agosto = "08",
               Septiembre = "09",
               Octubre = "10",
               Noviembre = "11",
               Diciembre = "12"
        ),
        ano
      )
    )
  ) %>% 
  mutate(tipo_ingreso = case_when(str_detect(punto_de_internacion, "A\\..+?I\\.|(?i)aer.drom") ~ "Aéreo",
                                  str_detect(punto_de_internacion, "(?i)m.r.t.m") ~ "Marítimo",
                                  str_detect(punto_de_internacion, "(?i)terres|garita|citev") ~ "Terrestre",
                                  T ~ punto_de_internacion)) %>% 
  
  mutate(clasificacion_de_nacionalidad = if_else(str_detect(clasificacion_de_nacionalidad, "(?i)mexican"), "Mexicana", "Extranjera")) %>% 
  # count(tipo_ingreso)
  count(
    aduana,
    # punto_de_internacion = punto_de_internacion,
    tipo_ingreso,
    ano,
    mes,
    mes_date,
    clasificacion_de_nacionalidad, 
    condicion_de_estancia, 
    wt = total, sort = T) %>% 
  filter(
    mes_date >= "2025-11-01",
         clasificacion_de_nacionalidad == "Mexicana") 

df %>% 
  # mutate(
  #   periodo = case_when(
  #     year(mes_date) == 2025 & mes == "Diciembre" ~ "Dic_25",
  #     year(mes_date) == 2026 & mes %in% c("Marzo", "Abril") ~ "Mar_Abr_26",
  #     year(mes_date) == 2026 & mes == "Mayo" ~ "May_26",
  #     TRUE ~ NA_character_
  #   )
  # ) %>% 
  # filter(!is.na(periodo)) %>% 
  count(
    aduana,
    tipo_ingreso,
    periodo = mes_date,
    wt = n
  ) %>% 
  pivot_wider(
    names_from = periodo,
    values_from = n,
    values_fill = 0
  ) 

df_1 =
  df %>% 
  group_by(punto_de_internacion, clasificacion_de_nacionalidad, mes, ano) %>% 
  summarise(n = sum(n), .groups = "drop") %>% 
  mutate(
    mes = factor(
      mes,
      levels = c(
        "Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio",
        "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre"
      )
    )
  ) %>% 
  arrange(ano, mes) %>% 
  pivot_wider(
    names_from = c(ano, mes),
    values_from = n,
    values_fill = 0,
    names_sort = TRUE
  ) %>% 
  mutate(
    Total = rowSums(across(-c(clasificacion_de_nacionalidad, punto_de_internacion)), na.rm = TRUE)
  ) %>% 
  arrange(-Total) 

df_1 %>% View()


library(clipr)






df %>% 
  count(aduana,
        tipo_ingreso,
        wt = n, sort = T) %>% 
  write_clip()


write_clip(df %>% count(aduana,
                        clasificacion_de_nacionalidad,
                        condicion_de_estancia, wt = n, sort = T) %>% 
             group_by(condicion_de_estancia) %>% 
             mutate(pct = n/sum(n)) %>% 
             pivot_wider(names_from = condicion_de_estancia, 
                         values_from = c(pct,n))  )



write_clip(df %>% count(aduana,
                        tipo_ingreso,
                        wt = n, sort = T) %>% 
             group_by(tipo_ingreso) %>% 
             mutate(pct = n/sum(n)) %>% 
             pivot_wider(names_from = tipo_ingreso, 
                         values_from = c(pct,n))  )


