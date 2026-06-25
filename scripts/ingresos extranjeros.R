pacman::p_load("dplyr", "tidyr", "readxl", "stringi", "stringr", "lubridate", "clipr")



# DF DIC 2025 -----------

# readxl::excel_sheets("../Escritorio/Entradas_2025.xlsx")

entrada_dic_2025_mx =
  readxl::read_excel("../Escritorio/diciembre_2025_entradas.xlsx",
                     sheet = "mexicanos") %>% 
  janitor::clean_names() %>% 
  mutate(across(residentes_en_el_pais:tripulacion_aerea_mexicana, 
                as.double)) %>% 
  pivot_longer(cols = residentes_en_el_pais:tripulacion_aerea_mexicana,
               names_to = "condicion_de_estancia",
               values_to = "total") %>% 
  mutate(clasificacion_de_nacionalidad = "Mexicana",
         ano = 2025,
         mes = "Diciembre") %>% 
  select(!aduana)

entrada_dic_2025_ext =
  readxl::read_excel("../Escritorio/diciembre_2025_entradas.xlsx",
                     sheet = "extranjeros") %>% 
  janitor::clean_names() %>% 
  mutate(across(visitantes_turistas:residentes_permanentes, 
                as.double)) %>% 
  pivot_longer(cols = visitantes_turistas:residentes_permanentes,
               names_to = "condicion_de_estancia",
               values_to = "total") %>% 
  mutate(clasificacion_de_nacionalidad = "Extranjera",
         ano = 2025,
         mes = "Diciembre") %>% 
  select(!aduana)

(entrada_dic_2025 = 
  entrada_dic_2025_mx %>% 
  bind_rows(entrada_dic_2025_ext))

# entrada_2025 =
#   readxl::read_excel("../Escritorio/Entradas_2025.xlsx",
#                      sheet = "Entradas total") %>% 
#   janitor::clean_names()

# Entradas 2026 ----------------

entrada_2026 =
  readxl::read_excel("../Escritorio/Entradas_2026.xlsx",
                     sheet = "Entradas total") %>% 
  janitor::clean_names()

# Puntos - aduanas ------------
puntos_aduanas = 
  read_excel("../Escritorio/puntos_internamiento_aduanas.xlsx") %>% 
  janitor::clean_names() %>% 
  mutate(aduana = gsub("(?i)aduana de(l|) ", "", aduana)) %>% 
  mutate(aduana = case_when(str_detect(aduana, "(?i)aeropuerto.+?int.+?(ciudad|cd).+?m.xico") ~ "A.I.C.M.",
                            T ~ aduana))

df =
  entrada_dic_2025 %>% 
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
  # View()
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
    ((ano = 2025 & mes %in% c("Diciembre"))|
      (ano = 2026 & mes %in% c("Marzo", "Abril", "Mayo"))),
    clasificacion_de_nacionalidad == "Extranjera") %>% 
  filter(tipo_ingreso != "Marítimo")

# Tabla aduanas, periodo tipo ingreso -------
df_1 =
  df %>% 
  group_by(aduana, clasificacion_de_nacionalidad, tipo_ingreso, mes, ano) %>% 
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
    Total = rowSums(across(-c(tipo_ingreso, clasificacion_de_nacionalidad, aduana)), na.rm = TRUE)
  ) %>% 
  mutate(total_2 = sum(Total),.by = aduana) %>% 
  ungroup() %>% 
  arrange(-total_2) %>% 
  select(!total_2)

df_1 %>% View()

df_1 %>%write_clip()

# Principales aduanas ingreso p extranjeras -------

df %>% 
  filter(tipo_ingreso != "Marítimo") %>% 
  count(aduana,
        wt = n, sort = T) %>% 
  mutate(pct = n/sum(n)) %>% 
  mutate(acum = cumsum(pct)) %>% 
  View()

# Principales condiciones de estancia -----

df %>% 
  filter(tipo_ingreso != "Marítimo") %>% 
  count(condicion_de_estancia,
        wt = n, sort = T) %>% 
  mutate(pct = n/sum(n)) %>% 
  mutate(acum = cumsum(pct)) %>% 
  View()

# Ingresos aéreos - terrestres ----------

df %>% 
  filter(tipo_ingreso != "Marítimo") %>% 
  count(tipo_ingreso, wt = n,
        sort = T) %>% View()

# Principales aduanas por tipo de ingreso ------

df %>% 
  filter(tipo_ingreso != "Marítimo") %>% 
  count(aduana, tipo_ingreso, wt = n,
        sort = T) %>% View()



















