#SETUP ------
##abrir paquetes
library(tidyverse)
library(googledrive)
library(googlesheets4)
library(archive)
library(data.table)
library(readxl)
library(openxlsx)

gs4_auth("gerenciaepicaba@gmail.com")
drive_auth("gerenciaepicaba@gmail.com")

rm(list = ls())
gc()

## Definición de cortes bes ----
semana_corte_bes <- 1
anios <- c(2025,2026)

## Definición de cortes indicador ----
semana_corte <- 52
anios_corte <- c(2025,2026)


# ____________________________ ----

# BASES AGRUPADAS CLINICAS SNVS ----

## CLI AGRUPADA ----
#importar base
files <- drive_ls("https://drive.google.com/drive/folders/1fZoE3KCLjTCoH83BpS8nlhRegFxdwy3y")

files <- files %>% 
  filter(str_detect(name,"CLI_P02")) %>% 
  filter(!str_detect(name,"INTERNACIONES"))

for(i in 1:nrow(files)){
  drive_download(files$id[i], overwrite = TRUE)
}

#ver si el nominal está siempre en la misma carpeta de drive

#descomprimir
local_files <- list.files(pattern = ".rar")

for(i in 1:length(local_files)){
  archive_extract(local_files[i], dir = "input")
}

file.remove(local_files)

#read_local_files
local_files <- list.files("./input")

local_files <- local_files[str_detect(local_files,"CLI_P02")]

CABA_CLI_01 <- fread(paste0("./input/",local_files[1]), encoding = "Latin-1", na.strings = "")
CABA_CLI_02 <- fread(paste0("./input/",local_files[2]), encoding = "Latin-1", na.strings = "")
CABA_CLI_03 <- fread(paste0("./input/",local_files[3]), encoding = "Latin-1", na.strings = "")



CABA_CLI <- rbind(CABA_CLI_01, CABA_CLI_02, CABA_CLI_03)
CABA_CLI <- unique(CABA_CLI)
rm(CABA_CLI_01,CABA_CLI_02,CABA_CLI_03)


## Condicional - EXPLORACION DE VARIABLES ----
necesaria <- "no"

if(necesaria == "si"){
  #sistematizar variables
  
  resumen <- tibble(
    variable = colnames(CABA_CLI),
    class = NA,
    cantidad_valores = NA,
    distinct = NA,
    detalle_menos_5 = NA
  )
  
  
  for(i in 1:nrow(resumen)){
    tmp <- CABA_CLI %>% 
      select(resumen$variable[i])
    
    class <- class(unlist(tmp[,1]))
    cantidad <- sum(!is.na(tmp[,1]), na.rm = TRUE)
    cantidad_valores_distintos <- tmp %>% 
      distinct() %>% 
      summarise(
        cant = n()
      )
    
    cantidad_valores_distintos <- cantidad_valores_distintos$cant[1]
    
    if(cantidad_valores_distintos < 16){
      valores <- tmp %>% 
        distinct()
      valores <- unlist(valores[,1])
      valores = paste0(valores, collapse =  " / ")
    } else {
      valores <- "gran cantidad"
    }
    
    resumen$class[i] = class
    resumen$cantidad_valores[i] = cantidad
    resumen$distinct[i] = cantidad_valores_distintos
    resumen$detalle_menos_5[i] = valores
    
    
    
  }
}

# NORMALIZAR EVENTOS ----

## Importación de eventos normalizados ----

CABA_CLI <- CABA_CLI %>% 
  mutate(
    GRUPO_EVENTO = NOMBREGRPEVENTOAGRP,
    EVENTO = NOMBREEVENTOAGRP,
    recla_notificacion = "cli_agrp"
  )

ref_grupo_eventos <- CABA_CLI %>% 
  group_by(GRUPO_EVENTO,EVENTO,recla_notificacion) %>% 
  summarise()

#ver si nuevas variables en grupo
ref_grupo_eventos_online <- read_sheet(sheet = "ref_EVENTOS_GRUPOS_UNIFICADO",
                                       ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/",
                                       ) #skip = 1

no_ref_gpo <- anti_join(ref_grupo_eventos,ref_grupo_eventos_online)

if(nrow(no_ref_gpo != 0)){
    sheet_append(no_ref_gpo,
               sheet = "ref_EVENTOS_GRUPOS_UNIFICADO",
               ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")
  browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=780213296")
  stop("revisar ref cli agrupada")
  } else {
  CABA_CLI <- left_join(CABA_CLI,ref_grupo_eventos_online)
  rm(no_ref_gpo,ref_grupo_eventos,ref_grupo_eventos_online)
}

## Normalizar tipo efector carga ----

ref_tipos_efectores <- CABA_CLI %>% 
  group_by(ORIGEN,PROVINCIA) %>% 
#  group_by(ESTABLECIMIENTO_CARGA,PROVINCIA_CARGA) %>% 
  summarise()

ref_efectores_online <- read_sheet(sheet = "ref_ESTABLECIMIENTO_CARGA",
                                   ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")

ref_efectores_online <- ref_efectores_online %>% 
  rename(ORIGEN = ESTABLECIMIENTO_CARGA,
         PROVINCIA = PROVINCIA_CARGA)

no_ref_efectores<- anti_join(ref_tipos_efectores,
                             ref_efectores_online)

if(nrow(no_ref_efectores != 0)){
  sheet_append(no_ref_efectores,
               sheet = "ref_ESTABLECIMIENTO_CARGA",
               ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")
  browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1076825443")
  stop("clasificaciones tipos de efector")
} else {
  CABA_CLI <- left_join(CABA_CLI,ref_efectores_online)
  rm(no_ref_efectores,ref_tipos_efectores,ref_efectores_online)
}

CABA_CLI <- CABA_CLI %>% 
  mutate(tipo_efector = case_when(carga_indicador == "caba_publico" ~ "caba publico",
                                  carga_indicador == "caba_privado" ~ "caba privado / otro",
                                  carga_indicador == "caba_otros" ~ "caba privado / otro",
                                  TRUE ~ "otros"))
#pedido guti
#agrupado_CLI_GUTI <- CABA_CLI %>% 
#  filter(str_detect(ORIGEN,"GUTI")) %>% 
#  filter(ANIO %in% c(2021,2022, 2023))
#agrupado_CLI_GUTI %>% 
#  write.xlsx(file = "./output/agrupado_CLI_GUTI_2021_2022_2023.xlsx")

# EXTRACCION INDICADORES ----
indicadores_cli <- CABA_CLI %>% 
  mutate(
    residente_bes = case_when(RESIDENTE == "SI"  ~ "RESIDENTE",
                              RESIDENTE == "NO"  ~ "NO RESIDENTE",
                              TRUE ~ "RESIDENTE")
  ) %>% 

  rename(sepi_bes = SEMANA,
         anio_bes = ANIO) %>% 
  filter(considerar_indicador == "SI") %>% 
  group_by(grupo_indicador,evento_indicador,sepi_bes,anio_bes,
           residente_bes,tipo_efector) %>% 
  summarise(cantidad_notificaciones = sum(CANTIDAD, na.rm = TRUE),
            cantidad_conf_prob = sum(CANTIDAD, na.rm = TRUE),
            n_efectores_semana = n_distinct(ORIGEN,na.rm = TRUE)) %>% 
  ungroup()

indicadores_efectores_cli <- CABA_CLI %>% 
  group_by(grupo_indicador,evento_indicador,tipo_efector) %>% 
  summarise(
    detalle_efectores_notifican = paste0(unique(ORIGEN), collapse = " / "),
    cantidad_efectores_notifican = n_distinct(ORIGEN)
  ) %>% 
  ungroup()

indicadores_cli <- left_join(indicadores_cli,indicadores_efectores_cli)

# RESUMEN CLI AGRUPADO ----

resumen_indicador <- indicadores_cli %>% 
  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios_corte) %>% 
  filter(residente_bes == "RESIDENTE") %>%
  arrange(anio_bes) %>% 
#  filter(considerar_evento == "SI") %>% 
  group_by(anio_bes,grupo_indicador,evento_indicador) %>% 
  summarise(
    cantidad_notificaciones = sum(cantidad_notificaciones, na.rm = TRUE),
    cantidad_conf_prob = sum(cantidad_conf_prob, na.rm = TRUE)
  ) %>% 
  pivot_wider(names_from = anio_bes, values_from = c(cantidad_notificaciones,cantidad_conf_prob), values_fill = 0)

formato_indicador <- indicadores_cli %>% 
#  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios_corte) %>% 
  filter(residente_bes == "RESIDENTE") %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_indicador,evento_indicador) %>% 
  summarise()

resumen_indicador <- left_join(formato_indicador,resumen_indicador)

resumen_indicador[is.na(resumen_indicador)] <- 0

## subir resultados ----
info_indicador <- tibble(
  archivo_origen = files$name[1],
  semana_corte = semana_corte,
  comparacion_anios = paste0(anios_corte, collapse = " / ")
)

range_write(
  ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
  data = info_indicador,
  sheet = "resumen_agrupados",
  range = "A1",
  reformat = FALSE
)

range_write(
  ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
  data = resumen_indicador,
  sheet = "resumen_agrupados",
  range = "A4",
  reformat = FALSE
)

#browseURL("https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0")


# RESUMEN BES CLI AGRUPADO ----
resumen_bes_publicar <- CABA_CLI %>% 
  rename(sepi_bes = SEMANA,
         anio_bes = ANIO) %>% 
  mutate(residente_bes = case_when(RESIDENTE == "SI"  ~ "RESIDENTE",
                              RESIDENTE == "NO"  ~ "NO RESIDENTE",
                              TRUE ~ "RESIDENTE")) %>% 
    
  filter(sepi_bes %in% 1:semana_corte_bes) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>%
  arrange(anio_bes) %>% 
#  filter(considerar_evento == "SI") %>% 
  group_by(anio_bes,grupo_de_eventos_bes,evento_bes) %>% 
  summarise(
    cantidad_notificaciones = sum(CANTIDAD,na.rm = TRUE)
  ) %>% 
  pivot_wider(names_from = anio_bes, values_from = cantidad_notificaciones, values_fill = 0)

resumen_bes_publicar_formato <- CABA_CLI %>% 
  rename(sepi_bes = SEMANA,
         anio_bes = ANIO) %>% 
  mutate(residente_bes = case_when(RESIDENTE == "SI"  ~ "RESIDENTE",
                                   RESIDENTE == "NO"  ~ "NO RESIDENTE",
                                   TRUE ~ "RESIDENTE")) %>% 
  
#  filter(sepi_bes %in% 1:semana_corte_bes) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>%
  arrange(anio_bes) %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_de_eventos_bes,evento_bes) %>% 
  summarise() %>% 
  ungroup()

resumen_bes_publicar <- left_join(resumen_bes_publicar_formato,resumen_bes_publicar)

resumen_bes_publicar <- resumen_bes_publicar %>% 
  filter(!is.na(grupo_de_eventos_bes))

resumen_bes_publicar[is.na(resumen_bes_publicar)] <- 0

## subir resultados ----
info_bes <- tibble(
  archivo_origen = files$name[1],
  semana_corte = semana_corte_bes,
  comparacion_anios = paste0(anios, collapse = " / ")
)

range_write(
  ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
  data = info_bes,
  sheet = "resumen_bes_agrupados",
  range = "A1",
  reformat = FALSE
)

range_write(
  ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
  data = resumen_bes_publicar,
  sheet = "resumen_bes_agrupados",
  range = "A4",
  reformat = FALSE
)

#browseURL("https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0")

saveRDS(CABA_CLI,
        "./output/CABA_CLI_AGRUPADO.RDS")
# RESUMEN EVALUADO CLI AGRUPADO ----

#resumen_indicador_b <- CABA_CLI %>%
#  mutate(
#    residente_bes = case_when(RESIDENTE == "SI"  ~ "RESIDENTE",
#                              RESIDENTE == "NO"  ~ "NO RESIDENTE",
#                              TRUE ~ "RESIDENTE")
#  ) %>% 
#  mutate(sepi_bes = SEMANA,
#         anio_bes = ANIO) 

#resumen_indicador_b <- resumen_indicador_b %>% 
#  filter(sepi_bes %in% 1:semana_corte) %>% 
#  filter(anio_bes %in% anios) %>% 
#  filter(residente_bes == "RESIDENTE") %>%
#  arrange(anio_bes) %>% 
#  #  filter(considerar_evento == "SI") %>% 
#  group_by(GRUPO_EVENTO,
#           EVENTO,
#           recla_notificacion,
#           ev_evento_diana,
#           ev_tipo_vigilancia,
#           ev_lugar_tto,
#           ev_agente,
#           ev_nombre_agente,
#           anio_bes) %>% 
#  summarise(
#    cantidad_notificaciones = sum(CANTIDAD),
#    cantidad_conf_prob = sum(CANTIDAD)
#  ) %>% 
#  pivot_wider(names_from = anio_bes, values_from = c(cantidad_notificaciones,cantidad_conf_prob), values_fill = 0)


#resumen_indicador_b[is.na(resumen_indicador_b)] <- 0

##  _______________ -----
## LAB AGRUPADA ----
#importar base
files <- drive_ls("https://drive.google.com/drive/folders/1fZoE3KCLjTCoH83BpS8nlhRegFxdwy3y")

files <- files %>% 
  filter(str_detect(name,"LAB")) 

for(i in 1:nrow(files)){
  drive_download(files$id[i], overwrite = TRUE)
}

#descomprimir
local_files <- list.files(pattern = ".rar")
for(i in 1:length(local_files)){
  archive_extract(local_files[i], dir = "input")
}

file.remove(local_files)#importar csv
local_input <- list.files("./input/")
local_input <- local_input[str_detect(local_input, "LAB")]

#read_local_files
CABA_LAB_01 <- fread(paste0("./input/",local_input[1]), encoding = "Latin-1", na.strings = "")
CABA_LAB_02 <- fread(paste0("./input/",local_input[2]), encoding = "Latin-1", na.strings = "")

CABA_LAB <- rbind(CABA_LAB_01, CABA_LAB_02)

rm(CABA_LAB_01, CABA_LAB_02)


CABA_LAB <- data.table(CABA_LAB)
CABA_LAB <- unique(CABA_LAB)

## EXPLORACION DE VARIABLES ----
necesaria <- "no"

if(necesaria == "si"){
  #sistematizar variables
  
  resumen <- tibble(
    variable = colnames(CABA_LAB),
    class = NA,
    cantidad_valores = NA,
    distinct = NA,
    detalle_menos_5 = NA
  )
  
  
  for(i in 1:nrow(resumen)){
    tmp <- CABA_CLI %>% 
      select(resumen$variable[i])
    
    class <- class(unlist(tmp[,1]))
    
    cantidad <- sum(!is.na(tmp[,1]), na.rm = TRUE)
    
    cantidad_valores_distintos <- tmp %>% 
      distinct() %>% 
      summarise(
        cant = n()
      )
    
    cantidad_valores_distintos <- cantidad_valores_distintos$cant[1]
    
    if(cantidad_valores_distintos < 16){
      valores <- tmp %>% 
        distinct()
      valores <- unlist(valores[,1])
      valores = paste0(valores, collapse =  " / ")
    } else {
      valores <- "gran cantidad"
    }
    
    resumen$class[i] = class
    resumen$cantidad_valores[i] = cantidad
    resumen$distinct[i] = cantidad_valores_distintos
    resumen$detalle_menos_5[i] = valores
  }
}

# NORMALIZAR EVENTOS ----

## Importación de eventos normalizados ----

CABA_LAB <- CABA_LAB %>% 
  mutate(
    GRUPO_EVENTO = NOMBRE,
    EVENTO = EVENTO,
    recla_notificacion = "labo_agrp"
      )

ref_grupo_eventos_lab <- CABA_LAB %>% 
  group_by(NOMBRE,EVENTO,recla_notificacion) %>% 
  summarise()
            
#ver si nuevas variables en grupo
ref_grupo_eventos_lab_online <- read_sheet(sheet = "ref_EVENTOS_GRUPOS_UNIFICADO",
                                       ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/",
                                       ) #skip = 1

no_ref_labos <- anti_join(ref_grupo_eventos_lab,ref_grupo_eventos_lab_online)

if(nrow(no_ref_labos != 0)){
  sheet_append(no_ref_labos,
               sheet = "ref_EVENTOS_GRUPOS_UNIFICADO",
               ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")
  browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=780213296")
stop("revisar ref labos")
  } else {
  CABA_LAB <- left_join(CABA_LAB,ref_grupo_eventos_lab_online)
  rm(no_ref_labos,ref_grupo_eventos_lab,ref_grupo_eventos_lab_online)
  }

## Normalizar tipo efector carga ----

ref_tipos_efectores <- CABA_LAB %>% 
  group_by(NOMBRE_ORIGEN,PROVINCIA) %>% 
  #  group_by(ESTABLECIMIENTO_CARGA,PROVINCIA_CARGA) %>% 
  summarise()

ref_efectores_online <- read_sheet(sheet = "ref_ESTABLECIMIENTO_CARGA",
                                   ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")

ref_efectores_online <- ref_efectores_online %>% 
  rename(NOMBRE_ORIGEN = ESTABLECIMIENTO_CARGA,
         PROVINCIA = PROVINCIA_CARGA)

no_ref_efectores<- anti_join(ref_tipos_efectores,
                             ref_efectores_online)

if(nrow(no_ref_efectores != 0)){
  sheet_append(no_ref_efectores,
               sheet = "ref_ESTABLECIMIENTO_CARGA",
               ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")
  browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1076825443")
  stop("clasificaciones tipos de efector")
} else {
  CABA_LAB <- left_join(CABA_LAB,ref_efectores_online)
  rm(no_ref_efectores,ref_tipos_efectores,ref_efectores_online)
}

CABA_LAB <- CABA_LAB %>% 
  mutate(tipo_efector = case_when(carga_indicador == "caba_publico" ~ "caba publico",
                                  carga_indicador == "caba_privado" ~ "caba privado / otro",
                                  carga_indicador == "caba_otros" ~ "caba privado / otro",
                                  TRUE ~ "otros"))

#pedido guti
#agrupado_LAB_GUTI <- CABA_LAB %>% 
#  filter(str_detect(NOMBRE_ORIGEN,"GUTI")) %>% 
#  filter(ANIO %in% c(2021,2022, 2023))

#agrupado_LAB_GUTI %>% 
#  write.xlsx(file = "./output/agrupado_LAB_GUTI_2021_2022_2023.xlsx")


# EXTRACCION INDICADORES ----

indicadores_lab <- CABA_LAB %>% 
  mutate(
    residente_bes = case_when(RESIDENTE == "SI"  ~ "RESIDENTE",
                              RESIDENTE == "NO"  ~ "NO RESIDENTE",
                              TRUE ~ "RESIDENTE")
  ) %>% 
  filter(considerar_indicador == "SI") %>% 
  rename(sepi_bes = SEMANA,
         anio_bes = ANIO) %>% 
  group_by(grupo_indicador,evento_indicador,sepi_bes,anio_bes,
           residente_bes,tipo_efector) %>% 
  summarise(cantidad_notificaciones = sum(ESTUDIADAS, na.rm = TRUE),
            cantidad_conf_prob = sum(POSITIVAS, na.rm = TRUE),
            n_efectores_semana = n_distinct(NOMBRE_ORIGEN,na.rm = TRUE)) %>% 
  ungroup()

indicadores_efectores_lab <- CABA_LAB %>% 
  group_by(grupo_indicador,evento_indicador,tipo_efector) %>% 
  summarise(
    detalle_efectores_notifican = paste0(unique(NOMBRE_ORIGEN), collapse = " / "),
    cantidad_efectores_notifican = n_distinct(NOMBRE_ORIGEN)
  ) %>% 
  ungroup()

indicadores_lab <- left_join(indicadores_lab,indicadores_efectores_lab)

# RESUMEN LAB AGRUPADO ----

resumen_lab <- indicadores_lab %>% 
  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios_corte) %>% 
  filter(residente_bes == "RESIDENTE") %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_indicador,evento_indicador, anio_bes) %>% 
  summarise(
    cantidad_notificaciones = sum(cantidad_notificaciones, na.rm = TRUE),
    cantidad_conf_prob = sum(cantidad_conf_prob, na.rm = TRUE)
  ) %>%
  pivot_wider(names_from = anio_bes, values_from = c(cantidad_notificaciones,cantidad_conf_prob), values_fill = 0)

formato_lab <- indicadores_lab %>% 
  #  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_indicador,evento_indicador) %>% 
  summarise()

resumen_lab <- left_join(formato_lab,resumen_lab)

## subir resultados ----
write_sheet(
  ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
  data = resumen_lab,
  sheet = "resumen_labos"
)

saveRDS(CABA_LAB,
        "./output/CABA_LAB_AGRUPADO.RDS")

##  _______________ -----

# BASE NOMINAL SNVS ----
## Bajar base del drive ----

#importar base
files <- drive_ls("https://drive.google.com/drive/folders/1fZoE3KCLjTCoH83BpS8nlhRegFxdwy3y")


files <- files %>% 
  filter(str_detect(name,"NOM")) 

for(i in 1:nrow(files)){
  drive_download(files$id[i], overwrite = TRUE)
}

#ver si el nominal está siempre en la misma carpeta de drive

#descomprimir
local_files <- list.files(pattern = ".rar")

for(i in 1:length(local_files)){
  archive_extract(local_files[i], dir = "input")
}

file.remove(local_files)

## Levantar archivo local----
local_input <- list.files("./input/")
local_input <- local_input[str_detect(local_input,"NOM_P")]
local_input <- local_input[!str_detect(local_input,"ITV")]
local_input <- local_input[!str_detect(local_input,"TBC")]

CABA_NOMINAL_01 <- fread(paste0("./input/", local_input[1]), encoding = "Latin-1", na.strings = "")
CABA_NOMINAL_02 <- fread(paste0("./input/", local_input[2]), encoding = "Latin-1", na.strings = "")

CABA_NOMINAL <- rbind(CABA_NOMINAL_01,
                      CABA_NOMINAL_02)

CABA_NOMINAL <- data.table(CABA_NOMINAL)

rm(CABA_NOMINAL_01, CABA_NOMINAL_02)

CABA_NOMINAL <- unique(CABA_NOMINAL)

# NORMALIZAR EVENTOS ----
class_nominal <- sapply(CABA_NOMINAL, class)

# Find the maximum number of classes
max_classes <- max(sapply(class_nominal, length))

if(max_classes > 1){

# Create a tibble with the maximum number of class columns
class_tibble <- tibble(var_name = names(class_nominal))

for (i in 1:max_classes) {
  class_tibble <- class_tibble %>%
    mutate(!!paste0("nominal_class_", i) := sapply(class_nominal, function(x) ifelse(length(x) >= i, x[i], NA)))
}

# pendiente usar listado para unificar tipos en wrangle

multiples <- class_tibble %>%  
  filter(!is.na(nominal_class_2)) %>% 
  filter(nominal_class_1 == "IDate" | nominal_class_1 == "Date")

ejemplo <- CABA_NOMINAL %>% 
  filter(IDEVENTOCASO == "36696857")

#convertir IDates a dates
CABA_NOMINAL <- CABA_NOMINAL[, (multiples$var_name) := lapply(.SD, as.Date),
                             .SDcols = multiples$var_name]
}


valores_unicos <- function(x){
length(unique(x))
 }

paste_unique <- function(x){
  paste0(unique(x), collapse = " / ")
}


## Correccion de variables duplicacion ----
ref_variables_online <- read_sheet(
  ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1648124818",
  sheet = "ref_VARIABLES_GRUPO"
)

ideventocaso_objetivo <- valores_unicos(CABA_NOMINAL$IDEVENTOCASO)

if(sum(ref_variables_online$nombre_var %in% colnames(CABA_NOMINAL), na.rm = TRUE) == length(colnames(CABA_NOMINAL))){
  necesario_filas_repe <- "no"
  print("ok")
} else {
  stop("la puta que lo pario en el SNVS metieron variables nuevas")
  ## mapear variables que causan repetición 
  CABA_NOMINAL_var <- CABA_NOMINAL[,lapply(.SD, valores_unicos),by = IDEVENTOCASO]
  CABA_NOMINAL_var_resu <- CABA_NOMINAL_var[,lapply(.SD,max)]
  
  mayores <- t(CABA_NOMINAL_var_resu)
  
  mayores <- tibble(
    nombre_var = rownames(mayores),
    cantidad = mayores[,1]
  )
  
  mayores$orden <- 1:nrow(mayores)
  mayores <- mayores %>% 
    filter(nombre_var != "IDEVENTOCASO") %>% 
    rename(cantidad_max = cantidad)
  
  dif_ref_variables_online <- anti_join(mayores,ref_variables_online)
  
  mayores <- mayores %>% 
    mutate(cantidad_max = if_else(cantidad_max > 1, 2,1)) %>% 
    rename(orden_nuevo = orden,
           cantidad_max_nva = cantidad_max)
  
  mayores <- full_join(mayores, ref_variables_online)
  
  sheet_write(mayores,
              sheet = "variables_verif",
              ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1648124818")
  
  #pendiente el loop de verificación con la referencia de variables online
}


## Variables unicas ----

var_unicas <- ref_variables_online %>% 
  filter(cantidad_max == 1)

CABA_NOMINAL_UNICAS <- CABA_NOMINAL %>% 
  select(all_of(var_unicas$nombre_var))

#primer limpieza de variables unicas
CABA_NOMINAL_UNICAS <- unique(CABA_NOMINAL_UNICAS)

#check
if(nrow(CABA_NOMINAL_UNICAS) == ideventocaso_objetivo){
  "ok"
} else {
  CABA_NOMINAL_var <- CABA_NOMINAL[,lapply(.SD, valores_unicos),by = IDEVENTOCASO]
  CABA_NOMINAL_var_resu <- CABA_NOMINAL_var[,lapply(.SD,max)]
  
  mayores <- t(CABA_NOMINAL_var_resu)
  
  mayores <- tibble(
    nombre_var = rownames(mayores),
    cantidad = mayores[,1]
  )
  
  mayores$orden <- 1:nrow(mayores)
  mayores <- mayores %>% 
    filter(nombre_var != "IDEVENTOCASO") %>% 
    rename(cantidad_max = cantidad)
  
  dif_ref_variables_online <- anti_join(mayores,ref_variables_online)
  
  sheet_write(mayores,
              sheet = "variables_verif_trabajo",
              ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1648124818")
  
  stop("nuevas variables duplicadas, mapear variables que causan repeticion")
  
  errores_id <- function(nominal = CABA_NOMINAL,var = "APELLIDO"){
    
    NOMINAL <- nominal
    variable <- var
    
    errores <- NOMINAL %>% 
      group_by(IDEVENTOCASO,!!sym(variable)) %>% 
      summarise(
      ) %>% 
      group_by(IDEVENTOCASO) %>% 
      summarise(
        cantidad = n()
      ) %>% 
      filter(
        cantidad > 1
      )
    
    return(errores)
    
  }
  
  diferencias_verificacion_online <- read_sheet(
    ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit?gid=1896908217#gid=1896908217",
    sheet = "variables_verif"
  )
  
  diferencias_verificacion_online <- diferencias_verificacion_online %>% 
    filter(ver == FALSE)
  
  listados_idevento_afectados <- NULL
  
  for(i in seq_along(diferencias_verificacion_online$nombre_var)){
    errores_tmp <- errores_id(var = diferencias_verificacion_online$nombre_var[i])
    errores_tmp$nombre_var <- diferencias_verificacion_online$nombre_var[i]
    
    listados_idevento_afectados <- bind_rows(listados_idevento_afectados, errores_tmp)
  }
  
  errores_detalle <- CABA_NOMINAL %>% 
    filter(IDEVENTOCASO %in% errores$IDEVENTOCASO) #%>% 
    group_by(IDEVENTOCASO,APELLIDO) %>% 
    summarise(
    )
    
  listado_detalle_resumido <- listados_idevento_afectados %>% 
    group_by(IDEVENTOCASO) %>% 
    summarise(variables_cant = paste0(nombre_var, collapse = " / "))
  
  openxlsx::write.xlsx(listado_detalle_resumido,
                       "./output/eventos_nuevas_duplicaciones.xlsx")
    
}
 

## Variables duplicadas por tipo de solucion ----

### Solucion paste unique ----

var_paste_unique <- ref_variables_online %>% 
  filter(solucion == "paste unique")

CABA_NOMINAL_paste_unique<- CABA_NOMINAL %>% 
  select(IDEVENTOCASO,all_of(var_paste_unique$nombre_var))

CABA_NOMINAL_paste_unique <- data.table(CABA_NOMINAL_paste_unique)

#### subdividir base en chunks ----

chunks <- CABA_NOMINAL_UNICAS[,IDEVENTOCASO]
chunk_size <- 1000
number_chunks <- ideventocaso_objetivo%/%chunk_size
chunk_list <- c(rep(1:number_chunks,chunk_size),
                rep(number_chunks+1,ideventocaso_objetivo%%chunk_size))
chunks <- tibble(
  IDEVENTOCASO = chunks,
  chunk_n = chunk_list
)

rm(chunk_list,chunk_size)

pb <- txtProgressBar(min = 0, max = max(chunks$chunk_n), style = 3)

CABA_NOMINAL_paste_unique_loop <- NULL
chunks <- data.table(chunks)

for(i in 1:max(chunks$chunk_n)){
    tmp_chunk <- chunks[chunk_n == i,]
    tmp_DT <- CABA_NOMINAL_paste_unique[IDEVENTOCASO %in% tmp_chunk$IDEVENTOCASO ]
    tmp_DT <- tmp_DT[,lapply(.SD,paste_unique),
                     by = IDEVENTOCASO]
    #l <- list(CABA_NOMINAL_paste_unique_loop,tmp_DT)
    CABA_NOMINAL_paste_unique_loop[[i]] <- tmp_DT
    
    setTxtProgressBar(pb,i)
}

gc()

CABA_NOMINAL_paste_unique_loop <- do.call(bind_rows,
                                          CABA_NOMINAL_paste_unique_loop)

CABA_NOMINAL_UNICAS <- left_join(CABA_NOMINAL_UNICAS,CABA_NOMINAL_paste_unique_loop)

### Solucion min,na.rm ----
var_min_na_rm <- ref_variables_online %>% 
  filter(solucion == "min, na.rm")

CABA_NOMINAL_min_na_rm <- CABA_NOMINAL %>% 
  select(IDEVENTOCASO,all_of(var_min_na_rm$nombre_var))

CABA_NOMINAL_min_na_rm <- data.table(CABA_NOMINAL_min_na_rm)
CABA_NOMINAL_min_na_rm <- CABA_NOMINAL_min_na_rm[,lapply(.SD,min,na.rm=TRUE),by = IDEVENTOCASO]

CABA_NOMINAL_UNICAS <- left_join(CABA_NOMINAL_UNICAS,CABA_NOMINAL_min_na_rm)


### Solucion FTM ----
var_paste_ftm <- ref_variables_online %>% 
  filter(nombre_var == "FTM")

CABA_NOMINAL_ftm <- CABA_NOMINAL %>% 
  select(IDEVENTOCASO,all_of(var_paste_ftm$nombre_var))

CABA_NOMINAL_ftm <- data.table(CABA_NOMINAL_ftm)

CABA_NOMINAL_ftm_min <- CABA_NOMINAL_ftm[,lapply(.SD,min,na.rm=TRUE),
                                                             by = IDEVENTOCASO]
CABA_NOMINAL_ftm_min <- CABA_NOMINAL_ftm_min[,.(FTM_min = FTM),by = IDEVENTOCASO]

CABA_NOMINAL_UNICAS <- left_join(CABA_NOMINAL_UNICAS,CABA_NOMINAL_ftm_min)

### Solucion prelación _ last ----
var_prelacion <- ref_variables_online %>% 
  filter(solucion == "prelacion / last")

CABA_NOMINAL_prelacion <- CABA_NOMINAL %>% 
  select(IDEVENTOCASO,all_of(var_prelacion$nombre_var))

CABA_NOMINAL_prelacion <- unique(CABA_NOMINAL_prelacion) 

CABA_NOMINAL_prelacion  <- data.table(CABA_NOMINAL_prelacion)

CABA_NOMINAL_prelacion  <- CABA_NOMINAL_prelacion [,lapply(.SD,last),
                                                                   by = IDEVENTOCASO]
CABA_NOMINAL_UNICAS <- left_join(CABA_NOMINAL_UNICAS,CABA_NOMINAL_prelacion)

### Solucion paste simple ----
var_paste_simple <- ref_variables_online %>% 
  filter(solucion == "paste simple")

CABA_NOMINAL_paste_simple <- CABA_NOMINAL %>% 
  select(IDEVENTOCASO,all_of(var_paste_simple$nombre_var))

CABA_NOMINAL_paste_simple <- unique(CABA_NOMINAL_paste_simple) 

CABA_NOMINAL_paste_simple  <- data.table(CABA_NOMINAL_paste_simple)

CABA_NOMINAL_paste_simple  <- CABA_NOMINAL_paste_simple [,lapply(.SD,paste0,collapse = " / "),
                                                   by = IDEVENTOCASO]


CABA_NOMINAL_UNICAS <- left_join(CABA_NOMINAL_UNICAS,CABA_NOMINAL_paste_simple)


### Chequeo solucion

if(nrow(CABA_NOMINAL_UNICAS) == ideventocaso_objetivo){
  print("limpieza duplicados ok")
  necesario_filas_repe  <- "no"
  rm(CABA_NOMINAL_min_na_rm,CABA_NOMINAL_paste_unique,CABA_NOMINAL_prelacion,
     var_min_na_rm,var_paste_unique,var_prelacion,var_unicas,CABA_NOMINAL_ftm,
     CABA_NOMINAL_ftm_min)
} else {
  stop("la puta que lo pario, hay otras variables que generan duplicados")
}

## DATA WRANGLE NOMINAL ----

### asignacion de semana y anio epidemiologico (sepi_bes,anio_bes) ----
## orden fis, ftm, consulta, apertura
CABA_NOMINAL <- CABA_NOMINAL_UNICAS

CABA_NOMINAL$recla_notificacion <- "nominal"

CABA_NOMINAL <- CABA_NOMINAL %>% 
  mutate(sepi_bes = case_when(!is.na(FIS) ~ epiweek(FIS),
                              !is.na(FECHA_CONSULTA) ~ epiweek(FECHA_CONSULTA),
                              !is.na(FTM_min) ~ epiweek(FTM_min),
                              !is.na(FECHA_PAPEL) ~ epiweek(FECHA_PAPEL),
                              !is.na(FECHA_APERTURA) ~ epiweek(FECHA_APERTURA),
                              TRUE ~ NA),
         anio_bes = case_when(!is.na(FIS) ~ epiyear(FIS),
                              !is.na(FECHA_CONSULTA) ~ epiyear(FECHA_CONSULTA),
                              !is.na(FTM_min) ~ epiyear(FTM_min),
                              !is.na(FECHA_PAPEL) ~ epiyear(FECHA_PAPEL),
                              !is.na(FECHA_APERTURA) ~ epiyear(FECHA_APERTURA),
                              TRUE ~ NA))


### Normalizar nombres de eventos ----
ref_evento <- CABA_NOMINAL %>% 
  group_by(GRUPO_EVENTO,EVENTO,CLASIFICACION_MANUAL) %>% 
  summarise()


ref_evento_online <- read_sheet(sheet = "ref_EVENTOS_GRUPOS_UNIFICADO",
                                 ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/",
                                ) #skip = 1

no_ref_evento <- anti_join(ref_evento,
                                  ref_evento_online)

if(nrow(no_ref_evento != 0)){
  sheet_append(no_ref_evento,
               sheet = "ref_EVENTOS_GRUPOS_UNIFICADO",
               ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")
  browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1076825443")
  stop("nuevos eventos")
    } else {
  CABA_NOMINAL <- left_join(CABA_NOMINAL,ref_evento_online)
  rm(no_ref_evento,ref_evento,ref_evento_online)
    }


### Normalizar residentes #REVISAR ----
CABA_NOMINAL <- CABA_NOMINAL %>% 
  mutate(
    residente_bes = case_when(PROVINCIA_RESIDENCIA == "CABA" ~ "RESIDENTE",
                              PROVINCIA_RESIDENCIA == "*sin dato" ~ "RESIDENTE",
                              is.na(PROVINCIA_RESIDENCIA) ~ "RESIDENTE",
                              TRUE ~ "NO RESIDENTE")) #revisar regla

### Normalizar tipo efector carga ----
ref_tipos_efectores <- CABA_NOMINAL %>% 
  group_by(ESTABLECIMIENTO_CARGA,PROVINCIA_CARGA) %>% 
  summarise()

ref_efectores_online <- read_sheet(sheet = "ref_ESTABLECIMIENTO_CARGA",
                                     ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")

no_ref_efectores<- anti_join(ref_tipos_efectores,
                               ref_efectores_online)

#CABA_NOMINAL <- CABA_NOMINAL %>% 
#  select(-carga_indicador)
if(nrow(no_ref_efectores != 0)){
  sheet_append(no_ref_efectores,
               sheet = "ref_ESTABLECIMIENTO_CARGA",
               ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")
  browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1076825443")
  stop("clasificaciones tipos de efector")
} else {
  CABA_NOMINAL <- left_join(CABA_NOMINAL,ref_efectores_online)
  rm(no_ref_efectores,ref_tipos_efectores,ref_efectores_online)
}

efectores_raros <- CABA_NOMINAL %>% 
  group_by(ESTABLECIMIENTO_CARGA,PROVINCIA_CARGA,carga_indicador) %>% 
  summarise(
    cant = n() 
    ) %>% 
group_by(ESTABLECIMIENTO_CARGA,PROVINCIA_CARGA
         )%>% 
  summarise (
    cant = n()
  )


CABA_NOMINAL <- CABA_NOMINAL %>% 
  mutate(tipo_efector = case_when(carga_indicador == "caba_publico" ~ "caba publico",
                                  carga_indicador == "caba_privado" ~ "caba privado / otro",
                                  carga_indicador == "caba_otros" ~ "caba privado / otro",
                                  TRUE ~ "otros"))

saveRDS(CABA_NOMINAL,"./output/CABA_NOMINAL_PROCESADO.RDS")

CABA_NOMINAL <- readRDS("./output/CABA_NOMINAL_PROCESADO.RDS")


# EXTRACCION INDICADORES ----
indicadores_nominal <- CABA_NOMINAL %>% 
  group_by(grupo_indicador,evento_indicador,sepi_bes,anio_bes,
           residente_bes,tipo_efector) %>% 
  summarise(cantidad_notificaciones = n(),
            n_efectores_semana = n_distinct(ESTABLECIMIENTO_CARGA)) %>% 
  ungroup()

indicadores_nominal_conf_prob <- CABA_NOMINAL %>% 
  filter(clasificacion_bes %in% c("C","P")) %>% 
  group_by(grupo_indicador,evento_indicador,sepi_bes,anio_bes,
           residente_bes,tipo_efector) %>% 
  summarise(cantidad_conf_prob = n()) %>% 
  ungroup()

indicadores_efectores_nominal <- CABA_NOMINAL %>% 
  group_by(grupo_indicador,evento_indicador,tipo_efector) %>% 
  summarise(
    detalle_efectores_notifican = paste0(unique(ESTABLECIMIENTO_CARGA), collapse = " / "),
    cantidad_efectores_notifican = n_distinct(ESTABLECIMIENTO_CARGA)
  ) %>% 
  ungroup()

indicadores_nominal <- left_join(indicadores_nominal, indicadores_nominal_conf_prob)
indicadores_nominal <- left_join(indicadores_nominal,indicadores_efectores_nominal)

# INDICADORES GLOBAL - EXPORT

indicadores_total <- rbind(indicadores_cli,indicadores_lab,indicadores_nominal)
saveRDS(indicadores_total,
        "./output/indicadores_total.RDS")

# RESUMEN INDICADORES NOMINAL ----

resumen_nominal <- indicadores_nominal %>% 
  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios_corte) %>% 
  filter(residente_bes == "RESIDENTE") %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_indicador,evento_indicador, anio_bes) %>% 
  summarise(
    cantidad_notificaciones = sum(cantidad_notificaciones, na.rm = TRUE),
    cantidad_conf_prob = sum(cantidad_conf_prob, na.rm = TRUE)
  ) %>% 
  pivot_wider(names_from = anio_bes, values_from = c(cantidad_notificaciones,cantidad_conf_prob), values_fill = 0)

formato_nominal <- indicadores_nominal %>% 
  #  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_indicador,evento_indicador) %>% 
  summarise()

resumen_nominal <- left_join(formato_nominal,resumen_nominal)

## subir resultados ----
sheet_write(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
            sheet = "resumen_nominal",
            resumen_nominal)


# RESUMEN BES NOMINAL ----
# 
colnames(CABA_NOMINAL)

resumen_nominal_bes <- CABA_NOMINAL %>% 
  filter(sepi_bes %in% 1:semana_corte_bes) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>% 
  filter(!is.na(grupo_de_eventos_bes)) %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_de_eventos_bes,evento_bes, anio_bes) %>% 
  summarise(
    cantidad_notificaciones = n()) %>% 
  pivot_wider(names_from = anio_bes, values_from = cantidad_notificaciones, values_fill = 0)

formato_nominal_bes <- CABA_NOMINAL %>% 
  #  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>%
  filter(!is.na(grupo_de_eventos_bes)) %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_de_eventos_bes,evento_bes) %>% 
  summarise()

resumen_nominal_bes <- left_join(formato_nominal_bes,resumen_nominal_bes)

resumen_nominal_bes[is.na(resumen_nominal_bes)] <- 0

## con detalle de clasificacion ----

resumen_nominal_bes_detalle <- CABA_NOMINAL %>% 
  filter(sepi_bes %in% 1:semana_corte_bes) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>% 
  filter(!is.na(grupo_de_eventos_bes)) %>% 
  filter(clasificacion_bes %in% c("C","D","P","S")) %>% 
  mutate(clasificacion_bes = factor(clasificacion_bes,
                                    levels = c("C","D","P","S"),
                                    ordered = TRUE)) %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_de_eventos_bes,evento_bes, anio_bes,clasificacion_bes) %>% 
  summarise(
    cantidad_notificaciones = n()) %>% 
  pivot_wider(names_from = c(anio_bes,clasificacion_bes), values_from = cantidad_notificaciones, values_fill = 0) %>% 
  mutate(total_2025 = `2025_C` + `2025_P`+ `2025_S`+ `2025_D`,
         total_2026 = `2026_C` + `2026_P`+ `2026_S`+ `2026_D`) %>% 
  select(`2025_C` , `2025_P`, `2025_S`, `2025_D`,total_2025,
         `2026_C` , `2026_P`, `2026_S`, `2026_D`,total_2026)

formato_nominal_bes <- CABA_NOMINAL %>% 
  #  filter(sepi_bes %in% 1:semana_corte) %>% 
  filter(anio_bes %in% anios) %>% 
  filter(residente_bes == "RESIDENTE") %>%
  filter(!is.na(grupo_de_eventos_bes)) %>% 
  #  filter(considerar_evento == "SI") %>% 
  group_by(grupo_de_eventos_bes,evento_bes) %>% 
  summarise()


resumen_nominal_bes_detalle <- left_join(formato_nominal_bes,resumen_nominal_bes_detalle)

resumen_nominal_bes_detalle[is.na(resumen_nominal_bes_detalle)] <- 0

## subir resultados ----

sheet_write(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
            sheet = "resumen_bes_nominal",
            resumen_nominal_bes)

sheet_write(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI/edit#gid=0",
            sheet = "resumen_bes_nominal_detalle",
            resumen_nominal_bes_detalle)

carpeta_upload <- as_dribble("https://drive.google.com/drive/folders/1rAjqXw99464Puw6PCR8iJNnzCcLniiZo")


drive_upload("./output/CABA_NOMINAL_PROCESADO.RDS",
             carpeta_upload,
             overwrite = TRUE
             )

drive_upload("./output/CABA_CLI_AGRUPADO.RDS",
             carpeta_upload,
             overwrite = TRUE
)

drive_upload("./output/CABA_LAB_AGRUPADO.RDS",
             carpeta_upload,
             overwrite = TRUE
)


drive_upload("./output/indicadores_total.RDS",
             carpeta_upload,
             overwrite = TRUE
)

drive_upload("./scripts/bes trabajo base CLI actualizada 13-01.R",
             carpeta_upload,
             overwrite = TRUE)


# CODIGO VIEJO -----
necesario <- "no"
if(necesario == "si"){
base <- readRDS("./output/CABA_NOMINAL_PROCESADO.RDS")
etm <- base %>% 
  filter(evento_bes == "DENGUE") %>% 
  filter(anio_bes == 2025) %>% 
  filter(clasificacion_bes == "C") %>% 
  filter(residente_bes == "RESIDENTE")

mean(etm$EDAD_APERTURA, na.rm = TRUE)

stop("fin del script")

test <- CABA_NOMINAL %>% 
  filter(str_detect(EVENTO,"sitac") | str_detect(CLASIFICACION_MANUAL,"sittac"))

write.xlsx(test,"casos psitacc.xlsx")
## GENERACION DE UNIFICACION DE EVENTOS ----

### Actualizar clasificacion eventos y sub_eventos ----
ref_sub_eventos <- CABA_NOMINAL %>% 
  group_by(EVENTO,CLASIFICACION_MANUAL) %>% 
  summarise()

ref_sub_eventos_online <- read_sheet(sheet = "ref_SUB_EVENTOS",
                                     ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")

#CABA_NOMINAL <- CABA_NOMINAL %>% 
#  select(-clasificacion_bes,-sub_evento_indicador,-sub_evento_bes)

no_ref_sub_eventos<- anti_join(ref_sub_eventos,
                               ref_sub_eventos_online)

if(nrow(no_ref_sub_eventos != 0)){
  sheet_append(no_ref_sub_eventos,
               sheet = "ref_SUB_EVENTOS",
               ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")
  browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/edit#gid=1076825443")
  stop("clasificaciones sub eventos")
} else {
  CABA_NOMINAL <- left_join(CABA_NOMINAL,ref_sub_eventos_online)
  rm(no_ref_sub_eventos,ref_sub_eventos,ref_sub_eventos_online)
}


CABA_NOMINAL <- CABA_NOMINAL %>% 
  mutate(evento_indicador = if_else(is.na(sub_evento_indicador),
                                    evento_indicador,
                                    sub_evento_indicador),
         evento_bes = if_else(is.na(sub_evento_bes),
                              evento_bes,
                              sub_evento_bes))


CABA_NOMINAL_eventos_grupos <- CABA_NOMINAL %>% 
  group_by(GRUPO_EVENTO,EVENTO,CLASIFICACION_MANUAL) %>% 
  summarise() %>% 
  ungroup()

sheet_write(CABA_NOMINAL_eventos_grupos,
            sheet = "ref_EVENTOS_NOMINAL_UNIFICADO",
            ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")


test <- CABA_NOMINAL %>% 
  filter(EVENTO == "COVID-19, Influenza y OVR en ambulatorios (No UMAs)")
# mapeo de repetidos con dplyr
#
motivos_repe <- CABA_NOMINAL %>%
  group_by(IDEVENTOCASO) %>% 
  mutate(cantidad = n()) %>% 
  arrange(desc(cantidad)) %>%
  ungroup() %>% 
  filter(cantidad > 1)

motivos_repe <- motivos_repe %>% 
  group_by(IDEVENTOCASO) %>%
  summarise(across(everything(), ~ length(unique(.x))))

motivos_repe <- motivos_repe %>% 
  ungroup()

motivos_repe_test <- motivos_repe %>% 
  mutate(across(everything(), max))

variables <- motivos_repe_test[1,2:ncol(motivos_repe_test)]

mayores <- t(variables)

mayores <- tibble(
  nombre_var = rownames(mayores),
  cantidad = mayores[,1]
)

mayores$orden <- 1:nrow(mayores)



encefalitis_equina <- CABA_NOMINAL %>% 
  filter(EVENTO == "Encefalitis equina del Oeste en humanos") %>% 
#  filter(str_detect(CLASIFICACION_MANUAL,"confirmado|prob")) %>% 
  group_by(NRO_DOC,APELLIDO,NOMBRE,EDAD_APERTURA,FECHA_APERTURA,CLASIFICACION_MANUAL,PROVINCIA_RESIDENCIA) %>% 
  summarise() %>% 
  ungroup() %>% 
  arrange(desc(FECHA_APERTURA))

psitacosis <- CABA_NOMINAL %>% 
  filter(EVENTO == "Psitacosis")

psitacosis_resumen <- psitacosis %>% 
  filter(str_detect(CLASIFICACION_MANUAL,"confirmado|prob")) %>% 
  group_by(IDEVENTOCASO,sepi_bes,anio_bes) %>% 
  summarise() %>% 
  group_by(sepi_bes,anio_bes) %>% 
  summarise(
    cantidad = n()
  )

psitacosis_resumen_wider <- psitacosis_resumen %>% 
  pivot_wider(names_from = anio_bes,
              values_from = cantidad)

psitacosis_resumen$ANIO_EPI_APERTURA <- as.factor(psitacosis_resumen$ANIO_EPI_APERTURA)

sum(psitacosis_resumen$cantidad, na.rm = TRUE)

p <- ggplot(psitacosis_resumen,
            aes(x = sepi_bes, 
                y = cantidad, 
                fill =  as.factor(anio_bes)))+
  geom_col() + 
  facet_wrap(~anio_bes)+
  scale_x_continuous(name = "Semana Epi Apertura")+
  ggtitle("Casos conf. y prob. Psitacosis por semana epi de notificación - Residentes y No Residentes CABA - Fuente Nominal SNVS (8/4/2025) - N = 21")

p



## Filtrar casos con duplis para res----
CABA_NOMINAL_DUPLIS <- CABA_NOMINAL %>% 
  group_by(IDEVENTOCASO) %>% 
  summarise(
    cantidad = n()
  ) %>% 
  filter(cantidad > 1)

CABA_NOMINAL_SIN_DUPLIS <- anti_join(CABA_NOMINAL,CABA_NOMINAL_DUPLIS)

CABA_NOMINAL_DUPLIS <- left_join(CABA_NOMINAL_DUPLIS,CABA_NOMINAL)
CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  select(-cantidad)

## aplicacion de reglas en duplis ##

##prelacion de opciones
CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  group_by(IDEVENTOCASO) %>%
  mutate(EMBARAZADA = paste0(unique(EMBARAZADA),collapse = "/"),
         INTERNADO = paste0(unique(INTERNADO),collapse = "/"),
         CURADO = paste0(unique(CURADO),collapse = "/"),
         CUIDADO_INTENSIVO = paste0(unique(CUIDADO_INTENSIVO),collapse = "/"),
         FALLECIDO = paste0(unique(FALLECIDO),collapse = "/"))

CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  group_by(IDEVENTOCASO) %>%
  mutate(EMBARAZADA = case_when(str_detect(EMBARAZADA,"SI") ~ "SI",
                                str_detect(EMBARAZADA,"NO") ~ "NO",
                                str_detect(EMBARAZADA,"ND") ~ "ND",
                                str_detect(EMBARAZADA,"NS") ~ "NS",
                                TRUE ~ NA)
  )

CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  group_by(IDEVENTOCASO) %>%
  mutate(INTERNADO = case_when(str_detect(INTERNADO,"SI") ~ "SI",
                               str_detect(INTERNADO,"NO") ~ "NO",
                               str_detect(INTERNADO,"ND") ~ "ND",
                               str_detect(INTERNADO,"NS") ~ "NS",
                               TRUE ~ NA)
  )

CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  group_by(IDEVENTOCASO) %>%
  mutate( CURADO = case_when(str_detect(CURADO,"SI") ~ "SI",
                             str_detect(CURADO,"NO") ~ "NO",
                             str_detect(CURADO,"ND") ~ "ND",
                             str_detect(CURADO,"NS") ~ "NS",
                             TRUE ~ NA)
  )

CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  group_by(IDEVENTOCASO) %>%
  mutate(CUIDADO_INTENSIVO = case_when(str_detect(CUIDADO_INTENSIVO,"SI") ~ "SI",
                                       str_detect(CUIDADO_INTENSIVO,"NO") ~ "NO",
                                       str_detect(CUIDADO_INTENSIVO,"ND") ~ "ND",
                                       str_detect(CUIDADO_INTENSIVO,"NS") ~ "NS",
                                       TRUE ~ NA)
  )

CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  group_by(IDEVENTOCASO) %>%
  mutate(FALLECIDO = case_when(str_detect(FALLECIDO,"SI") ~ "SI",
                               str_detect(FALLECIDO,"NO") ~ "NO",
                               str_detect(FALLECIDO,"ND") ~ "ND",
                               str_detect(FALLECIDO,"NS") ~ "NS",
                               TRUE ~ NA))

##paste distinct
CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  group_by(IDEVENTOCASO) %>%
  mutate(
    ESTABLECIMIENTO_MUESTRA = paste0(unique(ESTABLECIMIENTO_MUESTRA),collapse = " / "),
    ESTABLECIMIENTO_INTERNACION = paste0(unique(ESTABLECIMIENTO_INTERNACION),collapse = " / ")
  )

CABA_NOMINAL_DUPLIS <- CABA_NOMINAL_DUPLIS %>% 
  ungroup() 

CABA_NOMINAL_DUPLIS <- data.table(CABA_NOMINAL_DUPLIS)
CABA_NOMINAL_DUPLIS <- unique(CABA_NOMINAL_DUPLIS)

CABA_NOMINAL <- rbind(CABA_NOMINAL_DUPLIS,CABA_NOMINAL_SIN_DUPLIS)

CABA_NOMINAL_var <- CABA_NOMINAL[,lapply(.SD, valores_unicos),by = IDEVENTOCASO]
CABA_NOMINAL_var <- CABA_NOMINAL_var[,lapply(.SD,max)]


## mapear variables que causan repetición 
motivos_repe <- CABA_NOMINAL %>%
  group_by(IDEVENTOCASO) %>% 
  mutate(cantidad = n()) %>% 
  arrange(desc(cantidad)) %>%
  ungroup() %>% 
  filter(cantidad > 1)

motivos_repe <- motivos_repe %>% 
  group_by(IDEVENTOCASO) %>%
  summarise(across(everything(), ~ length(unique(.x))))

motivos_repe <- motivos_repe %>% 
  ungroup()

motivos_repe_test <- motivos_repe %>% 
  mutate(across(everything(), max))

variables <- motivos_repe_test[1,2:ncol(motivos_repe_test)]

mayores <- t(variables)

mayores <- tibble(
  nombre_var = rownames(mayores),
  cantidad = mayores[,1]
)

mayores$orden <- 1:nrow(mayores)


sheet_write(mayores,
            sheet = "ref_VARIABLES_GRUPO",
            ss = "https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")

browseURL("https://docs.google.com/spreadsheets/d/1FQKGr-jLQQt6r_fcKMv747AFjjeblAly9TY2zkePcfI/")

## Conversión de fechas a factores ----
fechas <- data.frame(CABA_NOMINAL[1,])
vars <- lapply(fechas,class)

fechas <- tibble(
  nombre_var = colnames(CABA_NOMINAL),
  clase = NA
)

for(i in 1:nrow(fechas)){
  fechas$clase[i] <- vars[[i]]
}

fechas <- fechas %>% 
  filter(clase == "IDate")

CABA_NOMINAL_fechas <- CABA_NOMINAL %>% 
  select(all_of(fechas$nombre_var))

CABA_NOMINAL_fechas <- data.table(CABA_NOMINAL_fechas)

CABA_NOMINAL_fechas <- CABA_NOMINAL_fechas[,lapply(.SD,as.integer)]

CABA_NOMINAL <- CABA_NOMINAL %>% 
  select(!all_of(fechas$nombre_var))

CABA_NOMINAL <- cbind(CABA_NOMINAL,CABA_NOMINAL_fechas)
rm(CABA_NOMINAL_fechas)

# CODIGO VIEJO ----
#getwd()
#pedido guti
#nominal_CLI_GUTI <- CABA_NOMINAL %>% 
#  filter(str_detect(ESTABLECIMIENTO_CARGA,"GUTI")) %>% 
#  filter(ANIO_EPI_APERTURA %in% c(2021,2022, 2023))

#nominal_CLI_GUTI %>% 
#  write.xlsx(file = "./output/nominal_CLI_GUTI_2021_2022_2023.xlsx")

#psitacosis
#CABA_NOMINAL_psitacosis <- CABA_NOMINAL %>% 
#  filter(str_detect(CLASIFICACION_MANUAL,"psit") | 
#           str_detect(EVENTO,"Psit")) %>% 
#  filter(ANIO_EPI_APERTURA == 2025)

#CABA_NOMINAL_psitacosis %>% 
#  write.xlsx(file = "./output/psitacosis_2025_al_22_04.xlsx")

#IRA_bacterial <- CABA_NOMINAL %>% 
#  filter(str_detect(evento_indicador,"respiratoria aguda bacteriana")) %>% 
#  filter(anio_bes == 2025) %>% 
#  filter(clasificacion_bes == "C" | clasificacion_bes == "P") %>% 
#  select(NOMBRE,APELLIDO,NRO_DOC,EVENTO,residente_bes,everything())
#test <- CABA_NOMINAL %>% 
#  filter(str_detect(evento_indicador,"filis_n")) %>% 
#  filter(anio_bes == 2025,
#        residente_bes == "RESIDENTE",
#         grupo_indicador != "Banco de Sangre")


}

# borrar archivos locales recientes ----
archivos_locales <- list.files("./input/")

archivos_locales <- archivos_locales[str_detect(archivos_locales,"2026")]

file.remove(paste0("./input/",archivos_locales))

psitacosis <- CABA_NOMINAL %>% 
  filter(str_detect(evento_bes,"SITACO")) %>% 
  filter(anio_bes %in% 2026) %>% 
  filter(sepi_bes %in% 34:40) %>% 
  select(
    IDEVENTOCASO,NOMBRE,APELLIDO,NRO_DOC, ESTABLECIMIENTO_CARGA,
    CLASIFICACION_MANUAL,CALLE_DOMICILIO,NUMERO_DOMICILIO,DEPARTAMENTO_RESIDENCIA
  )

