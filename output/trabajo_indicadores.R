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

#IMPORTACION DE BASES PROCESADAS

archivos <- drive_ls(
  path = "https://drive.google.com/drive/folders/1rAjqXw99464Puw6PCR8iJNnzCcLniiZo"
)


for(i in 1:nrow(archivos)){

filename <- archivos$name[i]
drive_download(archivos$id[i],
               path = str_c("./output/",filename,sep = ""),
               overwrite = TRUE)
}

#IMPORTAR BASES ----

archivos_locales <- list.files("./output/")

print(archivos_locales)


CLI_AGRUPADO <- readRDS("./output/CABA_CLI_AGRUPADO.RDS")
LAB_AGRUPADO <- readRDS("./output/CABA_LAB_AGRUPADO.RDS")
NOMINAL <- readRDS("./output/CABA_NOMINAL_PROCESADO_29_04.RDS")


# EXPLORAR VARIABLES INTERESANTES

colnames(CLI_AGRUPADO)

CLI_AGRP_RESU <- CLI_AGRUPADO %>% 
  select(ORIGEN,
         ANIO,
         SEMANA,
         NOMBREGRPEVENTOAGRP,
         NOMBREEVENTOAGRP,
         GRUPO,
         SEXO,
         RESIDENTE,
         CANTIDAD)


colnames(NOMINAL) #pendiente definir las columnas de interes del nominal

# extraer un evento
psitacosis <- NOMINAL %>% 
  filter(str_detect(EVENTO,"sitac") | str_detect(CLASIFICACION_MANUAL,"sittac"))

psitacosis <- NOMINAL %>% 
  filter(str_detect(EVENTO,"sitac") | str_detect(CLASIFICACION_MANUAL,"sittac") | str_detect(EVENTO,"viar")) %>% 
  select(IDEVENTOCASO, APELLIDO,NOMBRE,NRO_DOC,
         EVENTO,CLASIFICACION_MANUAL,
         FECHA_CONSULTA,
         FTM,
         EDAD_APERTURA,
         PROVINCIA_RESIDENCIA,
         CALLE_DOMICILIO,
         NUMERO_DOMICILIO,
         FECHA_APERTURA,
         FIS,
         ESTABLECIMIENTO_CARGA,
         ESTABLECIMIENTO_MUESTRA
  )

write.xlsx(psitacosis,
           "psitacosis_bajada_2024.xlsx")

#graficar
ggplot(data = psitacosis,
       aes(x = sepi_bes,
           fill = clasificacion_bes))+
  geom_bar()+
  facet_wrap(residente_bes~as.factor(anio_bes))+
  scale_fill_viridis_d()+
  ylab("cantidad")+
  xlab("semana epi")

#corregir una variable para el trabajo
###SIEMPRE CORREGIR LA BASE DE ORIGEN SI ES POSIBLE

psitacosis <- psitacosis %>% 
  mutate(anio_bes = if_else(anio_bes == 2004, #manera aceptable (con una regla)
                            2024,
                            anio_bes))

psitacosis$anio_bes[2] <- 2024 #manera sucia de corregir
psitacosis[2,182] <- 2024 #manera MUY sucia de corregir


# INDICADORES
indicador <- psitacosis %>% 
  group_by(residente_bes,anio_bes,clasificacion_bes) %>% 
  summarise(
    cantidad = n()
  ) %>% 
  pivot_wider(names_from = anio_bes,
              values_from = cantidad)


#CODIGO MAS COMPLEJO
# DEFINICION DE INDICADORES
anios <- 2023:2024
semanas_corte <- 1:16
semanas_max <- 52 + max(semanas_corte)

indicadores_CLI_AGRUPADO <- CLI_AGRUPADO %>% 
  filter(ANIO %in% anios[1] | (ANIO %in% anios[2] & SEMANA %in% semanas_corte)) %>%
  mutate(anio_sem = str_c(ANIO,SEMANA, sep = " - ")) %>% 
  group_by(NOMBREGRPEVENTOAGRP,NOMBREEVENTOAGRP,anio_sem,tipo_efector) %>% 
  summarise(
    semanas_con_carga = unique(anio_sem),
    promedio_efectores_reporte = length(unique(ORIGEN)),
    mediana_efectores_reporte = length(unique(ORIGEN)),
    eventos = sum(CANTIDAD)
  ) %>% 
  ungroup() %>% 
  group_by(NOMBREGRPEVENTOAGRP,NOMBREEVENTOAGRP,tipo_efector) %>% 
  summarise(
    semanas_con_carga = length(unique(anio_sem)),
    promedio_efectores_reporte = mean(promedio_efectores_reporte),
    mediana_efectores_reporte = median(mediana_efectores_reporte),
    eventos = sum(eventos)
  )

indicadores_CLI_AGRUPADO$indicador <- "cli_agrupado"
indicadores_CLI_AGRUPADO$eventos_perc <- indicadores_CLI_AGRUPADO$semanas_con_carga/semanas_max


indicadores_LAB_AGRUPADO <- LAB_AGRUPADO %>% 
  filter(ANIO %in% anios[1] | (ANIO %in% anios[2] & SEMANA %in% semanas_corte)) %>%
  mutate(anio_sem = str_c(ANIO,SEMANA, sep = " - ")) %>% 
  group_by(NOMBRE, EVENTO,anio_sem,tipo_efector) %>% 
  summarise(
    semanas_con_carga = unique(anio_sem),
    promedio_efectores_reporte = length(unique(NOMBRE_ORIGEN)),
    mediana_efectores_reporte = length(unique(NOMBRE_ORIGEN)),
    estudios = sum(ESTUDIADAS)
  ) %>% 
  ungroup() %>% 
  group_by(NOMBRE,EVENTO,tipo_efector) %>% 
  summarise(
    semanas_con_carga = length(unique(anio_sem)),
    promedio_efectores_reporte = mean(promedio_efectores_reporte),
    mediana_efectores_reporte = median(mediana_efectores_reporte),
    eventos = sum(estudios)
  )

indicadores_LAB_AGRUPADO$indicador <- "lab_agrupado"
indicadores_LAB_AGRUPADO$eventos_perc <- indicadores_LAB_AGRUPADO$semanas_con_carga/semanas_max

indicadores_NOMINAL <- NOMINAL %>% 
  filter(anio_bes %in% anios[1] | (anio_bes %in% anios[2] & sepi_bes %in% semanas_corte)) %>%
  mutate(anio_sem = str_c(anio_bes,sepi_bes, sep = " - ")) %>% 
  mutate(tipo_efector = if_else(tipo_efector == "otros",
                                "caba privado / otro",
                                tipo_efector)) %>% 
  group_by(GRUPO_EVENTO,EVENTO,anio_sem,tipo_efector) %>% 
  summarise(
    semanas_con_carga = unique(anio_sem),
    promedio_efectores_reporte = length(unique(ESTABLECIMIENTO_CARGA)),
    mediana_efectores_reporte = length(unique(ESTABLECIMIENTO_CARGA)),
    eventos = n()
  ) %>% 
  ungroup() %>% 
  group_by(GRUPO_EVENTO,EVENTO,tipo_efector) %>% 
  summarise(
    semanas_con_carga = length(unique(anio_sem)),
    promedio_efectores_reporte = mean(promedio_efectores_reporte),
    mediana_efectores_reporte = median(mediana_efectores_reporte),
    eventos = sum(eventos)
  )

indicadores_NOMINAL$indicador <- "nominal"
indicadores_NOMINAL$eventos_perc <- indicadores_NOMINAL$semanas_con_carga/semanas_max

## subir archivos

range_clear(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI",
            sheet = "indicadores_proceso_detalle",
            range = "a1:i2000")

range_write(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI",
             data = indicadores_CLI_AGRUPADO,
             sheet = "indicadores_proceso_detalle",
            range = "a1")

range_write(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI",
            data = indicadores_LAB_AGRUPADO,
            sheet = "indicadores_proceso_detalle",
            range = "a101")

range_write(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI",
            data = indicadores_NOMINAL,
            sheet = "indicadores_proceso_detalle",
            range = "a501")



# IMPORTAR ARCHIVO ENOS ---- #ESTE ES UN ARCHIVO LOCAL QUE COMPARTIRE EN REUNION DE EQUIPO

enos_his <- readRDS("./output/archivo_enos_his")

# limpiar: 1 evento x persona en toda la serie

origen_enos <- enos_his %>% 
  group_by(origen) %>% 
  summarise()

enos_trabajo <- enos_his %>% 
  mutate(anio = epiyear(fecha_inicio_evento)) %>% 
  filter(anio %in% anios[1] | (anio %in% anios[2] & semana_epidemiologica %in% semanas_corte)) %>%
      mutate(nombre_efector = if_else(is.na(efector_padre),"sin_dato",efector_padre)) %>% 
    group_by(anio,semana_epidemiologica,grupo_eno,nombre_efector,id_paciente) %>% 
  summarise()

indicador_enos_his <- enos_trabajo %>% 
  mutate(anio_sem = str_c(anio,semana_epidemiologica, sep = " - ")) %>% 
  mutate(tipo_efector = "caba publico") %>% 
  group_by(grupo_eno,anio_sem,tipo_efector) %>% 
  summarise(
    semanas_con_carga = unique(anio_sem),
    promedio_efectores_reporte = length(unique(nombre_efector)),
    mediana_efectores_reporte = length(unique(nombre_efector)),
    eventos = n()
  ) %>% 
  ungroup() %>% 
  group_by(grupo_eno,tipo_efector) %>% 
  summarise(
    semanas_con_carga = length(unique(anio_sem)),
    promedio_efectores_reporte = mean(promedio_efectores_reporte),
    mediana_efectores_reporte = median(mediana_efectores_reporte),
    eventos = sum(eventos)
  )

indicador_enos_his$indicador <- "enos"
indicador_enos_his$eventos_perc <- indicador_enos_his$semanas_con_carga/semanas_max

range_write(ss = "https://docs.google.com/spreadsheets/d/1LvRhJBqolVerYRKr7OuvoAMMgAEC4Q4186heWXmP9dI",
            data = indicador_enos_his,
            sheet = "indicadores_proceso_detalle",
            range = "b1001")




## pedidos puntuales

semanas <- 1:14
diarreas <- CLI_AGRUPADO %>% 
  filter(str_detect(EVENTO, "iarrea")) %>% 
  filter(ANIO %in% c(2022,2023,2024)) %>% 
  filter(SEMANA %in% semanas )

write.xlsx(diarreas,"diarreas_clarin.xlsx")
