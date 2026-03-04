#SETUP ------
##abrir paquetes
library(tidyverse)
library(googledrive)
library(googlesheets4)
library(archive)
library(data.table)
library(readxl)
library(openxlsx)
library(dplyr)
library(janitor)


gs4_auth("@gmail.com")
drive_auth("@gmail.com")

rm(list = ls())
gc()


#IMPORTACION DE BASES PROCESADAS

archivos <- drive_ls(
  path = "https://drive.google.com/drive/folders/")

##crear el archivo output si no existe en la ruta que marca error
for(i in 1:nrow(archivos)){
  
  filename <- archivos$name[i]
  drive_download(archivos$id[i],  
                 path = str_c("./output/",filename,sep = ""),
                 overwrite = TRUE)
}

#IMPORTAR BASES ----

archivos_locales <- list.files("./output/")

print(archivos_locales)


NOMINAL <- readRDS("./output/CABA_NOMINAL_PROCESADO.RDS")


#reordenar columnas


vars_nominal <- read_sheet(ss = "https://docs.google.com/spreadsheets/",
                           sheet = "ref_VARIABLES_GRUPO")

vars_nominal <- vars_nominal %>% 
  arrange(orden)

NOMINAL <- NOMINAL %>% 
  select(all_of(vars_nominal$nombre_var), everything())

ucirag_nominal <- NOMINAL %>% 
  filter(str_detect(GRUPO_EVENTO,"entinela"))

unira_nominal <- NOMINAL %>%
  filter(str_detect(GRUPO_EVENTO, regex("entinela", ignore_case = TRUE))) %>% 
  filter(anio_bes == 2024) %>% 
  filter(PROVINCIA_RESIDENCIA == "CABA" | PROVINCIA_RESIDENCIA == "*sin dato*") %>% 
  group_by(anio_bes, sepi_bes, clasificacion_bes) %>% 
  summarise(cantidad = n(), .groups = 'drop') %>% 
  ungroup() %>% 
  mutate(sepi_bes = as.character(sepi_bes)) %>% 
  pivot_wider(names_from = clasificacion_bes, values_from = cantidad) %>% 
  janitor::adorn_totals(where = c("row", "col"))


##Febril exantemica
efe_nominal <- NOMINAL %>% 
  filter(str_detect(GRUPO_EVENTO, regex("Enfermedad Febril Exantemática-EFE \\(Sarampión/Rubéola\\)", ignore_case = TRUE)))

efe_nominal <- NOMINAL %>% 
  filter(str_detect(GRUPO_EVENTO, "Febril Exantemática"))

sarampion_nominal <- NOMINAL %>%
  filter(str_detect(GRUPO_EVENTO, regex("Enfermedad Febril Exantemática-EFE", ignore_case = TRUE))) %>% 
  filter(anio_bes == 2024) %>% 
  filter(PROVINCIA_RESIDENCIA == "CABA" | PROVINCIA_RESIDENCIA == "*sin dato*") %>% 
  group_by(anio_bes, sepi_bes, clasificacion_bes) %>% 
  summarise(cantidad = n(), .groups = 'drop') %>% 
  ungroup() %>% 
  mutate(sepi_bes = as.character(sepi_bes)) %>% 
  pivot_wider(names_from = clasificacion_bes, values_from = cantidad, values_fill = list(cantidad = 0)) %>%  # Rellena con ceros
  mutate(across(where(is.numeric), ~ replace_na(., 0))) %>%  # Asegúrate de que todos los NAs sean ceros
  janitor::adorn_totals(where = c("row", "col"))

##Coqueluche

coqueluche_nominal <- NOMINAL %>% 
  filter(str_detect(GRUPO_EVENTO, regex("Coqueluche", ignore_case = TRUE)))

coque_nominal <- NOMINAL %>% 
  filter(str_detect(EVENTO,"Coqueluche")) %>% 
  filter(anio_bes == 2024) %>% 
  filter(
    PROVINCIA_RESIDENCIA == "CABA" | PROVINCIA_RESIDENCIA == "*sin dato*" ) %>% 
  group_by(anio_bes, sepi_bes, clasificacion_bes) %>% 
  summarise(
    cantidad = n()
  ) %>% 
  ungroup() %>% 
  mutate(
    sepi_bes = as.character(sepi_bes)
  ) %>% 
  pivot_wider(names_from = clasificacion_bes,
              values_from = cantidad) %>% 
  janitor::adorn_totals(where = c("row","col"))

##Parotiditis

parotiditis_nominal <- NOMINAL %>% 
  filter(str_detect(GRUPO_EVENTO, regex("Parotiditis", ignore_case = TRUE)))

paroti_nominal <- NOMINAL %>% 
  filter(str_detect(EVENTO,"Parotiditis")) %>% 
  filter(anio_bes == 2024) %>% 
  filter(
    PROVINCIA_RESIDENCIA == "CABA" | PROVINCIA_RESIDENCIA == "*sin dato*" ) %>% 
  group_by(anio_bes, sepi_bes, clasificacion_bes) %>% 
  summarise(
    cantidad = n()
  ) %>% 
  ungroup() %>% 
  mutate(
    sepi_bes = as.character(sepi_bes)
  ) %>% 
  pivot_wider(names_from = clasificacion_bes,
              values_from = cantidad) %>% 
  janitor::adorn_totals(where = c("row","col"))

##Viruela Símica

simica_nominal <- NOMINAL %>%
  filter(str_detect(GRUPO_EVENTO, regex("viruela", ignore_case = TRUE)))

viruela_nominal <- NOMINAL %>% 
  filter(str_detect(EVENTO,"símica")) %>% 
  filter(anio_bes == 2024) %>% 
  filter(
    PROVINCIA_RESIDENCIA == "CABA" | PROVINCIA_RESIDENCIA == "*sin dato*" ) %>% 
  group_by(anio_bes, sepi_bes, clasificacion_bes) %>% 
  summarise(
    cantidad = n()
  ) %>% 
  ungroup() %>% 
  mutate(
    sepi_bes = as.character(sepi_bes)
  ) %>% 
  pivot_wider(names_from = clasificacion_bes,
              values_from = cantidad) %>% 
  janitor::adorn_totals(where = c("row","col"))


##Transmisión Materno-Infantil y pesquisa neonatal 

MyIpesquisaneo_nominal <- NOMINAL %>%
  filter(str_detect(tolower(recla_categoria), fixed("Transmisión Materno-Infantil", ignore_case = TRUE)))

MyIpesquisaneo_nominal <- NOMINAL %>%
  filter(str_detect(tolower(recla_categoria), fixed("pesquisa neonatal", ignore_case = TRUE)))

##Sindrome Uremico Hemolítico

  SUH_nominal <- NOMINAL %>%
  filter(str_detect(tolower(GRUPO_EVENTO), fixed("suh", ignore_case = TRUE)))

  ##Diarreas
  
 Diarrea_nominal <- NOMINAL %>%
    filter(str_detect(tolower(GRUPO_EVENTO), fixed("Diarrea", ignore_case = TRUE)))
 
 diar_nominal <- NOMINAL %>%
   filter(str_detect(GRUPO_EVENTO, regex("Diarrea", ignore_case = TRUE))) %>% 
   filter(anio_bes == 2024) %>% 
   filter(PROVINCIA_RESIDENCIA == "CABA" | PROVINCIA_RESIDENCIA == "*sin dato*") %>% 
   group_by(anio_bes, sepi_bes, clasificacion_bes) %>% 
   summarise(cantidad = n(), .groups = 'drop') %>% 
   ungroup() %>% 
   mutate(sepi_bes = as.character(sepi_bes)) %>% 
   pivot_wider(names_from = clasificacion_bes, values_from = cantidad) %>% 
   janitor::adorn_totals(where = c("row", "col"))

##Meningoencefalitis e invasivas
Meningeo_e_Invasivas_nominal <- NOMINAL %>%
  filter(
    str_detect(tolower(GRUPO_EVENTO), fixed("Meningoencefalitis", ignore_case = TRUE)) |
      str_detect(tolower(GRUPO_EVENTO), fixed("invasivas", ignore_case = TRUE))
  )


###VERO Poliomielitis-PAF en menores de 15 años y otros casos sospechosos

# Filtrar datos de NOMINAL para cualquier ocurrencia de "Poliomielitis" y "PAF"
poliomielitis_nominal <- NOMINAL %>% 
  filter(str_detect(tolower(GRUPO_EVENTO), "poliomielitis-paf"))

poliomielitis_nominal <- NOMINAL %>% 
  filter(str_detect(tolower(GRUPO_EVENTO), "poliomielitis"))

polio_nominal <- NOMINAL %>%
  filter(str_detect(GRUPO_EVENTO, regex("poliomielitis", ignore_case = TRUE))) %>% 
  filter(anio_bes == 2024) %>% 
  filter(PROVINCIA_RESIDENCIA == "CABA" | PROVINCIA_RESIDENCIA == "*sin dato*") %>% 
  group_by(anio_bes, sepi_bes, clasificacion_bes) %>% 
  summarise(cantidad = n(), .groups = 'drop') %>% 
  ungroup() %>% 
  mutate(sepi_bes = as.character(sepi_bes)) %>% 
  pivot_wider(names_from = clasificacion_bes, values_from = cantidad) %>% 
  janitor::adorn_totals(where = c("row", "col"))

# Agregar la columna 'comentarios' vacía en la tabla 'poliomelitis_nominal'
poliomielitis_nominal <- poliomielitis_nominal %>%
  mutate(comentarios = NA)

# Filtrar los casos sospechosos
casos_sospechosos <- poliomielitis_nominal%>% 
  filter(str_detect(tolower(CLASIFICACION_MANUAL), "sospechoso"))

# Agregar la columna 'comentarios' vacía en la tabla 'casos_sospechosos'
casos_sospechosos <- casos_sospechosos%>% 
  mutate(comentarios = NA)

# Hepatitis B

hep_nominal <- NOMINAL %>% 
  filter(str_detect(GRUPO_EVENTO, "Hepatitis"))

# Crear carpeta en Google Drive

carpeta <- drive_mkdir("Lunes251216", path = "https://drive.google.com/drive/u/1/folders/")


# Función para guardar un data frame en Google Drive
guardar_en_drive <- function(datos, nombre_archivo, carpeta_id) {
  path_archivo <- paste0(getwd(), "/", nombre_archivo, ".xlsx")
  write.xlsx(datos, file = path_archivo)
  drive_upload(path_archivo, path = carpeta_id)
  file.remove(path_archivo)  # Eliminar archivo local después de subirlo
}

# Crear listas de data frames según la numeración deseada
primeros <- list(
  ucirag_nominal = ucirag_nominal,
  unira_nominal = unira_nominal
)

segundos <- list(
  coqueluche_nominal = coqueluche_nominal,
  coque_nominal = coque_nominal
)

terceros <- list(
  poliomielitis_nominal = poliomielitis_nominal,
  poli_nominal = polio_nominal,
  casos_sospechosos = casos_sospechosos
)

cuartos <- list(
  MyIpesquisaneo_nominal = MyIpesquisaneo_nominal
)

quintos <- list(
  efe_nominal = efe_nominal,
  sarampion_nominal = sarampion_nominal
)

sextos <- list(
  simica_nominal = simica_nominal,
  viruela_nominal = viruela_nominal
)

septimos <- list(
  SUH_nominal =   SUH_nominal
)

octavos <- list(
  Meningeo_e_Invasivas_nominal = Meningeo_e_Invasivas_nominal
)

novenos <-list(
  Diarrea_nominal = Diarrea_nominal, 
  diar_nominal = diar_nominal
)

decimos <-list(
  hep_nominal = hep_nominal
)

# Guardar cada par de data frames como archivos separados
guardar_en_drive(primeros, "efe_nominal", carpeta$id)
guardar_en_drive(segundos, "coqueluche_nominal", carpeta$id)
guardar_en_drive(terceros, "poliomielitis_nominal", carpeta$id)
guardar_en_drive(cuartos, "MyIpesquisaneo_nominal", carpeta$id)
guardar_en_drive(quintos, "efe_sarampion_nominal", carpeta$id)
guardar_en_drive(sextos, "simica_nominal", carpeta$id)
guardar_en_drive(septimos, "SUH_nominal", carpeta$id)
guardar_en_drive(octavos, "Meningeo_e_Invasivas_nominal", carpeta$id)
guardar_en_drive(novenos, "Diarrea_nominal", carpeta$id)
guardar_en_drive(decimos, "hep_nominal", carpeta$id)


