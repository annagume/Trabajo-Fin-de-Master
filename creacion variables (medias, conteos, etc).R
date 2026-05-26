########################################################################
# CREACION VARIABLES
# TRABAJO REALIZADO POR: ANA AGUADO MESONERO
########################################################################

################# ELEGIMOS UN DIRECTORIO
setwd("")


################# LIBRERIAS
library(readxl)
library(dplyr)
library(writexl)
library(tidyr)

################# CARGAMOS LOS DATOS (cambiar el directorio en caso de ser necesario)
datos <- read_excel("datos_psinvestiga_limpios.xlsx")

### eliminamos datos brutos de la tarea 16 salvo los items para hacer los conteos 
keep_codes <- c("10001","10002","10003", "10101","10102","10103", "10201","10202","10203", "10301","10302","10303", "10401","10402","10403")
keep_vars <- paste0("16_", keep_codes)
datos <- datos[, !(grepl("^16_", names(datos)) & !(names(datos) %in% keep_vars))]

datos <- datos[, !names(datos) %in% c("86_73", "86_74","86_1000","86_1001","86_1002","86_1003")] # tiempo en que tardan en hacer todo

### datos perdidos tareas evalue 
# 470–499: -1 → NA
datos[, 470:499][datos[, 470:499] == -1] <- NA

# 500–520: 9 → NA
datos[, 500:520][datos[, 500:520] == 9] <- NA

# 521–541: -1 → NA
datos[, 521:541][datos[, 521:541] == -1] <- NA


## creamos medias de la minitask 
datos$mt <- rowMeans(datos[, 6:25], na.rm = TRUE)
datos$mt_salud <- rowMeans(datos[, c(6, 11, 16, 17, 21)], na.rm = TRUE)
datos$mt_tecnologia <- rowMeans(datos[, c(8, 10, 12, 14, 20)], na.rm = TRUE)
datos$mt_educacion <- rowMeans(datos[, c(13, 15, 18, 22, 23)], na.rm = TRUE)
datos$mt_medioambiente <- rowMeans(datos[, c(7, 9, 19, 24, 25)], na.rm = TRUE)

datos$mt_fuente_intercambio <- rowMeans(datos[, c(6, 10, 22, 25)], na.rm = TRUE)
datos$mt_fuente_origen <- rowMeans(datos[, c(7, 8, 18, 21)], na.rm = TRUE)
datos$mt_objetividad <- rowMeans(datos[, c(9, 13, 14, 17)], na.rm = TRUE)
datos$mt_argumentacion <- rowMeans(datos[, c(11, 15, 20, 24)], na.rm = TRUE)
datos$mt_control <- rowMeans(datos[, c(12, 16, 19, 23)], na.rm = TRUE)

### creamos medias de todas las variables por faceta
datos <- datos %>%
  mutate(
    desinformacion = rowMeans(dplyr::select(., starts_with("VD_")), na.rm = TRUE),
    desinformacion_basica = rowMeans(dplyr::select(., starts_with("VD_B_")), na.rm = TRUE),
    desinformacion_cuantitativa = rowMeans(dplyr::select(., starts_with("VD_CN_")), na.rm = TRUE),
    desinformacion_cualitativa = rowMeans(dplyr::select(., starts_with("VD_CL_")), na.rm = TRUE),
    desinformacion_ojetivo = rowMeans(dplyr::select(., starts_with("VD_O_")), na.rm = TRUE),
    desinformacion_compartir = rowMeans(dplyr::select(., starts_with("VD_C_")), na.rm = TRUE),
    influencia_social = rowMeans(dplyr::select(., starts_with("VIS_")), na.rm = TRUE),
    influencia_simpatia = rowMeans(dplyr::select(., starts_with("VIS_S_")), na.rm = TRUE),
    influencia_autoridad = rowMeans(dplyr::select(., starts_with("VIS_A_")), na.rm = TRUE),
    influencia_socialproof = rowMeans(dplyr::select(., starts_with("VIS_SP_")), na.rm = TRUE),
    influencia_escasez = rowMeans(dplyr::select(., starts_with("VIS_E_")), na.rm = TRUE),
    influencia_consistencia = rowMeans(dplyr::select(., starts_with("VIS_C_")), na.rm = TRUE),
    values_action = rowMeans(dplyr::select(., starts_with("VIA_")), na.rm = TRUE),
    pensamiento_critico = rowMeans(dplyr::select(., starts_with("PC_")), na.rm = TRUE),
    interpretacion = rowMeans(dplyr::select(., starts_with("PC_I_")), na.rm = TRUE),
    interpretacion_ordenador = rowMeans(dplyr::select(., starts_with("PC_I_BO_")), na.rm = TRUE),
    interpretacion_dialogo = rowMeans(dplyr::select(., starts_with("PC_I_BD_")), na.rm = TRUE),
    evaluacion = rowMeans(dplyr::select(., starts_with("PC_E_")), na.rm = TRUE),
    pc_curiosidad = rowMeans(dplyr::select(., starts_with("PC_C_")), na.rm = TRUE),
    personalidad = rowMeans(dplyr::select(., starts_with("P_")), na.rm = TRUE),
    neuroticismo = rowMeans(dplyr::select(., starts_with("P_N_")), na.rm = TRUE),
    extroversión = rowMeans(dplyr::select(., starts_with("P_E_")), na.rm = TRUE),
    apertura  = rowMeans(dplyr::select(., starts_with("P_A_")), na.rm = TRUE),
    cordialidad = rowMeans(dplyr::select(., starts_with("P_C_")), na.rm = TRUE),
    responsabilidad = rowMeans(dplyr::select(., starts_with("P_R_")), na.rm = TRUE),
    ansiedad = rowMeans(dplyr::select(., starts_with("P_N_A_")), na.rm = TRUE),
    enojo = rowMeans(dplyr::select(., starts_with("P_N_E_")), na.rm = TRUE),
    depresión = rowMeans(dplyr::select(., starts_with("P_N_D_")), na.rm = TRUE),
    autoconsciencia = rowMeans(dplyr::select(., starts_with("P_N_AC_")), na.rm = TRUE),
    inmoderación = rowMeans(dplyr::select(., starts_with("P_N_I_")), na.rm = TRUE), 
    vulnerabilidad = rowMeans(dplyr::select(., starts_with("P_N_V_")), na.rm = TRUE), 
    amabilidad = rowMeans(dplyr::select(., starts_with("P_E_A_")), na.rm = TRUE),
    gregarismo = rowMeans(dplyr::select(., starts_with("P_E_G_")), na.rm = TRUE),
    asertividad = rowMeans(dplyr::select(., starts_with("P_E_AS_")), na.rm = TRUE),
    nivel_actividad = rowMeans(dplyr::select(., starts_with("P_E_NA_")), na.rm = TRUE),
    busqueda_emociones = rowMeans(dplyr::select(., starts_with("P_E_B_")), na.rm = TRUE),  
    alegria = rowMeans(dplyr::select(., starts_with("P_E_AL_")), na.rm = TRUE),
    
    imaginacion = rowMeans(dplyr::select(., starts_with("P_A_I_")), na.rm = TRUE),
    intereses_artisticos = rowMeans(dplyr::select(., starts_with("P_A_IA_")), na.rm = TRUE),
    emocion = rowMeans(dplyr::select(., starts_with("P_A_E_")), na.rm = TRUE),
    aventura = rowMeans(dplyr::select(., starts_with("P_A_A_")), na.rm = TRUE),
    intelecto = rowMeans(dplyr::select(., starts_with("P_A_IN_")), na.rm = TRUE),
    liberalismo = rowMeans(dplyr::select(., starts_with("P_A_L_")), na.rm = TRUE),
    confianza = rowMeans(dplyr::select(., starts_with("P_C_C_")), na.rm = TRUE),
    moralidad = rowMeans(dplyr::select(., starts_with("P_C_M_")), na.rm = TRUE),
    altruismo = rowMeans(dplyr::select(., starts_with("P_C_A_")), na.rm = TRUE),
    cooperacion = rowMeans(dplyr::select(., starts_with("P_C_CP_")), na.rm = TRUE),
    modestia = rowMeans(dplyr::select(., starts_with("P_C_MD_")), na.rm = TRUE),
    empatia = rowMeans(dplyr::select(., starts_with("P_C_E_")), na.rm = TRUE),
    autoeficacia = rowMeans(dplyr::select(., starts_with("P_R_AE_")), na.rm = TRUE),
    orden = rowMeans(dplyr::select(., starts_with("P_R_O_")), na.rm = TRUE),
    debilidad = rowMeans(dplyr::select(., starts_with("P_R_D_")), na.rm = TRUE),
    logro_esfuerzo = rowMeans(dplyr::select(., starts_with("P_R_LE_")), na.rm = TRUE),
    autodisciplina = rowMeans(dplyr::select(., starts_with("P_R_AD_")), na.rm = TRUE),
    precaucion = rowMeans(dplyr::select(., starts_with("P_R_P_")), na.rm = TRUE),
    moral_disengagement = rowMeans(dplyr::select(., starts_with("MD_")), na.rm = TRUE),
    dependencia = rowMeans(dplyr::select(., starts_with("DP_")), na.rm = TRUE),
    perfeccionismo = rowMeans(dplyr::select(., starts_with("PF_")), na.rm = TRUE),
    prudencia = rowMeans(dplyr::select(., starts_with("PD_")), na.rm = TRUE),
    racionalidad = rowMeans(dplyr::select(., starts_with("RC_")), na.rm = TRUE),
    reflection = rowMeans(dplyr::select(., starts_with("RF_")), na.rm = TRUE),
    curiosidad = rowMeans(dplyr::select(., starts_with("CD_")), na.rm = TRUE),
    impression_management = rowMeans(dplyr::select(., starts_with("IM_")), na.rm = TRUE)
  )
### conteos tarea 16
items_t16 <- grep("^16_", names(datos), value = TRUE)

datos$t16 <- rowSums(datos[, items_t16], na.rm = TRUE)

### media tarea 86
## parte 1
datos$t86_cont <- rowMeans(datos[, paste0("86_", c(1,7,11,17,20,24))], na.rm = TRUE)

datos$t86_info <- rowMeans(datos[, paste0("86_", c(2,12,13,14,26,28))], na.rm = TRUE)

datos$t86_com <- rowMeans(datos[, paste0("86_", c(3,5,8,10,18,25))], na.rm = TRUE)

datos$t86_resp <- rowMeans(datos[, paste0("86_", c(4,6,15,21,23,27))], na.rm = TRUE)

datos$t86_segu <- rowMeans(datos[, paste0("86_", c(9,16,19,22,29,30))], na.rm = TRUE)

## parte 2: cada item es una categoria, asi que no se necesitan las medidas
datos$t86_p2_1 <- rowMeans(datos[, 500:520], na.rm = TRUE) # parte 1
datos$t86_p2_2 <- rowMeans(datos[, 521:541], na.rm = TRUE) # parte 2

##guardamos el archivo con las medias
write_xlsx(datos, "datos_medias.xlsx")

