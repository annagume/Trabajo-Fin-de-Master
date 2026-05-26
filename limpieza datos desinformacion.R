##########################################################################
# ANALISIS DE DATOS VULNERABILIDAD A LA DESINFORMACION
# TRABAJO REALIZADO POR: ANA AGUADO MESONERO
##########################################################################

################# ELEGIMOS UN DIRECTORIO
setwd("")


################# LIBRERIAS
library(readxl)
library(dplyr)
library(writexl)
library(tidyr)


################# CARGAMOS LOS DATOS (cambiar el directorio en caso de ser necesario)
psico1 <- read.csv("datos brutos psicologia-1776168343575.csv", sep = ";")
psico2 <- read.csv("eValue60_puntuaciones_DRYZEJFMVO.csv", sep = ";")

psico1_wide <- psico1 %>%
  rename(Codigo_usuario = login) %>%
  mutate(
    id_item = paste0(substr(idtarea, 1, 2), "_", iddato)
  ) %>%
  pivot_wider(
    id_cols = Codigo_usuario,
    names_from = id_item,
    values_from = valor,
    values_fn = dplyr::first
  ) %>%
  arrange(Codigo_usuario) 

des1 <- read_excel("d1.xlsx")
des2 <- read_excel("d2.xlsx")
f3_brutos <- read_excel("F3_datos_brutos.xlsx")
f3_evalue <- read_excel("F3_evalue.xlsx")


################# CREAMOS EL DF FINAL
df_final <- inner_join(des1, des2, by = "Codigo_evalue")
df_final <- inner_join(df_final, f3_evalue, by = "Codigo_evalue")
df_final <- inner_join(df_final, f3_brutos, by = "Codigo_evalue")
df <- df_final 


################# CAMBIAMOS EL NOMBRE DE LAS COLUMNAS PARA QUE SEA MAS FACIL IDENTIICARLAS (X hace referencia al numero)

# mini task: MT_X
colnames(df)[6:25] <- paste0("MT_", 1:20)

# preguntas abiertas: ya estan -> PA_X

# vulnerabilidad a la desinformacion: basico (VD_B_X), lectura cuantitativa (VD_CN_X), lectura cualitativa (VD_CL_X), objeto mensaje (VD_O_X), compartir (VD_C_X) 
colnames(df)[28:33] <- paste0("VD_B_", 1:6)
colnames(df)[34:39] <- paste0("VD_CN_", 1:6)
colnames(df)[c(40:44, 46)] <- paste0("VD_CL_", 1:6)
colnames(df)[45] <- paste0("Control_1")
colnames(df)[47:52] <- paste0("VD_O_", 1:6)
colnames(df)[53:58] <- paste0("VD_C_", 1:6)

# vulnerabilidad a la influencia scial: simpatia (VIS_S_X), autoridad (VIS_A_X), social proof (VIS_SP_X), escasez (VIS_E_X), consistencia (VIS_C_X)
colnames(df)[59:63] <- paste0("VIS_S_", 1:5)
colnames(df)[64:68] <- paste0("VIS_A_", 1:5)
colnames(df)[69] <- paste0("Control_2")
colnames(df)[70:74] <- paste0("VIS_SP_", 1:5)
colnames(df)[75:79] <- paste0("VIS_E_", 1:5)
colnames(df)[80:84] <- paste0("VIS_C_", 1:5)

# values in action:VIA_X: VIA_X
colnames(df)[85:92] <- paste0("VIA_", 1:8)

# pensamiento critico. interpretacion informacion: bloque ordenador (PC_I_BO_X), bloque dialogo (PC_I_BD_X)
colnames(df)[93:104] <- paste0("PC_I_BO_", 1:12)
colnames(df)[105:128] <- paste0("PC_I_BD_", 1:24)

# pensamiento critico. evaluacion info: PC_E_X
colnames(df)[129:149] <- paste0("PC_E_", 1:21)

# pensamiento critico. curiosidad: PC_C_X
colnames(df)[150:177] <- paste0("PC_C_", 1:28)

# personalidad
colnames(df)[c(200, 220, 261, 292)] <- paste0("Control_", 3:6)

idx_total <- 178:301
idx_control <- c(200, 220, 261, 292)

idx_items <- setdiff(idx_total, idx_control)

nombres <- c(
  "ENA_4","EB_1","ND_3","RO_3","CCP_1","NA_4","AA_1","AIA_1","RD_2","AE_2",
  "RAD_3","CMD_1","EA_4","RLE_1","EAS_3","NA_2","AL_4","CCP_3","EB_2","AIN_1",
  "AIN_4","RP_4","NV_2","EA_1","CC_1","RP_3","EAS_4","RP_1","NE_3","EG_3",
  "AI_4","CMD_3","AIN_2","ND_2","NV_4","AI_3","NAC_1","NI_4","RO_4","EAL_2",
  "CA_3","RD_3","AI_2","CM_2","RAE_1","NV_3","AE_3","RLE_4","NA_1","CC_4",
  "EA_2","EAL_3","CCP_2","NV_1","NI_1","RAE_3","RO_1","NE_1","EAL_1","ENA_2",
  "RO_2","AIA_4","ENA_3","CM_4","AA_4","RAD_4","AIA_2","RLE_3","RD_1","AIA_3",
  "ENA_1","NI_2","RP_2","RAD_1","AE_1","CMD_4","NE_4","EG_4","CE_4","NAC_4",
  "RAD_2","RAE_2","EAL_4","ND_1","EG_2","CE_3","RAE_4","EAS_2","NI_3","CA_2",
  "CA_1","AL_1","AI_1","CCP_4","AA_2","RLE_2","CC_3","AIN_3","NAC_3","NE_2",
  "EG_1","AA_3","EAS_1","AL_2","EA_3","CM_1","CM_3","EB_3","AL_3","RD_4",
  "CE_2","NAC_2","ND_4","EB_4","AE_4","CA_4","CMD_2","NA_3","CC_2","CE_1"
)
nombres_final <- paste0("P_", sub("^(.)(.*)", "\\1_\\2", nombres))

## comporbacion
length(idx_items)      
length(nombres_final)   

colnames(df)[idx_items] <- nombres_final

# resto de escalas: 
colnames(df)[c(320, 335, 355, 375)] <- paste0("Control_", 7:10)

id_total <- 302:388
id_control <- c(320, 335, 355, 375)

id_items <- setdiff(id_total, id_control)

nombres_escalas <- c(
"IM_1","IM_2","IM_3","RC_1","MD_1","DP_1","IM_4","CD_1","IM_5","IM_6",
"DP_2","PF_1","PF_2","PD_1","PF_3","RC_2","MD_2","MD_3","PD_2",
"CD_2","DP_3","PD_3","PF_4","PD_4","CD_3","DP_4","MD_4","IM_7","DP_5",
"IM_8","DP_6","IM_9","MD_5","CD_4","RF_1","IM_10","MD_6","PF_5",
"PD_5","MD_7","RC_3","RF_2","RF_3","RC_4","RC_5","MD_8","IM_11","IM_12",
"RC_6","IM_13","DP_7","IM_14","PF_6","PF_7","PD_6","PD_7","DP_8",
"IM_15","PF_8","MD_9","MD_10","PF_9","IM_16","CD_5","IM_17","DP_9","RF_4",
"IM_18","RC_7","RF_5","RC_8","MD_11","CD_6","RF_6","MD_12","PD_8",
"IM_19","IM_20","DP_10","PF_10","RC_9","PD_9","PD_10"
)

## comporbacion
length(id_items)      
length(nombres_escalas)   

colnames(df)[id_items] <- nombres_escalas

# comprobacion nombres columnas
colnames(df)

# recodificamos: inverso
items_idx <- c(28:33, 34:39, 40:44, 46, 47:52, 88, 92, 151, 158, 163, 166, 167, 168, 172, 173, 174, 177, 178, 181, 182, 188, 189, 190, 194, 195, 198, 199, 204, 205, 206, 208, 210, 211, 213, 216, 217, 219, 221, 223, 226, 227, 229, 232, 240, 241, 243, 244, 245, 247, 249, 251, 252, 255, 256, 257, 258, 259, 266, 269, 274, 275, 278, 282, 285, 286, 287, 289, 290, 294, 296, 297, 298, 303, 304, 305, 310, 311, 315, 316, 317, 321, 326, 334, 341, 342, 350, 360, 362, 367, 371, 372, 376, 382, 387, 388)

df[, items_idx] <- 6 - df[, items_idx]

# recodificamos: clave/correccion

claves_interpretacion <- c(1,2,2,2, 2,2,1,2, 2,1,2,1, 2,2,2,1, 2,2,2,1, 1,2,2,2, 2,2,2,1, 2,1,2,2, 1,1,2,2)
df[, 93:128] <- sweep(df[, 93:128], 2, claves_interpretacion, FUN = "==") * 1

claves_evaluacion <- c(2,2,1, 1,1,2, 2,1,1, 1,2,1, 2,1,1, 1,2,2, 1,1,2)
df[, 129:149] <- sweep(df[, 129:149], 2, claves_evaluacion, FUN = "==") * 1

write_xlsx(df, "datos_psinvestiga_limpios.xlsx")

