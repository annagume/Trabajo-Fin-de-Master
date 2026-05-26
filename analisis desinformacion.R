########################################################################
# ANALISIS DE DATOS: VULNERABILIDAD A LA DESINFORMACION 
# TRABAJO HECHO POR: ANA AGUADO MESONERO
########################################################################

################# ELEGIMOS DIRECTORIO
setwd("")


################# CARGAMOS LIBRERIAS
library(readxl)
library(psych)
library(dplyr)
library(tidyr)
library(ggplot2)
library(corrplot)
library(openxlsx)
library(lavaan)
library(pwr)
library(WebPower)


################# CARGAMOS DATOS
datos <- read_excel("datos_medias.xlsx")
options(scipen = 999) # quitar notacion cientifica


##################################################################### ANALISIS DE FIABILIDAD
################# respuestas continuas
### mini task
alpha(datos[, 6:25], use = "complete.obs")

### vulnerabilidad a la desinformacion
alpha(dplyr::select(datos, starts_with("VD_")), use = "complete.obs")

### vulnerabilidad a la influencia social
alpha(dplyr::select(datos, starts_with("VIS_")), use = "complete.obs")

### values in action
alpha(dplyr::select(datos, starts_with("VIA_")), use = "complete.obs")

### pensamiento critico. curiosidad
alpha(
  dplyr::select(datos, starts_with("PC_C_")),
  use = "complete.obs",
  check.keys = TRUE
)

### personalidad
alpha(
  dplyr::select(datos, starts_with("P_")),
  use = "complete.obs",
  check.keys = TRUE
)

alpha(
  dplyr::select(datos, starts_with("P_N_")),
  use = "complete.obs",
  check.keys = TRUE
)

alpha(
  dplyr::select(datos, starts_with("P_E_")),
  use = "complete.obs",
  check.keys = TRUE
)

alpha(
  dplyr::select(datos, starts_with("P_A_")),
  use = "complete.obs",
  check.keys = TRUE
)

alpha(
  dplyr::select(datos, starts_with("P_C_")),
  use = "complete.obs",
  check.keys = TRUE
)

alpha(
  dplyr::select(datos, starts_with("P_R_")),
  use = "complete.obs",
  check.keys = TRUE
)

### moral disengagement scale
alpha(dplyr::select(datos, starts_with("MD_")), use = "complete.obs")

### dependencia
alpha(dplyr::select(datos, starts_with("DP_")), use = "complete.obs")

### perfeccionismo
alpha(dplyr::select(datos, starts_with("PF_")), use = "complete.obs")

### prudencia
alpha(dplyr::select(datos, starts_with("PD_")), use = "complete.obs")

### racionalidad
alpha(
  dplyr::select(datos, starts_with("RC_")),
  use = "complete.obs",
  check.keys = TRUE
)

vars_cor <- datos[, c(
  "racionalidad",
  "desinformacion",
  "desinformacion_basica",
  "desinformacion_cuantitativa",
  "desinformacion_cualitativa",
  "desinformacion_ojetivo",
  "desinformacion_compartir"
)]

cor(vars_cor, use = "complete.obs")["racionalidad", ]

vd_items <- dplyr::select(datos, starts_with("VD_"))
rc_items <- dplyr::select(datos, starts_with("RC_"))

res <- corr.test(vd_items, rc_items, use = "complete.obs")

# matriz de correlaciones
r <- res$r

# matriz de p-values
p <- res$p

# dejar solo las significativas
r_sig <- r
r_sig[p >= 0.05] <- NA

r_sig

# items de racionalidad
rc_items <- dplyr::select(datos, starts_with("RC_"))

# escalas de desinformacion
vars_desinfo <- datos[, c(
  "desinformacion",
  "desinformacion_basica",
  "desinformacion_cuantitativa",
  "desinformacion_cualitativa",
  "desinformacion_ojetivo",
  "desinformacion_compartir"
)]

# correlaciones con significacion
res <- corr.test(rc_items, vars_desinfo, use = "complete.obs")

r <- res$r
p <- res$p

# dejar solo las significativas
r_sig <- r
r_sig[p >= 0.05] <- NA

round(r_sig, 2)

### reflection
psych::alpha(
  dplyr::select(datos, starts_with("RF_"), -RF_4, -RF_5),
  use = "complete.obs"
)

psych::alpha(
  dplyr::select(datos, starts_with("PC_")),
  use = "complete.obs"
)

### curiosidad
alpha(dplyr::select(datos, starts_with("CD_")), use = "complete.obs")

### impresion management
alpha(dplyr::select(datos, starts_with("IM_")), use = "complete.obs")

alpha(
  dplyr::select(datos, starts_with("IM_"), -IM_7),
  use = "complete.obs"
)

### tarea 16 evalue
items_t16 <- grep("^16_", names(datos), value = TRUE)

alpha(datos[, items_t16], use = "complete.obs")

### tarea 86

# parte 1
alpha(
  datos[, paste0("86_", c(1:30))],
  use = "complete.obs",
  check.keys = TRUE
)

# parte 2
alpha(
  datos[, 500:541],
  use = "complete.obs",
  check.keys = TRUE
)

# parte 2.1
alpha(
  datos[, 500:520],
  use = "complete.obs",
  check.keys = TRUE
)

################# respuestas dicotomicas

### pensamiento critico. analisis e interpretacion
psych::alpha(
  dplyr::select(datos, starts_with("PC_I")),
  use = "complete.obs",
  check.keys = TRUE
)

### pensamiento critico. evaluacion de la informacion
alpha(
  dplyr::select(datos, starts_with("PC_E_")),
  use = "complete.obs",
  check.keys = TRUE
)

psych::omega(dplyr::select(datos, starts_with("PC_E")))

################# indices de dificultad y discriminacion

indices <- psych::alpha(
  dplyr::select(datos, starts_with("PC_E_")),
  use = "complete.obs",
  check.keys = TRUE
)

# discriminacion

discriminacion <- indices$item.stats$r.drop

discriminacion

# dificultad

dificultad <- indices$item.stats$mean

dificultad

################# recalculo de medias

datos$reflection <- rowMeans(
  dplyr::select(datos, starts_with("RF_"), -c(RF_4, RF_5)),
  na.rm = TRUE
)

datos$impression_management <- rowMeans(
  dplyr::select(datos, starts_with("IM_"), -IM_7),
  na.rm = TRUE
)


#################################################################### DESCRIPTIVOS Y GRAFICOS
vars <- c("mt", "desinformacion", "influencia_social", "values_action", "interpretacion", "pc_curiosidad", "neuroticismo", "extroversión", "apertura", "cordialidad", "responsabilidad", "moral_disengagement", "dependencia", "perfeccionismo", "prudencia", "reflection", "curiosidad", "impression_management", "t16", "t86_cont", "t86_info", "t86_com", "t86_resp", "t86_segu")

# descriptivos
old <- getOption("max.print")
options(max.print = 10000)

describe(datos[, vars])
options(max.print = old)

# graficos  
vars_resto <- setdiff(vars, vars_desinfo)

hacer_scatter <- function(var_y, vars_x, nombre_pdf) {
  pdf(nombre_pdf)
  for (i in seq(1, length(vars_x), by = 4)) {
    par(mfrow = c(2,2))
    for (j in i:min(i+3, length(vars_x))) {
      x <- datos[[vars_x[j]]]
      y <- datos[[var_y]]
      # quitar NA
      ok <- complete.cases(x, y)
      x <- x[ok]
      y <- y[ok]
      # correlación
      r <- cor(x, y)
      plot(x, y,
           main = paste0(var_y, " vs ", vars_x[j],
                         "\nr = ", round(r, 2)),
           xlab = vars_x[j],
           ylab = var_y,
           col = rgb(1, 0, 0, 0.4),
           pch = 16)
      # línea de regresión
      abline(lm(y ~ x), col = "deeppink", lwd = 2)
    }
  }
  dev.off()
}

for (v in vars_desinfo) {
  hacer_scatter(
    var_y = v,
    vars_x = vars_resto,
    nombre_pdf = paste0("scatter_", v, ".pdf")
  )
}

### influencia
vars_influencia <- c(
  "influencia_social",
  "influencia_simpatia",
  "influencia_autoridad",
  "influencia_socialproof",
  "influencia_escasez",
  "influencia_consistencia"
)

# resto de variables
vars_resto <- setdiff(vars, vars_influencia)

hacer_scatter <- function(var_y, vars_x, nombre_pdf) {
  pdf(nombre_pdf)
  for (i in seq(1, length(vars_x), by = 4)) {
    par(mfrow = c(2,2))
    for (j in i:min(i+3, length(vars_x))) {
      x <- datos[[vars_x[j]]]
      y <- datos[[var_y]]
      # eliminar NA
      ok <- complete.cases(x, y)
      x <- x[ok]
      y <- y[ok]
      # correlación
      r <- suppressWarnings(cor(x, y))
      plot(x, y,
           main = paste0(var_y, " vs ", vars_x[j],
                         "\nr = ", round(r, 2)),
           xlab = vars_x[j],
           ylab = var_y,
           col = rgb(1, 0, 0, 0.4),
           pch = 16)
      # línea de regresión
      abline(lm(y ~ x), col = "deeppink", lwd = 2)
    }
  }
  dev.off()
}

for (v in vars_influencia) {  
  hacer_scatter(
    var_y = v,
    vars_x = vars_resto,
    nombre_pdf = paste0("scatter_", v, ".pdf")
  )
}

### mt
vars_mt <- c(
  "mt", "mt_salud", "mt_tecnologia", "mt_educacion", "mt_medioambiente",
  "mt_fuente_intercambio", "mt_fuente_origen", "mt_objetividad",
  "mt_argumentacion", "mt_control")

# resto de variables
vars_resto <- setdiff(vars, vars_mt)

hacer_scatter <- function(var_y, vars_x, nombre_pdf) {
  pdf(nombre_pdf)
  for (i in seq(1, length(vars_x), by = 4)) {
    par(mfrow = c(2,2))
    for (j in i:min(i+3, length(vars_x))) {
      x <- datos[[vars_x[j]]]
      y <- datos[[var_y]]
      # eliminar NA
      ok <- complete.cases(x, y)
      x <- x[ok]
      y <- y[ok]
      # correlación
      r <- suppressWarnings(cor(x, y))
      plot(x, y,
           main = paste0(var_y, " vs ", vars_x[j],
                         "\nr = ", round(r, 2)),
           xlab = vars_x[j],
           ylab = var_y,
           col = rgb(1, 0, 0, 0.4),
           pch = 16)
      # línea de regresión
      abline(lm(y ~ x), col = "deeppink", lwd = 2)
    }
  }
  dev.off()
}

for (v in vars_mt) {
  hacer_scatter(
    var_y = v,
    vars_x = vars_resto,
    nombre_pdf = paste0("scatter_", v, ".pdf")
  )
}

### tarea 86
library(ggplot2)
pdf("graficos_items_tarea_86.pdf", width = 8, height = 6)

for(i in 1:nrow(resultados_sig)) {
  item <- resultados_sig$item[i]
  var  <- resultados_sig$variable[i]
  datos_plot <- datos %>%
    dplyr::select(all_of(c(item, var))) %>%
    dplyr::filter(!is.na(.data[[item]]), !is.na(.data[[var]])) %>%
    dplyr::group_by(.data[[item]]) %>%
    dplyr::summarise(media = mean(.data[[var]], na.rm = TRUE))
  p <- ggplot(datos_plot, aes(x = as.numeric(.data[[item]]), y = media)) +
    geom_point() +
    geom_line() +
    labs(
      title = paste("Item:", item, "| Variable:", var),
      x = paste("Nivel de", item),
      y = paste("Media de", var)
    ) +
    theme_minimal()
  print(p)
}

dev.off()

library(dplyr)
library(tidyr)

items <- names(datos)[500:541]
items <- items[order(as.numeric(gsub("\\D", "", items)))]

plot_por_grupo <- function(item, vars, titulo_grupo) {
  
  datos_plot <- datos %>%
    dplyr::select(all_of(c(item, vars))) %>%
    tidyr::pivot_longer(
      cols = all_of(vars),
      names_to = "variable",
      values_to = "valor"
    ) %>%
    dplyr::filter(!is.na(.data[[item]]), !is.na(valor)) %>%
    dplyr::group_by(.data[[item]], variable) %>%
    dplyr::summarise(media = mean(valor, na.rm = TRUE), .groups = "drop")
  
  ggplot(datos_plot, aes(x = as.numeric(.data[[item]]), y = media, color = variable)) +
    geom_point() +
    geom_line() +
    labs(
      title = paste("Item:", item, "| Grupo:", titulo_grupo),
      x = paste("Nivel de", item),
      y = "Media",
      color = "Variables"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")
}

pdf("graficos_por_grupos.pdf", width = 10, height = 7)

for(item in items) {
  
  print(plot_por_grupo(item, vars_mt, "MT"))
  print(plot_por_grupo(item, vars_desinfo, "Desinformación"))
  print(plot_por_grupo(item, vars_influencia, "Influencia"))
}

dev.off()


# histogramas
rangos <- sapply(datos[vars], function(x) range(x, na.rm = TRUE))

grupo_01 <- names(which(rangos[1,] >= 0 & rangos[2,] <= 1))
grupo_15 <- names(which(rangos[1,] >= 1 & rangos[2,] <= 5))
grupo_otros <- setdiff(vars, c(grupo_01, grupo_15))


hacer_histos <- function(lista_vars, xlim, breaks, nombre_pdf) {
  pdf(nombre_pdf)
  for (i in seq(1, length(lista_vars), by = 4)) {
    par(mfrow = c(2,2))
    for (j in i:min(i+3, length(lista_vars))) {
      x <- datos[[lista_vars[j]]]
      x <- x[!is.na(x)]
      hist(x,
           breaks = breaks,
           xlim = xlim,
           main = paste0(lista_vars[j],
                         "\nMedia = ", round(mean(x), 2)),
           col = "deeppink",
           border = "white")
      abline(v = mean(x),
             col = "purple",
             lwd = 2)
    }
  }
  
  dev.off()
}

hacer_histos( # variables tipo likert
  grupo_15,
  xlim = c(1,5),
  breaks = seq(1,5,0.5),
  nombre_pdf = "hist_likert_1_5.pdf"
)

hacer_histos( # variables 0–1
  grupo_01,
  xlim = c(0,1),
  breaks = seq(0,1,0.1),
  nombre_pdf = "hist_0_1.pdf"
)

hacer_histos_otros <- function(lista_vars, nombre_pdf) {
  pdf(nombre_pdf)  
  for (i in seq(1, length(lista_vars), by = 4)) {
    par(mfrow = c(2,2))
    for (j in i:min(i+3, length(lista_vars))) {
      v <- lista_vars[j]
      x <- datos[[v]]
      x <- x[!is.na(x)]
      rango <- range(x)
      if (v == "t16") {
        breaks <- seq(floor(rango[1]), ceiling(rango[2]), by = 1)
      } else {
        breaks <- 10
      }
      hist(x,
           breaks = breaks,
           xlim = rango,
           main = paste0(v,
                         "\nMedia = ", round(mean(x), 2)),
           col = "deeppink",
           border = "white")
      abline(v = mean(x),
             col = "purple",
             lwd = 2)
    }
  }
  
  dev.off()
}

hacer_histos_otros(
  grupo_otros,
  "hist_otros.pdf"
)

############################################################################# CORRELACIONES
# convertir todo a numerico
df <- datos[vars]

df <- data.frame(
  lapply(df, function(x) as.numeric(as.character(x)))
)

cor_pmat <- function(mat) {
  
  n <- ncol(mat)
  
  # matriz de correlaciones
  cor_mat <- cor(mat, use = "pairwise.complete.obs")
  
  # matriz de p-values
  p_mat <- matrix(NA, n, n)
  
  for (i in 1:n) {
    for (j in i:n) {
      
      test <- suppressWarnings(
        cor.test(mat[, i], mat[, j], use = "pairwise.complete.obs")
      )
      
      p_mat[i, j] <- test$p.value
      p_mat[j, i] <- test$p.value
    }
  }
  
  colnames(p_mat) <- colnames(mat)
  rownames(p_mat) <- colnames(mat)
  
  list(cor = cor_mat, p = p_mat)
}

res <- cor_pmat(df)

cor_mat <- res$cor
p_mat <- res$p

alpha <- 0.05

cor_sig <- cor_mat
cor_sig[p_mat > alpha] <- NA


######################################################################## REGRESION LINEAL
predictores <- c("mt", "influencia_social","values_action", "interpretacion", "interpretacion_ordenador", "interpretacion_dialogo", "pc_curiosidad", "personalidad", "neuroticismo", "extroversión", "apertura", "cordialidad", "responsabilidad", "moral_disengagement", "dependencia", "perfeccionismo", "prudencia", "reflection", "curiosidad", "impression_management", "t16","t86_cont", "t86_info", "t86_com", "t86_resp", "t86_segu")

# Lista para guardar resultados
resultados <- data.frame()

# Loop regresiones simples
for (var in predictores) {
  
  formula <- as.formula(
    paste("desinformacion ~", var)
  )
  
  modelo <- lm(formula, data = datos_reg)
  
  s <- summary(modelo)
  
  resultados <- rbind(
    resultados,
    data.frame(
      Predictor = var,
      B = coef(modelo)[2],
      SE = s$coefficients[2,2],
      t = s$coefficients[2,3],
      p = s$coefficients[2,4],
      R2 = s$r.squared,
      F = s$fstatistic[1],
      gl1 = s$fstatistic[2],
      gl2 = s$fstatistic[3]
    )
  )
}

# Redondear
resultados[, -1] <- round(resultados[, -1], 3); resultados

######################################################################## REGRESION MULTIPLE
# subconjunto de datos
datos_reg <- datos[, vars]

# regresion multiple
modelo <- lm(
  desinformacion ~ . - desinformacion,
  data = datos_reg
)

# resumen del modelo
summary(modelo)

#################################################################### MEDIACION Y MODERACION
# mediacion 1: Desconexión moral -> Influencia social -> Desinformación
modelo_med_1 <- '

influencia_social ~ a*moral_disengagement
desinformacion ~ b*influencia_social + c*moral_disengagement

indirecto := a*b
total := c + (a*b)

'

fit_med_1 <- sem(
  model = modelo_med_1,
  data = datos_reg,
  se = "bootstrap",
  bootstrap = 5000
)

summary(
  fit_med_1,
  standardized = TRUE,
  fit.measures = TRUE,
  ci = TRUE
)


# mediacion 2: Neuroticismo -> Influencia social -> Desinformación
modelo_med_2 <- '

influencia_social ~ a*neuroticismo
desinformacion ~ b*influencia_social + c*neuroticismo

indirecto := a*b
total := c + (a*b)

'

fit_med_2 <- sem(
  model = modelo_med_2,
  data = datos_reg,
  se = "bootstrap",
  bootstrap = 5000
)

summary(
  fit_med_2,
  standardized = TRUE,
  fit.measures = TRUE,
  ci = TRUE
)


# mediacion 3: Apertura -> Influencia social -> Desinformación
modelo_med_3 <- '

influencia_social ~ a*apertura
desinformacion ~ b*influencia_social + c*apertura

indirecto := a*b
total := c + (a*b)

'

fit_med_3 <- sem(
  model = modelo_med_3,
  data = datos_reg,
  se = "bootstrap",
  bootstrap = 5000
)

summary(
  fit_med_3,
  standardized = TRUE,
  fit.measures = TRUE,
  ci = TRUE
)


# mediacion 4: Prudencia -> Influencia social -> Desinformación
modelo_med_4 <- '

influencia_social ~ a*prudencia
desinformacion ~ b*influencia_social + c*prudencia

indirecto := a*b
total := c + (a*b)

'

fit_med_4 <- sem(
  model = modelo_med_4,
  data = datos_reg,
  se = "bootstrap",
  bootstrap = 5000
)

summary(
  fit_med_4,
  standardized = TRUE,
  fit.measures = TRUE,
  ci = TRUE
)


# mediacion 5: Dependencia -> Influencia social -> Desinformación
modelo_med_5 <- '

influencia_social ~ a*dependencia
desinformacion ~ b*influencia_social + c*dependencia

indirecto := a*b
total := c + (a*b)

'

fit_med_5 <- sem(
  model = modelo_med_5,
  data = datos_reg,
  se = "bootstrap",
  bootstrap = 5000
)

summary(
  fit_med_5,
  standardized = TRUE,
  fit.measures = TRUE,
  ci = TRUE
)


# mediacion 6: Dependencia -> Credibilidad -> Desinformación
modelo_med_6 <- '

mt ~ a*dependencia
desinformacion ~ b*mt + c*dependencia

indirecto := a*b
total := c + (a*b)

'

fit_med_6 <- sem(
  model = modelo_med_6,
  data = datos_reg,
  se = "bootstrap",
  bootstrap = 5000
)

summary(
  fit_med_6,
  standardized = TRUE,
  fit.measures = TRUE,
  ci = TRUE
)


# moderacion 1: Apertura x Influencia social
modelo_mod_1 <- lm(
  desinformacion ~ apertura * influencia_social,
  data = datos_reg
)

summary(modelo_mod_1)


# moderacion 2: Prudencia x Influencia social
modelo_mod_2 <- lm(
  desinformacion ~ prudencia * influencia_social,
  data = datos_reg
)

summary(modelo_mod_2)


# moderacion 3: Values in action x Influencia social
modelo_mod_3 <- lm(
  desinformacion ~ values_action * influencia_social,
  data = datos_reg
)

summary(modelo_mod_3)


# moderacion 4: Desconexión moral x Influencia social
modelo_mod_4 <- lm(
  desinformacion ~ moral_disengagement * influencia_social,
  data = datos_reg
)

summary(modelo_mod_4)


# moderacion 5: Influencia social x Credibilidad
modelo_mod_5 <- lm(
  desinformacion ~ influencia_social * mt,
  data = datos_reg
)

summary(modelo_mod_5)


######################################################################## POTENCIA ESTADISTICA
# numero de observaciones
n <- nrow(datos_reg)

# numero de predictores
u <- length(vars) - 1

# r2 del modelo
R2 <- summary(modelo)$r.squared

# tamaño del efecto
f2 <- R2 / (1 - R2)

# potencia estadistica
potencia <- pwr.f2.test(
  u = u,
  v = n - u - 1,
  f2 = f2,
  sig.level = 0.05
); potencia



