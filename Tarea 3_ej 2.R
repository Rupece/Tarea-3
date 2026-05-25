### Tarea 3: Inversion ###

# Ejercicio 2 #

library(readxl)
library(tidyverse)
library(zoo)
library(lubridate)
library(scales)
library(dplyr)
library(stringr)
library(tidyr)
library(dynlm)
library(lmtest)
library(sandwich)
library(stargazer)

source("C:/Users/Rupec/OneDrive/Escritorio/R/graf_excel.R")
ruta <- setwd("C:/Users/Rupec/OneDrive/Escritorio/ME/Segundo semestre/Macroeconomia II/3. Inversion") # directorio de la computadora


# a) Descarga de datos 
  # Producto Interno Bruto trimestral desest 1988 T1 - 2025 T4
  # Inversion fija bruta desest ene 1993 - dic 2025 

  # PIB
  pib_raw <- read_excel("PIB_desest_2018.xlsx",
                      col_names = FALSE,
                      col_types = "text")
  pib_raw <- pib_raw[, colSums(!is.na(pib_raw)) > 0] #borramos NAs
  
  fila_años <- 4 # Fila años
  fila_trim <- 5 # Fila trimestres
  fila_pib <- 6 # Fila PIB
  años <- unlist(pib_raw[fila_años, -1])[2:133] # Extraemos años, trimestres y PIB 
  trim <- unlist(pib_raw[fila_trim, -1])[2:133]
  pib_val <- unlist(pib_raw[fila_pib, -1])[2:133]
  
  trim_num <- recode(trim,
                     "I" = "1",
                     "II" = "2",
                     "III" = "3",
                     "IV" = "4")  
  pib_val <- as.numeric(gsub(",", "", pib_val)) # Cambiamos los trimestres de string a numericos
  
  fecha_pib <- paste0(años, "T", trim_num)
  año_inicio_pib <- as.numeric(años[1])
  trim_inicio_pib <- as.numeric(trim_num[1])
  
  PIB_ts <- ts(pib_val,
               start = c(año_inicio_pib, trim_inicio_pib),
               frequency = 4) # serie de tiempo PIB a precios de 2018 desestacionalizado
  
  # Inversion fija bruta
  inv_raw <- read_excel("Inversion_desest_2018.xlsx",
                        col_names = FALSE,
                        col_types = "text")
  inv_raw <- inv_raw[, colSums(!is.na(inv_raw)) > 0] # borramos NAs
  
  fila_años_i <- 5 # Fila años
  fila_mes_i <- 6 # Fila meses
  fila_inv <- 7 # Fila inversion
  años_i <- unlist(inv_raw[fila_años_i, -1])[3:398]
  meses_i <- unlist(inv_raw[fila_mes_i, -1])[3:398]
  inv_val <- unlist(inv_raw[fila_inv, -1])[3:398]
  inv_val <- as.numeric(gsub(",", "", inv_val))
  
  mes_num <- recode(meses_i,
                    "ENE" = 1,
                    "FEB" = 2,
                    "MAR" = 3,
                    "ABR" = 4,
                    "MAY" = 5,
                    "JUN" = 6,
                    "JUL" = 7,
                    "AGO" = 8,
                    "SEP" = 9,
                    "OCT" = 10,
                    "NOV" = 11,
                    "DIC" = 12)

  fecha_mensual <- as.yearmon(
    paste(años_i, mes_num),
    "%Y %m"
  )
  inv_mensual <- zoo(inv_val,
                     order.by = fecha_mensual)
  
  inv_trim <- aggregate(inv_mensual,
                        as.yearqtr,
                        mean) # Promedio trimestral

  fechas_q <- format(index(inv_trim), "%YQ%q")
  fechas_q <- gsub("Q", "T", fechas_q)
  
  año_inicio_i <- as.numeric(substr(fechas_q[1], 1, 4))
  trim_inicio_i <- as.numeric(substr(fechas_q[1], 6, 6))
  INV_ts <- ts(as.numeric(inv_trim),
               start = c(año_inicio_i, trim_inicio_i),
               frequency = 4) # Serie de tiempo trimestral Inversion fija bruta base 2018 desestacionalizada


  datos_ts <- ts.union(
    PIB = PIB_ts/100000,
    Inversión = INV_ts
  ) # Serie de tiempo conjunta
  
  grafica_excel(datos_ts[,1:2],mostrar_leyenda = T, colores = c("red","blue"), y_break_by = 25,date_breaks = "2 years", grosor_linea = 0.6, titulo = "Grafica 1: PIB real e Inversión fija bruta",subtitulo = "Precios constantes de 2018, a.e.", fuente = "Fuente: elaboración propia con datos del INEGI")
  
# b) Grafique la relación entre los cambios de I y los de Y, es decir, grafique los puntos (%ΔYt,%ΔIt) poniendo la inversión en el eje de las ordenadas.  
  
  # Calculamos los cambios porcentuales
  dPIB <- 100 * diff(log(PIB_ts))
  dINV <- 100 * diff(log(INV_ts))

  cambios_ts <- ts.union(
    PIB = dPIB,
    Inversión = dINV
  ) # Series de los cambios porcentuales en serie de tiempo
    cambios_df <- data.frame(
    dPIB = as.numeric(cambios_ts[,1]),
    dINV = as.numeric(cambios_ts[,2])
  ) # Serie conjunta
    
  ggplot(cambios_df,
           aes(x = dPIB,
               y = dINV)) +
      
      geom_point(size = 2,
                 alpha = 0.7) +
      
      geom_smooth(method = "lm",
                  se = FALSE) +
      
      theme_minimal(base_size = 14) +
      
      labs(
        title = "Gráfica 2: Relación entre cambios del PIB y la inversión",
        subtitle = "Por ciento",
        x = expression(paste("%", Delta, "Y"[t])),
        y = expression(paste("%", Delta, "I"[t]))
      )

# c) Volatilidad y covarianza
  
  # Desviaciones estandar de las series
  vol_pib <- sd(dPIB, na.rm = TRUE) 
  vol_inv <- sd(dINV, na.rm = TRUE)
  cov_pib_inv <- cov(dPIB,
                     dINV,
                     use = "complete.obs") # Covarianza entre pib e inversion 
  
  grafica_excel(cambios_ts[,1:2],mostrar_leyenda = T, colores = c("red","blue"), y_break_by = 10,date_breaks = "2 years", grosor_linea = 0.6, titulo = "Grafica 3: Variación PIB real e Inversión fija bruta",subtitulo = "Por ciento", fuente = "Fuente: elaboración propia con datos del INEGI")

# d) Tasa de interés real ex-ante y ex-post
  
  # Descargamos del SIE la tasa de interés objetivo del Banco de México (tasa de interés nominal) y dos series de la inflación, la inflación observada para calcular la tasa 
  # de interés real ex-post y la expectativa de inflación a 12 meses de la encuesta a especialistas del Banco de México para la tasas de interés real ex-ante
  
  # Como el objetivo de la tasa de interés a 1 día se empezó a usar desde 2008, para el periodo previo se usa la tasa de interés de los CETES a 28 días

  tasa_raw <- read_excel("Tasa_obj.xlsx", sheet = "Tasa")  # tasa de interés objetivo del Banco de México
  inf_raw <- read_excel("Inflacion_gen.xlsx", skip = 17) # Tasa de inflacion general anual
  exp_raw <- Exp_inflacion_12 <- read_excel("Exp_inflacion_12.xlsx", skip = 17) # Expectativa de inflacion general a 12 meses Encuesta Banxico
  
  # Generamos las series trimestrales
  
  #Inflacion general anual
  fechas_inf <- inf_raw[,1] %>%
    pull() %>%
    as.Date(origin = "1899-12-30")
  
  inflacion <- inf_raw[,2] %>%
    pull() %>%
    as.numeric()
  inflacion_m <- zoo(
    inflacion,
    order.by = as.yearmon(fechas_inf)
  )
  inflacion_q <- aggregate(
    inflacion_m,
    as.yearqtr,
    mean
  )

  fechas_q_inf <- format(index(inflacion_q), "%YQ%q")
  fechas_q_inf <- gsub("Q", "T", fechas_q_inf)
  
  año_inicio_inf <- as.numeric(substr(fechas_q_inf[1],1,4))
  trim_inicio_inf <- as.numeric(substr(fechas_q_inf[1],6,6))
  
  Inflacion_ts <- ts(
    as.numeric(inflacion_q),
    start = c(año_inicio_inf, trim_inicio_inf),
    frequency = 4
  )

  # Expectativa de inflación general a 12 meses
  fechas_exp_inf <- exp_raw[,1] %>%
    pull() %>%
    as.Date(origin = "1899-12-30")
  
  exp_inflacion <- exp_raw[,2] %>%
    pull() %>%
    as.numeric()
  exp_inf_m <- zoo(
    exp_inflacion,
    order.by = as.yearmon(fechas_exp_inf)
  )
  exp_inf_q <- aggregate(
    exp_inf_m,
    as.yearqtr,
    mean
  )
  
  fechas_q_expinf <- format(index(exp_inf_q), "%YQ%q")
  fechas_q_expinf <- gsub("Q", "T", fechas_q_expinf)
  
  año_inicio_expinf <- as.numeric(substr(fechas_q_expinf[1],1,4))
  trim_inicio_expinf <- as.numeric(substr(fechas_q_expinf[1],6,6))
  
  Exp_inflacion_ts <- ts(
    as.numeric(exp_inf_q),
    start = c(año_inicio_expinf, trim_inicio_expinf),
    frequency = 4
  )
  
  # Tasa de interés objetivo
  fechas_tasa <- tasa_raw[,1] %>%
    pull() %>%
    as.Date(origin = "1899-12-30")
  
  Tasa_nominal <- tasa_raw[,2] %>%
    pull() %>%
    as.numeric()
  Tasa_nominal_m <- zoo(
    Tasa_nominal,
    order.by = as.yearmon(fechas_tasa)
  )
  Tasa_nominal_q <- aggregate(
    Tasa_nominal_m,
    as.yearqtr,
    mean
  )
  
  fechas_q_tasa <- format(index(Tasa_nominal_q), "%YQ%q")
  fechas_q_tasa <- gsub("Q", "T", fechas_q_tasa)
  
  año_inicio_tasa <- as.numeric(substr(fechas_q_tasa[1],1,4))
  trim_inicio_tasa <- as.numeric(substr(fechas_q_tasa[1],6,6))
  
  Tasa_nominal_ts <- ts(
    as.numeric(Tasa_nominal_q),
    start = c(año_inicio_tasa, trim_inicio_tasa),
    frequency = 4
  )
  
  # Recortamos las series a 1999, el periodo mas corto
  
  inicio_comun <- c(1999,1)
  fin_comun <- c(2025,4)
  
  Inflacion_2 <- window(
    Inflacion_ts,
    start = inicio_comun,
    end = fin_comun
  )
  
  Exp_inflacion_2 <- window(
    Exp_inflacion_ts,
    start = inicio_comun,
    end = fin_comun
  )
  
  Tasa_nominal_2 <- window(
    Tasa_nominal_ts,
    start = inicio_comun,
    end = fin_comun
  )

  datos_ts <- ts.union(
    Inflación = Inflacion_2,
    Exp_Inf = Exp_inflacion_2,
    Tasa_nom = Tasa_nominal_2
  ) # Serie de tiempo conjunta

  grafica_excel(datos_ts[,1:3],mostrar_leyenda = T, colores = c("red","#2CA02C","blue"), y_break_by = 5,date_breaks = "2 years", grosor_linea = 0.6, titulo = "Grafica 4: Tasa de inflación, expectativa de inflación y tasa de interés",subtitulo = "Por ciento", fuente = "Fuente: elaboración propia con datos del INEGI y Banxico")

  # Tasa de interés real ex-post
  r_post <- Tasa_nominal_2 - Inflacion_2
  
  # Tasa de interés real ex-ante
  r_ante <- Tasa_nominal_2 - Exp_inflacion_2

  datos_ts <- ts.union(
    Inflación = Inflacion_2,
    Exp_Inf = Exp_inflacion_2,
    Tasa_nom = Tasa_nominal_2,
    r_post,
    r_ante  
  ) # Serie de tiempo conjunta

  grafica_excel(datos_ts[,3:5],mostrar_leyenda = T, colores = c("red","#2CA02C","blue"), y_break_by = 5,date_breaks = "2 years", grosor_linea = 0.6, titulo = "Grafica 5: Tasa interés nominal y real ex-post y ex-ante",subtitulo = "Por ciento", fuente = "Fuente: elaboración propia con datos del INEGI y Banxico")

# e) Modelos lineales de inversión
  
  # Usamos el EMBIG como indicador de la salud de la situacion financiera de Mexico y el indice de confianza del consumidor
  
  embig_raw <- read_excel("EMBI Mexico.xlsx", sheet = "Mensual")  # EMBIG México de JP Morgan
  conf_raw <- Confianza_consumidor <- read_excel("Confianza consumidor.xlsx", skip = 17) # Indice de confianza del consumidor
  
  # Generamos las series trimestrales
  
  #EMBIG
  fechas_embig <- embig_raw[,1] %>%
    pull() %>%
    as.Date(origin = "1899-12-30")
  
  embig <- embig_raw[,2] %>%
    pull() %>%
    as.numeric()
  embig_m <- zoo(
    embig,
    order.by = as.yearmon(fechas_embig)
  )
  embig_q <- aggregate(
    embig_m,
    as.yearqtr,
    mean
  )
  
  fechas_q_embig <- format(index(embig_q), "%YQ%q")
  fechas_q_embig <- gsub("Q", "T", fechas_q_embig)
  
  año_inicio_embig <- as.numeric(substr(fechas_q_embig[1],1,4))
  trim_inicio_embig <- as.numeric(substr(fechas_q_embig[1],6,6))
  
  EMBIG_ts <- ts(
    as.numeric(embig_q),
    start = c(año_inicio_embig, trim_inicio_embig),
    frequency = 4
  )
  
  # Indice de confianza del consumidor 
  fechas_conf <- conf_raw[,1] %>%
    pull() %>%
    as.Date(origin = "1899-12-30")
  
  confianza <- conf_raw[,2] %>%
    pull() %>%
    as.numeric()
  conf_m <- zoo(
    confianza,
    order.by = as.yearmon(fechas_conf)
  )
  conf_q <- aggregate(
    conf_m,
    as.yearqtr,
    mean
  )
  
  fechas_q_conf <- format(index(conf_q), "%YQ%q")
  fechas_q_conf <- gsub("Q", "T", fechas_q_conf)
  
  año_inicio_conf <- as.numeric(substr(fechas_q_conf[1],1,4))
  trim_inicio_conf <- as.numeric(substr(fechas_q_conf[1],6,6))
  
  Confianza_ts <- ts(
    as.numeric(conf_q),
    start = c(año_inicio_conf, trim_inicio_conf),
    frequency = 4
  )
  
  # El indice de confianza al consumidor inicia en 2001. Cortamos todas las series a 2001
  
  inicio_comun2 <- c(2001,2)
  fin_comun2 <- c(2025,4)
  
  Inversion_2 <- window(
    INV_ts,
    start = inicio_comun2,
    end = fin_comun2
  )
  
  EMBIG_2 <- window(
    EMBIG_ts,
    start = inicio_comun2,
    end = fin_comun2
  )
  
  Confianza_2 <- window(
    Confianza_ts,
    start = inicio_comun2,
    end = fin_comun2
  )
  
  r_post2 <- window(
    r_post,
    start = inicio_comun2,
    end = fin_comun2
  )
  
  r_ante2 <- window(
    r_ante,
    start = inicio_comun2,
    end = fin_comun2
  )
  
  
  datos2_ts <- ts.union(
    ex_post = r_post2,
    ex_ante = r_ante2,
    Inversión = Inversion_2,
    EMBIG = EMBIG_2,
    Confianza = Confianza_2
  ) # Serie de tiempo conjunta
  
  # Generamos las primeras diferencias de las series
  
  dINV <- 100 * diff(log(Inversion_2))
  d_rpost <- diff(r_post2)
  d_rante <- diff(r_ante2)
  d_EMBIG <- diff(EMBIG_2)
  d_CONF <- 100 * diff(log(Confianza_2))

  reg_ts <- ts.union(
    dINV = dINV,
    d_rpost = d_rpost,
    d_rante = d_rante,
    d_EMBIG = d_EMBIG,
    d_CONF = d_CONF
  ) # base para estimar los modelos 
  
  ## Modelos 
  
  # -----------------------------------------
  # Modelo 1:
  # AR simple
  # -----------------------------------------
  
  m1 <- dynlm(
    dINV ~ L(dINV,1)-1,
    data = reg_ts
  )
  
  # -----------------------------------------
  # Modelo 2:
  # tasa ex-post
  # -----------------------------------------
  
  m2 <- dynlm(
    dINV ~ L(dINV,1) +
      d_rpost-1,
    data = reg_ts
  )
  
  # -----------------------------------------
  # Modelo 3:
  # tasa ex-ante
  # -----------------------------------------
  
  m3 <- dynlm(
    dINV ~ L(dINV,1) +
      d_rante-1,
    data = reg_ts
  )
  
  # -----------------------------------------
  # Modelo 4:
  # EMBIG
  # -----------------------------------------
  
  m4 <- dynlm(
    dINV ~ L(dINV,1) +
      d_EMBIG-1,
    data = reg_ts
  )
  
  # -----------------------------------------
  # Modelo 5:
  # confianza
  # -----------------------------------------
  
  m5 <- dynlm(
    dINV ~ L(dINV,1) +
      d_CONF-1,
    data = reg_ts
  )
  
  # -----------------------------------------
  # Modelo 6:
  # financiero
  # -----------------------------------------
  
  m6 <- dynlm(
    dINV ~ L(dINV,1) +
      d_rpost +
      d_EMBIG-1,
    data = reg_ts
  )
  
  # -----------------------------------------
  # Modelo 7:
  # expectativas
  # -----------------------------------------
  
  m7 <- dynlm(
    dINV ~ L(dINV,1) +
      d_rante +
      d_CONF-1,
    data = reg_ts
  )
  
  # -----------------------------------------
  # Modelo 8:
  # completo
  # -----------------------------------------
  
  m8 <- dynlm(
    dINV ~ L(dINV,1) +
      L(dINV,2) +
      d_rpost +
      d_rante +
      d_EMBIG +
      d_CONF-1,
    data = reg_ts
  )

  # Resultados modelos 
  
  stargazer(
    m1, m2, m3, m4,
    m5, m6, m7, m8,
    type = "text",
    title = "Modelos dinámicos para la inversión",
    dep.var.labels = "Δ% Inversión",
    digits = 3,
    column.labels = c(
      "AR",
      "Ex-post",
      "Ex-ante",
      "EMBIG",
      "Confianza",
      "Financiero",
      "Expectativas",
      "Completo"
    ),
    omit.stat = c("f","ser")
  )



  
  










