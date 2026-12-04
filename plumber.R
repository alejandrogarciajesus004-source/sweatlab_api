# ==============================================================================
# API REST EN R (PLUMBER) PARA PRE-CALIBRACIÓN Y SESIONES DE LACTATO EN SUDOR
# ==============================================================================
# Instalación de dependencias (una sola vez):
# install.packages(c("plumber", "readxl", "dplyr", "stringr", "jsonlite"))
#
# Ejecución en local:
# pr <- plumber::plumb("plumber.R")
# pr$run(host = "0.0.0.0", port = 8000)
# ==============================================================================

library(plumber)
library(readxl)
library(dplyr)
library(stringr)
library(jsonlite)

# ------------------------------------------------------------------------------
# 1. FUNCIONES INTERNAS DE PROCESAMIENTO (MISMAS FÓRMULAS QUE APP SHINY)
# ------------------------------------------------------------------------------

parse_utc_seguro <- function(x, fecha_base = NULL) {
  if (is.null(x) || length(x) == 0) return(as.POSIXct(character(0), tz = "UTC"))
  if (inherits(x, "POSIXt")) return(as.POSIXct(format(x, "%Y-%m-%d %H:%M:%S"), tz = "UTC"))
  if (inherits(x, "Date"))   return(as.POSIXct(paste0(format(x, "%Y-%m-%d"), " 00:00:00"), tz = "UTC"))
  
  sapply(as.character(x), function(val) {
    val <- trimws(val)
    if (is.na(val) || val == "" || val == "—" || val == "-" || tolower(val) == "na") {
      return(as.POSIXct(NA, origin = "1970-01-01", tz = "UTC"))
    }
    if (grepl("^[0-9]+([.,][0-9]+)?$", val)) {
      num <- as.numeric(gsub(",", ".", val))
      if (!is.na(num) && num > 20000) {
        return(as.POSIXct((num - 25569) * 86400, origin = "1970-01-01", tz = "UTC"))
      }
    }
    if (grepl("^[0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]+)?)?$", val)) {
      f_pref <- if (!is.null(fecha_base) && !is.na(fecha_base)) fecha_base else "1970-01-01"
      val <- paste(f_pref, val)
    }
    formatos <- c(
      "%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y/%m/%d %H:%M:%OS",
      "%d/%m/%Y %H:%M:%OS", "%d/%m/%Y %H:%M", "%d-%m-%Y %H:%M:%OS",
      "%d-%m-%Y %H:%M", "%Y-%m-%dT%H:%M:%OSZ", "%Y-%m-%dT%H:%M:%OS",
      "%Y-%m-%d", "%d/%m/%Y"
    )
    for (fmt in formatos) {
      res <- suppressWarnings(as.POSIXct(val, format = fmt, tz = "UTC"))
      if (!is.na(res)) return(res)
    }
    return(as.POSIXct(NA, origin = "1970-01-01", tz = "UTC"))
  }) %>% as.POSIXct(origin = "1970-01-01", tz = "UTC")
}

leer_precal_tiempo <- function(archivo) {
  hojas <- excel_sheets(archivo)
  hoja_datos <- if ("Datos" %in% hojas) "Datos" else hojas[1]
  df <- suppressMessages(read_excel(archivo, sheet = hoja_datos, col_types = "text"))
  
  if ("elapsed_s_original" %in% names(df) && "current_A" %in% names(df)) {
    return(df %>%
      filter(is.na(row_type) | row_type == "measurement") %>%
      filter(is.na(valid) | valid == "1") %>%
      transmute(
        Time_s     = suppressWarnings(as.numeric(elapsed_s_original)),
        Current_nA = suppressWarnings(as.numeric(current_A)) * 1e9,
        Event      = str_trim(str_replace_all(event_texts, "[\r\n]", "")),
        Event      = ifelse(is.na(Event) | Event == "", NA_character_, Event)
      ) %>%
      filter(!is.na(Time_s), !is.na(Current_nA)))
  }
  
  if ("record_type" %in% names(df) && "elapsed_s" %in% names(df)) {
    return(df %>%
      filter(record_type == "period") %>%
      filter(is.na(valid) | valid == "1") %>%
      transmute(
        Time_s     = suppressWarnings(as.numeric(elapsed_s)),
        Current_nA = suppressWarnings(as.numeric(current_nA)),
        Event      = str_trim(str_replace_all(event_text, "[\r\n]", "")),
        Event      = ifelse(is.na(Event) | Event == "", NA_character_, Event)
      ) %>%
      filter(!is.na(Time_s), !is.na(Current_nA)))
  }
  
  df %>%
    rename(
      Time_s     = `Time (s)`,
      Current_nA = `Current (nA)`,
      Event      = `Temporal event`
    ) %>%
    filter(!is.na(Current_nA), Current_nA != "No data") %>%
    mutate(
      Time_s     = suppressWarnings(as.numeric(Time_s)),
      Current_nA = suppressWarnings(as.numeric(Current_nA)),
      Event      = str_trim(str_replace_all(Event, "[\r\n]", "")),
      Event      = ifelse(Event == "0" | Event == "", NA_character_, Event)
    ) %>%
    filter(!is.na(Time_s), !is.na(Current_nA))
}

extraer_puntos_calibracion <- function(df_tiempo, id_participante,
                                       n_puntos = 5, margen_fin_s = 30, ventana_s = 20) {
  df <- df_tiempo %>% arrange(Time_s)
  idx_eventos <- which(!is.na(df$Event))
  if (length(idx_eventos) == 0) stop("No se encontraron marcas de adición ('Temporal event').")
  
  t_eventos       <- df$Time_s[idx_eventos]
  nombres_eventos <- df$Event[idx_eventos]
  
  lista_puntos_elegidos <- list()
  lista_medias_cal      <- list()
  
  for (i in seq_along(t_eventos)) {
    t0    <- t_eventos[i]
    t_sig <- if (i < length(t_eventos)) t_eventos[i + 1] else max(df$Time_s)
    conc_num <- as.numeric(str_extract(nombres_eventos[i], "[0-9]+(\\.[0-9]+)?"))
    if (is.na(conc_num) || conc_num <= 0) next
    
    t_limite_sup <- t_sig - margen_fin_s
    t_limite_inf <- max(t0 + 10, t_limite_sup - ventana_s)
    tramo_estable <- df %>% filter(Time_s >= t_limite_inf & Time_s <= t_limite_sup)
    
    if (nrow(tramo_estable) < n_puntos) {
      tramo_estable <- df %>% filter(Time_s > t0 & Time_s < t_sig)
    }
    if (nrow(tramo_estable) >= n_puntos) {
      indices <- round(seq(1, nrow(tramo_estable), length.out = n_puntos))
      puntos_5 <- tramo_estable[indices, ]
    } else {
      puntos_5 <- tramo_estable
    }
    
    puntos_5 <- puntos_5 %>% mutate(Participante = id_participante, Escalon = nombres_eventos[i], Lactato_mM = conc_num)
    lista_puntos_elegidos[[i]] <- puntos_5
    lista_medias_cal[[i]] <- tibble(
      Participante = id_participante,
      Escalon      = nombres_eventos[i],
      Lactato_mM   = conc_num,
      Current_nA   = mean(puntos_5$Current_nA, na.rm = TRUE),
      SD_5pts_nA   = sd(puntos_5$Current_nA, na.rm = TRUE),
      N_puntos     = nrow(puntos_5),
      T_inicio_s   = min(puntos_5$Time_s),
      T_fin_s      = max(puntos_5$Time_s)
    )
  }
  
  df_cal <- bind_rows(lista_medias_cal)
  if (nrow(df_cal) < 2) stop("Se necesitan al menos 2 puntos válidos (> 0 mM) para la recta.")
  return(df_cal)
}

calcular_metricas_sensor <- function(df_tiempo, df_cal, id_participante,
                                     ventana_meseta_s = 30, ventana_base_s = 15) {
  modelo <- lm(Current_nA ~ Lactato_mM, data = df_cal)
  b  <- coef(modelo)[1]
  m  <- coef(modelo)[2]
  r2 <- summary(modelo)$r.squared
  
  df <- df_tiempo %>% arrange(Time_s) %>% mutate(Conc_mM = (Current_nA - b) / m)
  idx_eventos     <- which(!is.na(df$Event))
  t_eventos       <- df$Time_s[idx_eventos]
  nombres_eventos <- df$Event[idx_eventos]
  
  resultados <- lapply(seq_along(t_eventos), function(i) {
    t0    <- t_eventos[i]
    t_fin <- if (i < length(t_eventos)) t_eventos[i + 1] else max(df$Time_s)
    
    tramo_base <- df %>% filter(Time_s >= (t0 - ventana_base_s) & Time_s < t0)
    c_ini <- mean(tramo_base$Conc_mM, na.rm = TRUE)
    
    t_inicio_meseta <- max(t0 + 10, t_fin - ventana_meseta_s)
    tramo_meseta <- df %>% filter(Time_s >= t_inicio_meseta & Time_s < t_fin)
    c_fin <- mean(tramo_meseta$Conc_mM, na.rm = TRUE)
    
    delta_c    <- c_fin - c_ini
    c_objetivo <- c_ini + 0.95 * delta_c
    tramo_escalon <- df %>% filter(Time_s >= t0 & Time_s < t_fin)
    
    idx_cruce <- if (delta_c >= 0) which(tramo_escalon$Conc_mM >= c_objetivo)[1] else which(tramo_escalon$Conc_mM <= c_objetivo)[1]
    
    if (!is.na(idx_cruce) && idx_cruce > 1) {
      t1 <- tramo_escalon$Time_s[idx_cruce - 1]; t2 <- tramo_escalon$Time_s[idx_cruce]
      c1 <- tramo_escalon$Conc_mM[idx_cruce - 1]; c2 <- tramo_escalon$Conc_mM[idx_cruce]
      t95 <- (t1 + (c_objetivo - c1) / (c2 - c1) * (t2 - t1)) - t0
    } else if (!is.na(idx_cruce)) {
      t95 <- tramo_escalon$Time_s[idx_cruce] - t0
    } else {
      t95 <- NA_real_
    }
    
    if (nrow(tramo_meseta) >= 3) {
      fit_meseta   <- lm(Conc_mM ~ Time_s, data = tramo_meseta)
      residuos     <- resid(fit_meseta)
      ruido_rms_mM <- sd(residuos)
      ruido_pp_mM  <- max(residuos) - min(residuos)
      drift_mM_s   <- coef(fit_meseta)[2]
    } else {
      ruido_rms_mM <- NA_real_; ruido_pp_mM <- NA_real_; drift_mM_s <- NA_real_
    }
    
    tibble(
      Participante = id_participante, Escalon = nombres_eventos[i], Time_s = t0,
      t95_s = round(t95, 1), Ruido_RMS_mM = round(ruido_rms_mM, 4),
      Ruido_PP_mM = round(ruido_pp_mM, 4), Drift_mM_s = round(drift_mM_s, 5),
      Abs_Drift_mM_s = abs(drift_mM_s)
    )
  })
  
  tabla_escalones <- bind_rows(resultados)
  resumen <- tibble(
    Participante       = id_participante,
    Sensibilidad_nA_mM = round(m, 4),
    Intercepto_nA      = round(b, 4),
    R2_Calibracion     = round(r2, 4),
    t95_medio_s        = round(mean(tabla_escalones$t95_s, na.rm = TRUE), 1),
    Ruido_RMS_medio_mM = round(mean(tabla_escalones$Ruido_RMS_mM, na.rm = TRUE), 3),
    Ruido_PP_medio_mM  = round(mean(tabla_escalones$Ruido_PP_mM, na.rm = TRUE), 3),
    Max_Drift_mM_s     = round(max(tabla_escalones$Abs_Drift_mM_s, na.rm = TRUE), 5)
  )
  
  return(list(por_escalon = tabla_escalones, resumen = resumen))
}

leer_sensor_ejercicio <- function(ruta_archivo, nombre_original) {
  ext <- tolower(tools::file_ext(nombre_original))
  
  if (ext %in% c("xlsx", "xls")) {
    hojas <- excel_sheets(ruta_archivo)
    hoja_uso <- if ("Datos" %in% hojas) "Datos" else hojas[1]
    df_raw <- suppressMessages(readxl::read_excel(ruta_archivo, sheet = hoja_uso, col_types = "text"))
    
    if ("elapsed_s_original" %in% names(df_raw) && "current_A" %in% names(df_raw)) {
      df_v <- df_raw %>%
        filter(is.na(row_type) | row_type == "measurement") %>%
        filter(is.na(valid) | valid == "1")
      t_num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_v$elapsed_s_original))))
      c_a   <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_v$current_A))))
      ok <- !is.na(t_num) & !is.na(c_a)
      return(data.frame(tiempo = t_num[ok], corriente_nA = c_a[ok] * 1e9, corriente_A = c_a[ok]))
    }
    
    if ("record_type" %in% names(df_raw) && "elapsed_s" %in% names(df_raw)) {
      df_v <- df_raw %>% filter(record_type == "period" & (is.na(valid) | suppressWarnings(as.numeric(valid)) == 1))
      t_num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_v$elapsed_s))))
      c_na  <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_v$current_nA))))
      ok <- !is.na(t_num) & !is.na(c_na)
      return(data.frame(tiempo = t_num[ok], corriente_nA = c_na[ok], corriente_A = c_na[ok] * 1e-9))
    }
    
    col_t  <- names(df_raw)[grep("^time|^tiempo|^elapsed", tolower(names(df_raw)))[1]]
    col_na <- names(df_raw)[grep("current.*\\(na\\)|corriente.*\\(na\\)|current_na", tolower(names(df_raw)))[1]]
    col_a  <- names(df_raw)[grep("current.*\\(a\\)|corriente.*\\(a\\)|current_a", tolower(names(df_raw)))[1]]
    
    if (!is.na(col_t) && (!is.na(col_na) || !is.na(col_a))) {
      t_num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_raw[[col_t]]))))
      if (!is.na(col_na)) {
        c_na <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_raw[[col_na]]))))
        ok <- !is.na(t_num) & !is.na(c_na)
        return(data.frame(tiempo = t_num[ok], corriente_nA = c_na[ok], corriente_A = c_na[ok] * 1e-9))
      } else {
        c_a <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_raw[[col_a]]))))
        ok <- !is.na(t_num) & !is.na(c_a)
        return(data.frame(tiempo = t_num[ok], corriente_nA = c_a[ok] * 1e9, corriente_A = c_a[ok]))
      }
    }
    
    df_raw <- suppressMessages(readxl::read_excel(ruta_archivo, sheet = hoja_uso, col_names = FALSE, col_types = "text"))
  } else {
    df_raw <- tryCatch({
      d <- read.csv(ruta_archivo, header = FALSE, stringsAsFactors = FALSE)
      if (ncol(d) == 1) stop("sep")
      d
    }, error = function(e) read.csv2(ruta_archivo, header = FALSE, stringsAsFactors = FALSE))
  }
  
  t_num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_raw[[1]]))))
  c_raw <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_raw[[2]]))))
  valid_idx <- !is.na(t_num) & !is.na(c_raw)
  t_num <- t_num[valid_idx]; c_raw <- c_raw[valid_idx]
  
  if (median(abs(c_raw), na.rm = TRUE) < 1e-3) {
    c_a <- c_raw; c_na <- c_raw * 1e9
  } else {
    c_na <- c_raw; c_a <- c_raw * 1e-9
  }
  data.frame(tiempo = t_num, corriente_nA = c_na, corriente_A = c_a)
}

cargar_datos_cronos <- function(archivo_real, sensor_num = 1) {
  hojas <- tryCatch(readxl::excel_sheets(archivo_real), error = function(e) NULL)
  if (is.null(hojas)) return(NULL)
  
  res <- list(df_blood = NULL, df_events = NULL, df_hr = NULL, df_cpet = NULL, carga_label = "Speed (km/h)")
  fecha_sesion <- NULL
  
  df_reg <- NULL
  hoja_reg <- hojas[grep("^registro", tolower(hojas))[1]]
  if (!is.na(hoja_reg)) {
    df_reg_raw <- tryCatch(suppressMessages(readxl::read_excel(archivo_real, sheet = hoja_reg, skip = 7)), error = function(e) NULL)
    if (!is.null(df_reg_raw) && nrow(df_reg_raw) > 0) {
      df_reg <- df_reg_raw
      col_f_reg <- names(df_reg)[grep("^fecha$", tolower(names(df_reg)))[1]]
      if (!is.na(col_f_reg)) {
        f_tmp <- parse_utc_seguro(na.omit(df_reg[[col_f_reg]])[1])
        if (!is.na(f_tmp)) fecha_sesion <- format(f_tmp, "%Y-%m-%d")
      }
    }
  }
  
  t_ref_utc <- as.POSIXct(NA, origin = "1970-01-01", tz = "UTC")
  if ("Sweat Lactate" %in% hojas) {
    df_sl <- tryCatch(suppressMessages(readxl::read_excel(archivo_real, sheet = "Sweat Lactate")), error = function(e) NULL)
    if (!is.null(df_sl)) {
      col_meta <- names(df_sl)[grep("sweat lactate sensors", tolower(names(df_sl)))[1]]
      if (!is.na(col_meta)) {
        fila_start <- grep("measurement start", tolower(as.character(df_sl[[col_meta]])))[1]
        col_sens   <- names(df_sl)[grep(paste0("sensor ", sensor_num, "|ucam sens"), tolower(names(df_sl)))]
        if (!is.na(fila_start) && length(col_sens) > 0) {
          for (cs in col_sens) {
            t_try <- parse_utc_seguro(df_sl[[cs]][fila_start], fecha_base = fecha_sesion)[1]
            if (!is.na(t_try)) { t_ref_utc <- t_try; break }
          }
        }
      }
      if (is.na(t_ref_utc)) {
        cols_t_sl <- names(df_sl)[grep("^time ", tolower(names(df_sl)))]
        for (ct in cols_t_sl) {
          vals_t <- parse_utc_seguro(df_sl[[ct]], fecha_base = fecha_sesion)
          vals_t <- vals_t[!is.na(vals_t)]
          if (length(vals_t) > 0) { t_ref_utc <- vals_t[1] - 200; break }
        }
      }
    }
  }
  
  if (is.na(t_ref_utc) && !is.null(df_reg)) {
    col_utc_reg <- names(df_reg)[grep("hora utc", tolower(names(df_reg)))[1]]
    if (!is.na(col_utc_reg)) {
      vals_reg <- parse_utc_seguro(df_reg[[col_utc_reg]], fecha_base = fecha_sesion)
      vals_reg <- vals_reg[!is.na(vals_reg)]
      if (length(vals_reg) > 0) t_ref_utc <- vals_reg[1]
    }
  }
  if (is.na(t_ref_utc)) return(NULL)
  if (is.null(fecha_sesion) || is.na(fecha_sesion)) fecha_sesion <- format(t_ref_utc, "%Y-%m-%d")
  
  if ("Blood Lactate" %in% hojas) {
    df_bl <- tryCatch(suppressMessages(readxl::read_excel(archivo_real, sheet = "Blood Lactate")), error = function(e) NULL)
    if (!is.null(df_bl) && nrow(df_bl) > 0) {
      col_time <- names(df_bl)[grep("time|hora", tolower(names(df_bl)))[1]]
      col_lac  <- names(df_bl)[grep("lactate|lactato", tolower(names(df_bl)))[1]]
      if (!is.na(col_time) && !is.na(col_lac)) {
        t_bl_utc <- parse_utc_seguro(df_bl[[col_time]], fecha_base = fecha_sesion)
        t_bl     <- as.numeric(difftime(t_bl_utc, t_ref_utc, units = "secs"))
        l_bl     <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_bl[[col_lac]]))))
        res$df_blood <- data.frame(tiempo = t_bl, Lactato = l_bl) %>% filter(!is.na(tiempo) & !is.na(Lactato))
      }
    }
  }
  
  if ("Heart Rate" %in% hojas) {
    df_hr_raw <- tryCatch(suppressMessages(readxl::read_excel(archivo_real, sheet = "Heart Rate")), error = function(e) NULL)
    if (!is.null(df_hr_raw) && nrow(df_hr_raw) > 0) {
      col_time <- names(df_hr_raw)[grep("time|hora", tolower(names(df_hr_raw)))[1]]
      col_hr   <- names(df_hr_raw)[grep("heart rate|hr|fc", tolower(names(df_hr_raw)))[1]]
      if (!is.na(col_time) && !is.na(col_hr)) {
        t_hr_utc <- parse_utc_seguro(df_hr_raw[[col_time]], fecha_base = fecha_sesion)
        t_hr     <- as.numeric(difftime(t_hr_utc, t_ref_utc, units = "secs"))
        v_hr     <- suppressWarnings(as.numeric(gsub(",", ".", as.character(df_hr_raw[[col_hr]]))))
        res$df_hr <- data.frame(tiempo = t_hr, HR = v_hr) %>% filter(!is.na(tiempo) & !is.na(HR) & HR > 30)
      }
    }
  }
  
  df_charge_raw <- NULL
  if ("Charge" %in% hojas) {
    df_charge_raw <- tryCatch(suppressMessages(readxl::read_excel(archivo_real, sheet = "Charge")), error = function(e) NULL)
    if (!is.null(df_charge_raw) && nrow(df_charge_raw) > 0) {
      col_time <- names(df_charge_raw)[grep("time|hora", tolower(names(df_charge_raw)))[1]]
      col_vel  <- names(df_charge_raw)[grep("velocity|velocidad", tolower(names(df_charge_raw)))[1]]
      col_pow  <- names(df_charge_raw)[grep("power|potencia", tolower(names(df_charge_raw)))[1]]
      if (!is.na(col_time)) {
        t_ch_utc <- parse_utc_seguro(df_charge_raw[[col_time]], fecha_base = fecha_sesion)
        t_ch     <- as.numeric(difftime(t_ch_utc, t_ref_utc, units = "secs"))
        v_vel    <- if (!is.na(col_vel)) suppressWarnings(as.numeric(gsub(",", ".", as.character(df_charge_raw[[col_vel]])))) else NA
        v_pow    <- if (!is.na(col_pow)) suppressWarnings(as.numeric(gsub(",", ".", as.character(df_charge_raw[[col_pow]])))) else NA
        if (any(!is.na(v_vel) & v_vel > 0)) {
          carga_vals <- v_vel; res$carga_label <- "Speed (km/h)"
        } else if (any(!is.na(v_pow) & v_pow > 0)) {
          carga_vals <- v_pow; res$carga_label <- "Power (W)"
        } else {
          carga_vals <- rep(NA_real_, length(t_ch))
        }
        if (any(!is.na(carga_vals))) {
          res$df_cpet <- data.frame(tiempo = t_ch, velocidad = carga_vals) %>% filter(!is.na(tiempo) & !is.na(velocidad))
        }
      }
    }
  }
  
  eventos_t <- numeric(0); eventos_l <- character(0)
  if (!is.null(df_charge_raw) && "Stage" %in% names(df_charge_raw) && "Time (UTC)" %in% names(df_charge_raw)) {
    t_ch_all <- parse_utc_seguro(df_charge_raw[["Time (UTC)"]], fecha_base = fecha_sesion)
    st_all   <- tolower(trimws(as.character(df_charge_raw[["Stage"]])))
    valid_st <- !is.na(t_ch_all) & !is.na(st_all) & st_all != ""
    t_ch_all <- t_ch_all[valid_st]; st_all <- st_all[valid_st]
    
    idx_wu <- grep("calentamiento|^wu", st_all)[1]
    idx_s1 <- grep("escalón 1|escalon 1|^s01", st_all)[1]
    idx_cd <- grep("vuelta a la calma|^cd", st_all)
    
    if (!is.na(idx_wu)) { eventos_t <- c(eventos_t, as.numeric(difftime(t_ch_all[idx_wu], t_ref_utc, units = "secs"))); eventos_l <- c(eventos_l, "Warm-up") }
    if (!is.na(idx_s1)) { eventos_t <- c(eventos_t, as.numeric(difftime(t_ch_all[idx_s1], t_ref_utc, units = "secs"))); eventos_l <- c(eventos_l, "Start") }
    if (length(idx_cd) > 0) {
      eventos_t <- c(eventos_t, as.numeric(difftime(t_ch_all[idx_cd[1]], t_ref_utc, units = "secs"))); eventos_l <- c(eventos_l, "Cool down")
      t_end_cand <- t_ch_all[tail(idx_cd, 1)]
      eventos_t <- c(eventos_t, as.numeric(difftime(t_end_cand, t_ref_utc, units = "secs"))); eventos_l <- c(eventos_l, "End")
    }
  }
  
  if (length(eventos_t) > 0) res$df_events <- data.frame(tiempo = eventos_t, label = eventos_l, stringsAsFactors = FALSE)
  return(res)
}

# ------------------------------------------------------------------------------
# 2. CONFIGURACIÓN CORS Y ENDPOINTS DE LA API REST
# ------------------------------------------------------------------------------

#* @apiTitle SweatLab API - Procesamiento de Sensores de Lactato en Sudor
#* @apiDescription API REST para calcular rectas de pre-calibración y procesar sesiones fisiológicas devolviendo datos estructurados en JSON.

#* Habilitar CORS para permitir peticiones desde aplicaciones web externas (PHP, JS, etc.)
#* @filter cors
function(req, res) {
  res$setHeader("Access-Control-Allow-Origin", "*")
  res$setHeader("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
  res$setHeader("Access-Control-Allow-Headers", "Content-Type, Authorization")
  if (req$REQUEST_METHOD == "OPTIONS") {
    res$status <- 200
    return(list())
  }
  plumber::forward()
}

#* Comprobar estado del servidor API
#* @get /health
#* @serializer unboxedJSON
function() {
  list(
    status = "ok",
    service = "SweatLab R Plumber API",
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  )
}

#* Calcular recta de pre-calibración y métricas de calidad del sensor
#* @post /calibrar
#* @param archivo:file Archivo Excel PreCal_<ID>.xlsx
#* @param participante:str Identificador del participante (ej. COE034)
#* @param n_puntos:int Número de puntos estabilizados por escalón (por defecto 5)
#* @param margen_salto:int Segundos previos al salto (por defecto 30)
#* @param ventana_est:int Ancho de ventana estable en segundos (por defecto 20)
#* @param t_min:dbl Recorte inicial en segundos (por defecto 0)
#* @param t_max:dbl Recorte final en segundos (opcional)
#* @serializer unboxedJSON
function(req, res, archivo, participante = "SENSOR_1",
         n_puntos = 5, margen_salto = 30, ventana_est = 20,
         t_min = 0, t_max = Inf) {
  tryCatch({
    if (missing(archivo) || is.null(archivo)) {
      res$status <- 400
      return(list(error = "Debes enviar el archivo Excel en el campo 'archivo' (multipart/form-data)."))
    }
    
    ruta_tmp <- archivo[[1]]$datapath
    if (is.null(ruta_tmp)) ruta_tmp <- archivo$datapath
    
    df_t <- leer_precal_tiempo(ruta_tmp)
    t_min_n <- as.numeric(t_min)
    t_max_n <- if (is.null(t_max) || t_max == "" || is.na(suppressWarnings(as.numeric(t_max)))) Inf else as.numeric(t_max)
    
    df_t <- df_t %>% filter(Time_s >= t_min_n & Time_s <= t_max_n)
    
    df_cal <- extraer_puntos_calibracion(
      df_t,
      id_participante = participante,
      n_puntos        = as.integer(n_puntos),
      margen_fin_s    = as.numeric(margen_salto),
      ventana_s       = as.numeric(ventana_est)
    )
    
    metricas <- calcular_metricas_sensor(df_t, df_cal, id_participante = participante)
    
    list(
      status          = "ok",
      participante    = participante,
      resumen         = metricas$resumen[1, ],
      detalle_escalon = metricas$por_escalon,
      puntos_curva    = df_cal
    )
  }, error = function(e) {
    res$status <- 500
    list(status = "error", message = e$message)
  })
}

#* Procesar sesión de ejercicio (sensor + archivo Cronos opcional) y devolver series y métricas fisiológicas
#* @post /procesar-sesion
#* @param sensor_file:file Archivo bruto del sensor (.xlsx o .csv)
#* @param cronos_file:file Archivo Cronos normalizado (.xlsx) [Opcional]
#* @param pendiente:dbl Pendiente m de calibración (nA/mM)
#* @param intercepto:dbl Intercepto b de calibración (nA)
#* @param t_min:dbl Filtro inicial de tiempo en segundos (por defecto 200)
#* @param lag_s:dbl Corrección de retardo sudor vs sangre en segundos (por defecto 0)
#* @param sensor_num:int Índice del sensor en Cronos (1 o 2, por defecto 1)
#* @serializer unboxedJSON
function(req, res, sensor_file, cronos_file = NULL,
         pendiente, intercepto, t_min = 200, lag_s = 0, sensor_num = 1) {
  tryCatch({
    if (missing(sensor_file) || is.null(sensor_file)) {
      res$status <- 400
      return(list(error = "Debes enviar el archivo del sensor en el campo 'sensor_file'."))
    }
    
    m <- as.numeric(pendiente)
    b <- as.numeric(intercepto)
    if (is.na(m) || m == 0 || is.na(b)) {
      res$status <- 400
      return(list(error = "Los parámetros 'pendiente' (distinta de 0) e 'intercepto' son obligatorios."))
    }
    
    ruta_s <- if (!is.null(sensor_file[[1]]$datapath)) sensor_file[[1]]$datapath else sensor_file$datapath
    nom_s  <- if (!is.null(sensor_file[[1]]$name)) sensor_file[[1]]$name else sensor_file$name
    
    df_s <- leer_sensor_ejercicio(ruta_s, nom_s) %>%
      filter(!is.na(tiempo), tiempo >= as.numeric(t_min)) %>%
      distinct(tiempo, .keep_all = TRUE) %>%
      mutate(lactato_mM = round((corriente_nA - b) / m, 4)) %>%
      select(tiempo_s = tiempo, corriente_nA, corriente_A, lactato_mM)
    
    cr <- NULL
    if (!is.null(cronos_file)) {
      ruta_c <- if (!is.null(cronos_file[[1]]$datapath)) cronos_file[[1]]$datapath else cronos_file$datapath
      if (!is.null(ruta_c) && file.exists(ruta_c)) {
        cr <- cargar_datos_cronos(ruta_c, sensor_num = as.integer(sensor_num))
      }
    }
    
    # Comparativa Sangre vs Sudor y cálculo de lag óptimo
    comp_sangre <- list()
    lag_optimo  <- NA_real_
    if (!is.null(cr) && !is.null(cr$df_blood) && nrow(cr$df_blood) > 0) {
      df_b <- cr$df_blood
      sudor_interp <- approx(x = df_s$tiempo_s - as.numeric(lag_s), y = df_s$lactato_mM, xout = df_b$tiempo, rule = 2)$y
      comp_sangre <- df_b %>%
        mutate(
          tiempo_s           = round(tiempo, 0),
          sangre_mM          = round(Lactato, 2),
          sudor_mM           = round(sudor_interp, 2),
          ratio_sudor_sangre = round(sudor_mM / pmax(sangre_mM, 0.1), 2),
          diferencia_mM      = round(sudor_mM - sangre_mM, 2)
        ) %>%
        select(tiempo_s, sangre_mM, sudor_mM, ratio_sudor_sangre, diferencia_mM)
      
      if (nrow(df_b) >= 4) {
        lags_test <- seq(-120, 480, by = 15)
        cors <- sapply(lags_test, function(lg) {
          s_int <- approx(x = df_s$tiempo_s - lg, y = df_s$lactato_mM, xout = df_b$tiempo, rule = 2)$y
          suppressWarnings(cor(df_b$Lactato, s_int, use = "complete.obs"))
        })
        if (any(!is.na(cors))) lag_optimo <- lags_test[which.max(cors)]
      }
    }
    
    # Resumen fisiológico por fases
    metricas_fases <- list()
    tasa_aclaramiento <- NA_real_
    if (!is.null(cr) && !is.null(cr$df_events) && nrow(cr$df_events) >= 2) {
      evs <- cr$df_events %>% arrange(tiempo)
      fases_list <- list()
      for (i in seq_len(nrow(evs) - 1)) {
        t_ini <- evs$tiempo[i]; t_fin <- evs$tiempo[i + 1]
        sub_s <- df_s %>% filter(tiempo_s >= t_ini & tiempo_s <= t_fin)
        if (nrow(sub_s) > 2) {
          pend_min <- coef(lm(lactato_mM ~ I(tiempo_s / 60), data = sub_s))[2]
          hr_med <- if (!is.null(cr$df_hr)) {
            sub_hr <- cr$df_hr %>% filter(tiempo >= t_ini & tiempo <= t_fin)
            if (nrow(sub_hr) > 0) round(mean(sub_hr$HR, na.rm = TRUE), 0) else NA
          } else NA
          fases_list[[i]] <- tibble(
            fase             = paste(evs$label[i], "->", evs$label[i + 1]),
            duracion_s       = round(t_fin - t_ini, 0),
            lactato_medio_mM = round(mean(sub_s$lactato_mM, na.rm = TRUE), 2),
            lactato_max_mM   = round(max(sub_s$lactato_mM, na.rm = TRUE), 2),
            tasa_mM_min      = round(pend_min, 3),
            fc_media_bpm     = hr_med
          )
          if (grepl("cool down", tolower(evs$label[i]))) tasa_aclaramiento <- round(pend_min, 3)
        }
      }
      metricas_fases <- bind_rows(fases_list)
    }
    
    list(
      status = "ok",
      resumen_global = list(
        pico_lactato_sudor_mM   = round(max(df_s$lactato_mM, na.rm = TRUE), 2),
        n_puntos_sensor         = nrow(df_s),
        lag_optimo_s            = lag_optimo,
        tasa_aclaramiento_mM_min= tasa_aclaramiento
      ),
      metricas_por_fase        = metricas_fases,
      comparativa_sangre_sudor = comp_sangre,
      eventos                  = if (!is.null(cr$df_events)) cr$df_events else list(),
      heart_rate               = if (!is.null(cr$df_hr)) cr$df_hr else list(),
      carga                    = if (!is.null(cr$df_cpet)) cr$df_cpet else list(),
      serie_sensor             = df_s
    )
  }, error = function(e) {
    res$status <- 500
    list(status = "error", message = e$message)
  })
}
