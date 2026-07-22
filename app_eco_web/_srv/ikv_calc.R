# KZ AQI intervals (Таблица 5, система KZAQI). Concentrations are in mg/m3.
# Top category is open-ended "301+" (no 500 upper bound): i_high = NA and
# c_high = Inf mean any concentration in that band reports the index 301 ("Опасно").
# PM2.5 concentration breakpoints updated per РМ2,5.docx (2026-06).
ikv_bp <- list(
  SO2 = data.frame(
    i_low = c(0, 51, 101, 151, 201, 301),
    i_high = c(50, 100, 150, 200, 300, NA),
    c_low = c(0.0000, 0.2400, 0.5067, 1.2400, 2.0333, 4.0333),
    c_high = c(0.2399, 0.5066, 1.2399, 2.0332, 4.0332, Inf)
  ),
  PM2.5 = data.frame(
    i_low = c(0, 51, 101, 151, 201, 301),
    i_high = c(50, 100, 150, 200, 300, NA),
    c_low = c(0.0000, 0.0090, 0.0351, 0.0549, 0.1241, 0.2230),
    c_high = c(0.0089, 0.0350, 0.0548, 0.1240, 0.2229, Inf)
  ),
  PM10 = data.frame(
    i_low = c(0, 51, 101, 151, 201, 301),
    i_high = c(50, 100, 150, 200, 300, NA),
    c_low = c(0.0000, 0.0214, 0.0604, 0.0994, 0.1383, 0.1656),
    c_high = c(0.0213, 0.0603, 0.0993, 0.1382, 0.1655, Inf)
  ),
  NO2 = data.frame(
    i_low = c(0, 51, 101, 151, 201, 301),
    i_high = c(50, 100, 150, 200, 300, NA),
    c_low = c(0.0000, 0.1080, 0.2020, 0.7220, 1.3000, 2.5000),
    c_high = c(0.1079, 0.2019, 0.7219, 1.2999, 2.4999, Inf)
  ),
  CO = data.frame(
    i_low = c(0, 51, 101, 151, 201, 301),
    i_high = c(50, 100, 150, 200, 300, NA),
    c_low = c(0.0000, 2.5000, 5.2778, 6.9444, 8.6111, 16.9444),
    c_high = c(2.4999, 5.2777, 6.9443, 8.6110, 16.9443, Inf)
  ),
  O3 = data.frame(
    i_low = c(0, 51, 101, 151, 201, 301),
    i_high = c(50, 100, 150, 200, 300, NA),
    c_low = c(0.0000, 0.1257, 0.1623, 0.1829, 0.2423, 0.4572),
    c_high = c(0.1256, 0.1622, 0.1828, 0.2422, 0.4571, Inf)
  )
)

component_map <- c(
  "4"="NO2","7"="CO","8"="SO2","9"="O3","10"="H2S",
  "33"="SO2","39"="PM10","40"="PM2.5","43"="HCOH"
)

calc_ikv_one <- function(pollutant, conc) {
  if (is.null(conc) || length(conc) == 0 || is.na(conc)) return(NA_real_)
  bp <- ikv_bp[[pollutant]]
  if (is.null(bp)) return(NA_real_)
  conc <- as.numeric(conc)
  if (!is.finite(conc)) return(NA_real_)
  if (conc <= 0) return(0)

  idx <- max(which(conc >= bp$c_low), na.rm = TRUE)
  if (!is.finite(idx) || idx < 1) idx <- 1
  if (idx > nrow(bp)) idx <- nrow(bp)

  # Open-ended top category ("301+"): no upper bound to interpolate to, so any
  # concentration in this band reports its lower index (301 -> "Опасно").
  if (!is.finite(bp$c_high[idx]) || is.na(bp$i_high[idx])) {
    return(bp$i_low[idx])
  }

  round(
    ((bp$i_high[idx] - bp$i_low[idx]) / (bp$c_high[idx] - bp$c_low[idx])) *
      (conc - bp$c_low[idx]) + bp$i_low[idx],
    0
  )
}

ikv_label <- function(v) {
  if (is.null(v) || length(v) == 0 || is.na(v)) return(NA_character_)
  if (v <= 50)  return("Хорошо")
  if (v <= 100) return("Умеренно")
  if (v <= 150) return("Вредно (чувств.)")
  if (v <= 200) return("Вредно")
  if (v <= 300) return("Очень вредно")
  "Опасно"
}

ikv_color <- function(v) {
  if (is.null(v) || length(v) == 0 || is.na(v)) return("#aaaaaa")
  if (v <= 50)  return("#00e400")
  if (v <= 100) return("#ffff00")
  if (v <= 150) return("#ff7e00")
  if (v <= 200) return("#ff0000")
  if (v <= 300) return("#8f3f97")
  "#7e0023"
}

calc_row_ikv <- function(row_vals) {
  polls <- c("NO2","CO","SO2","O3","PM10","PM2.5")
  ikvs  <- setNames(rep(NA_real_, length(polls)), polls)
  for (p in polls) {
    v <- row_vals[[p]]
    if (!is.null(v) && length(v) > 0 && !is.na(v))
      ikvs[p] <- calc_ikv_one(p, as.numeric(v))
  }
  total <- if (all(is.na(ikvs))) NA_real_ else max(ikvs, na.rm=TRUE)
  dom   <- if (all(is.na(ikvs))) NA_character_ else names(which.max(ikvs))
  list(total=round(total,0), by_poll=ikvs, label=ikv_label(total), color=ikv_color(total), dominant=dom)
}
