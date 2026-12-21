# Efecto en quienes sí recibieron la acción -----------------------------
#
# Un experimento donde se sorteó a quién se le asigna la acción (Z = 1) pero no
# todos los asignados la reciben (D = 1: abrió el correo, usó el cupón). El
# efecto de intención de tratar (ITT) compara a los asignados con los no
# asignados; dividido entre la diferencia en la proporción que recibió la
# acción da el efecto en quienes la recibieron por haber sido asignados
# (estimador de Wald o de variables instrumentales; Angrist, Imbens y Rubin,
# 1996). Supone que la asignación solo cambia el resultado a través de la
# acción. El error estándar es el de mínimos cuadrados en dos etapas, robusto
# (HC0), con su intervalo normal.

tecnica_cumplidores <- function(p) {
  op <- combinar_opciones("cumplidores", p$opciones)
  y_n <- unlist(p$variables)
  if (length(y_n) != 1 || is.null(op$asignacion) || is.null(op$recibio)) detener("cumplidores.faltan_variables")
  prep <- preparar_casos(p$datos, c(y_n, op$asignacion, op$recibio), p$faltantes %||% "lista")
  d <- prep$datos
  y <- d[[y_n]]; z <- d[[op$asignacion]]; dd <- d[[op$recibio]]
  for (par in list(list(z, op$asignacion), list(dd, op$recibio))) {
    if (!all(par[[1]] %in% c(0, 1))) detener("cumplidores.no_binaria", variable = par[[2]])
  }
  if (length(unique(z)) < 2) detener("cumplidores.sin_grupos", variable = op$asignacion)
  n <- length(y); conf <- as.numeric(op$confianza); zc <- stats::qnorm(1 - (1 - conf) / 2)
  media <- function(v, g) mean(v[z == g])
  itt <- media(y, 1) - media(y, 0)
  cumplimiento <- media(dd, 1) - media(dd, 0)
  ee_itt <- sqrt(stats::var(y[z == 1]) / sum(z == 1) + stats::var(y[z == 0]) / sum(z == 0))
  ee_cum <- sqrt(stats::var(dd[z == 1]) / sum(z == 1) + stats::var(dd[z == 0]) / sum(z == 0))
  if (abs(cumplimiento) < 1e-12) detener("cumplidores.sin_cumplimiento")
  efecto <- itt / cumplimiento
  # 2SLS: residuos con el efecto estimado y la varianza robusta de Wald.
  b0 <- mean(y) - efecto * mean(dd)
  u <- y - b0 - efecto * dd
  zc0 <- z - mean(z)
  ee_efecto <- sqrt(sum(zc0^2 * u^2)) / abs(sum(zc0 * (dd - mean(dd))))
  fila <- function(medida, est, ee) data.frame(medida = medida, estimacion = est, error_estandar = ee,
                                               ic_inferior = est - zc * ee, ic_superior = est + zc * ee,
                                               p = 2 * stats::pnorm(-abs(est / ee)))
  efectos <- rbind(fila("itt", itt, ee_itt), fila("cumplimiento", cumplimiento, ee_cum), fila("efecto_receptores", efecto, ee_efecto))
  grupos <- data.frame(grupo = c("asignados", "no_asignados"), casos = c(sum(z == 1), sum(z == 0)),
                       media_resultado = c(media(y, 1), media(y, 0)), proporcion_recibio = c(media(dd, 1), media(dd, 0)))
  avisos <- list()
  if (abs(cumplimiento) < 0.1) avisos <- c(avisos, list(aviso("cumplidores.instrumento_debil", cumplimiento = round(cumplimiento * 100, 1))))
  list(casos = prep$casos, opciones = op,
       tablas = list(tabla("grupos", grupos), tabla("efectos", efectos)), graficos = list(),
       variables_nuevas = list(), avisos = avisos,
       interpretacion = list(aviso("cumplidores.resumen", resultado = y_n, itt = round(itt, 3),
                                   cumplimiento = round(cumplimiento * 100, 1), efecto = round(efecto, 3),
                                   inferior = round(efecto - zc * ee_efecto, 3), superior = round(efecto + zc * ee_efecto, 3))))
}
