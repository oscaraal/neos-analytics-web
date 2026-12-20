# Diagrama de dispersión ------------------------------------------------
#
# Dos variables numéricas, con la recta de mínimos cuadrados (una para todos
# los casos o una por grupo) y su correlación. Un grupo opcional colorea los
# puntos. Para ver la forma de una relación antes de la correlación o la
# regresión (cap. 1 y 5 de Inteligencia de mercados).

tecnica_dispersion <- function(p) {
  op <- combinar_opciones("dispersion", p$opciones)
  # Y en variables y X en la opción eje_x (o las dos en variables).
  variables <- c(unlist(p$variables), op$eje_x)
  if (length(variables) != 2) detener("dispersion.dos_variables")
  y_nombre <- variables[1]; x_nombre <- variables[2]
  todas <- c(variables, op$grupo)
  prep <- preparar_casos(p$datos, todas, p$faltantes %||% "lista", numericas = FALSE)
  d <- prep$datos
  no_num <- variables[!vapply(d[variables], is.numeric, logical(1))]
  if (length(no_num) > 0) detener("datos.variable_no_numerica", variables = no_num)
  x <- d[[x_nombre]]; y <- d[[y_nombre]]
  g <- if (is.null(op$grupo)) rep("todos", length(x)) else as.character(d[[op$grupo]])
  niveles <- if (is.null(op$grupo)) "todos" else as.character(niveles_variable(g, op$grupo, p$datos))
  ajustar <- function(xx, yy, etiqueta) {
    n <- length(xx)
    if (n < 3 || stats::sd(xx) == 0 || stats::sd(yy) == 0) {
      return(data.frame(grupo = etiqueta, casos = n, r = NA_real_, r2 = NA_real_, a = NA_real_, b = NA_real_, p = NA_real_))
    }
    co <- stats::lm.fit(cbind(1, xx), yy)$coefficients
    r <- stats::cor(xx, yy)
    pr <- stats::cor.test(xx, yy)$p.value
    data.frame(grupo = etiqueta, casos = n, r = r, r2 = r^2, a = unname(co[1]), b = unname(co[2]), p = pr)
  }
  ajuste <- if (op$recta == "por_grupo" && !is.null(op$grupo)) {
    do.call(rbind, lapply(niveles, function(l) ajustar(x[g == l], y[g == l], l)))
  } else ajustar(x, y, "todos")
  ajuste$grupo <- as.character(ajuste$grupo)
  puntos <- data.frame(x = x, y = y, grupo = g, stringsAsFactors = FALSE)
  names(puntos)[1:2] <- c(x_nombre, y_nombre)
  if (!is.null(op$grupo)) names(puntos)[3] <- op$grupo
  avisos <- list()
  if (nrow(puntos) > 5000) avisos <- c(avisos, list(aviso("dispersion.muchos_puntos", casos = nrow(puntos))))
  interpretacion <- lapply(seq_len(nrow(ajuste)), function(i) {
    f <- ajuste[i, ]
    if (is.na(f$r)) return(aviso("dispersion.sin_ajuste", grupo = f$grupo))
    aviso(if (f$grupo == "todos") "dispersion.recta" else "dispersion.recta_grupo",
          y = y_nombre, x = x_nombre, grupo = f$grupo, a = round(f$a, 3), signo = if (f$b < 0) "−" else "+",
          b = round(abs(f$b), 3), r = round(f$r, 3), p = f$p)
  })
  # Una muestra fija de 5,000 puntos basta para el gráfico; la recta usa todos.
  if (nrow(puntos) > 5000) puntos <- puntos[round(seq(1, nrow(puntos), length.out = 5000)), , drop = FALSE]
  tablas <- list(tabla("ajuste", ajuste), tabla("puntos", puntos))
  list(casos = prep$casos, opciones = op, tablas = tablas,
       graficos = list(grafico("dispersion", "dispersion", "puntos", x = x_nombre, y = y_nombre,
                               grupo = op$grupo, rectas = if (op$recta == "ninguna") NULL else "ajuste",
                               rectas_por = if (op$recta == "por_grupo" && !is.null(op$grupo)) op$grupo else NULL)),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}
