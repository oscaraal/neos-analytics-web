# Correlación de Pearson o de Spearman entre pares de variables.
#
# Devuelve una fila por par con el coeficiente, su p bilateral, los casos y
# el intervalo de confianza (transformación z de Fisher, solo Pearson). Con
# "lista" todos los pares usan los mismos casos; con "pares", cada par usa
# los suyos, como el valor por defecto de SPSS.

tecnica_correlacion <- function(p) {
  op <- combinar_opciones("correlacion", p$opciones)
  if (!op$metodo %in% c("pearson", "spearman")) detener("contrato.valor_invalido", opcion = "metodo", valor = op$metodo)
  variables <- unlist(p$variables)
  if (length(variables) < 2) detener("correlacion.pocas_variables", variables = length(variables))
  faltantes <- p$faltantes %||% "lista"
  if (faltantes == "pares") {
    prep <- preparar_por_variable(p$datos, variables, numericas = TRUE)
    prep$casos$tratamiento <- "pares"
  } else {
    prep <- preparar_casos(p$datos, variables, faltantes, numericas = TRUE)
  }
  x <- prep$datos
  pares <- utils::combn(variables, 2, simplify = FALSE)
  filas <- lapply(pares, function(par) {
    u <- stats::complete.cases(x[par])
    a <- x[[par[1]]][u]; b <- x[[par[2]]][u]; n <- length(a)
    if (n < 3 || stats::sd(a) == 0 || stats::sd(b) == 0) {
      return(data.frame(variable_1 = par[1], variable_2 = par[2], r = NA_real_, p = NA_real_, casos = n,
                        ic_inferior = NA_real_, ic_superior = NA_real_))
    }
    r <- stats::cor(a, b, method = op$metodo)
    t <- r * sqrt((n - 2) / (1 - r^2))
    pv <- if (abs(r) >= 1) 0 else 2 * stats::pt(-abs(t), n - 2)
    ic <- c(NA_real_, NA_real_)
    if (op$metodo == "pearson" && n > 3 && abs(r) < 1) {
      z <- atanh(r); q <- stats::qnorm(1 - (1 - op$confianza) / 2) / sqrt(n - 3)
      ic <- tanh(c(z - q, z + q))
    }
    data.frame(variable_1 = par[1], variable_2 = par[2], r = r, p = pv, casos = n,
               ic_inferior = ic[1], ic_superior = ic[2])
  })
  tab <- do.call(rbind, filas)
  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  constantes <- variables[vapply(variables, function(v) { z <- x[[v]][!is.na(x[[v]])]; length(z) > 1 && stats::sd(z) == 0 }, logical(1))]
  if (length(constantes) > 0) avisos <- c(avisos, list(aviso("correlacion.sin_variacion", variables = constantes)))
  interpretacion <- lapply(which(!is.na(tab$p) & tab$p < op$alfa), function(i) {
    aviso(if (tab$r[i] > 0) "correlacion.positiva" else "correlacion.negativa",
          variable_1 = tab$variable_1[i], variable_2 = tab$variable_2[i], r = round(tab$r[i], 3),
          simbolo = if (op$metodo == "spearman") "\u03c1" else "r",
          tamano = tamano_r(tab$r[i]))
  })
  list(casos = prep$casos, opciones = op, tablas = list(tabla("correlaciones", tab)),
       graficos = list(grafico("mapa_correlaciones", "mapa_calor", "correlaciones", x = "variable_1",
                               y = "variable_2", valor = "r")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Umbrales de Cohen (1988).
tamano_r <- function(r) {
  a <- abs(r)
  if (a < .1) "trivial" else if (a < .3) "pequeno" else if (a < .5) "mediano" else "grande"
}
