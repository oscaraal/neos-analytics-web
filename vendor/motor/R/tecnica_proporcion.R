# Proporciones ----------------------------------------------------------
#
# Prueba de una proporción contra un valor fijo: la proporción de casos con
# una categoría (o con 1 en una variable 0/1) contra el valor de la hipótesis.
# Da la prueba binomial exacta (binom.test, como SPSS) y la z con su p, el
# intervalo de Wilson (y el de Wald, que muchos libros usan) y el margen de
# error. Con "lado" se pide la prueba de una cola.

# Intervalo de Wilson para una proporción (con o sin corrección).
ic_wilson <- function(x, n, conf = 0.95) {
  if (n == 0) return(c(NA_real_, NA_real_))
  z <- stats::qnorm(1 - (1 - conf) / 2); ph <- x / n
  centro <- (ph + z^2 / (2 * n)) / (1 + z^2 / n)
  medio <- z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(max(0, centro - medio), min(1, centro + medio))
}

ic_wald <- function(x, n, conf = 0.95) {
  if (n == 0) return(c(NA_real_, NA_real_))
  z <- stats::qnorm(1 - (1 - conf) / 2); ph <- x / n
  e <- z * sqrt(ph * (1 - ph) / n)
  c(ph - e, ph + e)
}

tecnica_proporcion <- function(p) {
  op <- combinar_opciones("proporcion", p$opciones)
  v <- unlist(p$variables)
  if (length(v) != 1) detener("proporcion.una_variable")
  prep <- preparar_casos(p$datos, v, p$faltantes %||% "lista", numericas = FALSE)
  x <- prep$datos[[v]]
  valores <- as.character(x)
  categoria <- op$categoria
  if (is.null(categoria)) {
    # Sin categoría elegida: con una variable 0/1 se cuenta el 1; si no, la
    # primera categoría en el orden de la variable.
    niveles <- as.character(niveles_variable(x, v, p$datos))
    categoria <- if (all(valores %in% c("0", "1"))) "1" else niveles[1]
  }
  categoria <- as.character(categoria)
  exitos <- sum(valores == categoria); n <- length(valores)
  if (n == 0) detener("datos.sin_casos")
  p0 <- as.numeric(op$valor_prueba)
  if (is.na(p0) || p0 <= 0 || p0 >= 1) detener("proporcion.valor_invalido", valor = op$valor_prueba)
  if (!op$lado %in% c("dos", "mayor", "menor")) detener("contrato.valor_invalido", opcion = "lado", valor = op$lado)
  alternativa <- c(dos = "two.sided", mayor = "greater", menor = "less")[[op$lado]]
  conf <- as.numeric(op$confianza)
  bt <- stats::binom.test(exitos, n, p0, alternative = alternativa)
  ph <- exitos / n
  z <- (ph - p0) / sqrt(p0 * (1 - p0) / n)
  pz <- switch(op$lado, dos = 2 * stats::pnorm(-abs(z)), mayor = stats::pnorm(z, lower.tail = FALSE), menor = stats::pnorm(z))
  w <- ic_wilson(exitos, n, conf); wa <- ic_wald(exitos, n, conf)
  margen <- stats::qnorm(1 - (1 - conf) / 2) * sqrt(ph * (1 - ph) / n)
  resumen <- data.frame(categoria = categoria, casos = n, exitos = exitos, proporcion = ph, valor_prueba = p0,
                        diferencia = ph - p0, ic_wilson_inferior = w[1], ic_wilson_superior = w[2],
                        ic_wald_inferior = wa[1], ic_wald_superior = wa[2], margen_error = margen)
  pruebas <- data.frame(prueba = c("binomial_exacta", "z"), estadistico = c(NA_real_, z), p = c(bt$p.value, pz))
  rechaza <- bt$p.value < (1 - conf)
  # Con una hipótesis de una cola, la frase dice "mayor" o "menor".
  clave <- if (!rechaza) "proporcion.igual" else switch(op$lado, dos = "proporcion.distinta", mayor = "proporcion.mayor", menor = "proporcion.menor")
  interpretacion <- list(aviso(clave, variable = v, categoria = categoria, proporcion = ph, valor = p0, p = bt$p.value,
                               lado = op$lado, inferior = w[1], superior = w[2]))
  avisos <- list()
  if (n * p0 < 5 || n * (1 - p0) < 5) avisos <- c(avisos, list(aviso("proporcion.pocos_casos")))
  op$categoria <- categoria
  list(casos = prep$casos, opciones = op,
       tablas = list(tabla("proporcion", resumen), tabla("pruebas", pruebas)), graficos = list(),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}
