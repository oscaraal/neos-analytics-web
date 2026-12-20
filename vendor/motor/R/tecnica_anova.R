# ANOVA de un factor.
#
# Descriptivos por grupo, prueba de Levene (con la media, como SPSS), tabla
# de ANOVA, F de Welch, tamaño del efecto (eta y omega cuadradas) y
# comparaciones post hoc de Tukey (Tukey-Kramer con grupos de distinto
# tamaño) y de Games-Howell. Como en la prueba t, Levene decide cuál de las
# dos se destaca, y las dos quedan a la vista.

tecnica_anova <- function(p) {
  op <- combinar_opciones("anova", p$opciones)
  if (is.null(op$grupo)) detener("contrato.falta_opcion", opcion = "grupo")
  variables <- unlist(p$variables)
  if (length(variables) != 1) detener("anova.una_dependiente", variables = length(variables))
  prep <- preparar_casos(p$datos, c(variables, op$grupo), p$faltantes %||% "lista", numericas = FALSE)
  y <- prep$datos[[1]]
  if (!is.numeric(y)) detener("datos.variable_no_numerica", variables = variables)
  g <- factor(prep$datos[[2]], levels = sort(unique(prep$datos[[2]])))
  k <- nlevels(g); n <- length(y)
  if (k < 2) detener("anova.pocos_grupos", grupos = k)
  ns <- as.vector(table(g))
  if (any(ns < 2)) detener("anova.grupo_pequeno", grupos = levels(g)[ns < 2])
  if (stats::sd(y) == 0) detener("anova.sin_variacion", variable = variables)
  medias <- tapply(y, g, mean); des <- tapply(y, g, stats::sd)
  if (all(des == 0)) detener("anova.sin_variacion_dentro", variable = variables, grupo = op$grupo)
  q_t <- stats::qt(1 - (1 - op$confianza) / 2, ns - 1)
  grupos <- data.frame(grupo = levels(g), casos = ns, media = as.vector(medias), de = as.vector(des),
                       error_estandar = as.vector(des / sqrt(ns)),
                       ic_inferior = as.vector(medias - q_t * des / sqrt(ns)),
                       ic_superior = as.vector(medias + q_t * des / sqrt(ns)))
  l <- levene(y, g)
  sc_entre <- sum(ns * (medias - mean(y))^2); sc_dentro <- sum((y - stats::ave(y, g))^2)
  gl_e <- k - 1; gl_d <- n - k
  cm_e <- sc_entre / gl_e; cm_d <- sc_dentro / gl_d
  f <- cm_e / cm_d
  anova <- data.frame(fuente = c("entre_grupos", "dentro_de_grupos", "total"),
                      suma_cuadrados = c(sc_entre, sc_dentro, sc_entre + sc_dentro),
                      gl = c(gl_e, gl_d, n - 1), cuadrado_medio = c(cm_e, cm_d, NA),
                      f = c(f, NA, NA), p = c(stats::pf(f, gl_e, gl_d, lower.tail = FALSE), NA, NA))
  w <- stats::oneway.test(y ~ g, var.equal = FALSE)
  welch <- data.frame(prueba = "welch", f = unname(w$statistic), gl1 = unname(w$parameter[1]),
                      gl2 = unname(w$parameter[2]), p = w$p.value)
  efecto <- data.frame(medida = c("eta_cuadrada", "omega_cuadrada"),
                       valor = c(sc_entre / (sc_entre + sc_dentro),
                                 (sc_entre - gl_e * cm_d) / (sc_entre + sc_dentro + cm_d)))
  iguales <- l$p >= op$alfa_levene
  pares <- utils::combn(k, 2, simplify = FALSE)
  post <- do.call(rbind, lapply(pares, function(ij) {
    i <- ij[1]; j <- ij[2]
    dif <- medias[[i]] - medias[[j]]
    ee_t <- sqrt(cm_d / 2 * (1 / ns[i] + 1 / ns[j]))
    vi <- des[[i]]^2 / ns[i]; vj <- des[[j]]^2 / ns[j]
    ee_g <- sqrt((vi + vj) / 2)
    gl_g <- (vi + vj)^2 / (vi^2 / (ns[i] - 1) + vj^2 / (ns[j] - 1))
    q_tk <- stats::qtukey(op$confianza, k, gl_d) * ee_t
    q_gh <- stats::qtukey(op$confianza, k, gl_g) * ee_g
    data.frame(prueba = c("tukey", "games_howell"), grupo_1 = levels(g)[i], grupo_2 = levels(g)[j],
               diferencia = dif, error_estandar = c(ee_t, ee_g) * sqrt(2),
               p = c(stats::ptukey(abs(dif) / ee_t, k, gl_d, lower.tail = FALSE),
                     stats::ptukey(abs(dif) / ee_g, k, gl_g, lower.tail = FALSE)),
               ic_inferior = dif - c(q_tk, q_gh), ic_superior = dif + c(q_tk, q_gh),
               destacada = c(iguales, !iguales))
  }))
  post <- post[order(post$prueba != "tukey"), ]
  avisos <- list()
  if (prep$casos$excluidos > 0) avisos <- c(avisos, list(aviso("datos.casos_excluidos",
                                                                excluidos = prep$casos$excluidos, total = prep$casos$total)))
  avisos <- c(avisos, list(aviso(if (iguales) "anova.levene_iguales" else "anova.levene_distintas", p = l$p)))
  p_ref <- if (iguales) anova$p[1] else welch$p
  eta <- efecto$valor[1]
  interpretacion <- list(aviso(if (p_ref < op$alfa) "anova.diferencia_significativa" else "anova.diferencia_no_significativa",
                               variable = variables, grupo = op$grupo, prueba = if (iguales) "f" else "welch",
                               p = p_ref, eta = round(eta, 3), tamano = tamano_eta(eta)))
  if (p_ref < op$alfa) {
    sig <- post[post$destacada & post$p < op$alfa, ]
    interpretacion <- c(interpretacion, lapply(seq_len(nrow(sig)), function(i) {
      aviso("anova.par_distinto", mayor = if (sig$diferencia[i] > 0) sig$grupo_1[i] else sig$grupo_2[i],
            menor = if (sig$diferencia[i] > 0) sig$grupo_2[i] else sig$grupo_1[i],
            diferencia = round(abs(sig$diferencia[i]), 3), prueba = sig$prueba[i])
    }))
  }
  list(casos = prep$casos, opciones = op,
       tablas = list(tabla("grupos", grupos),
                     tabla("levene", data.frame(f = l$f, gl1 = l$gl1, gl2 = l$gl2, p = l$p)),
                     tabla("anova", anova), tabla("welch", welch), tabla("efecto", efecto),
                     tabla("post_hoc", post)),
       graficos = list(grafico("medias", "medias_con_intervalo", "grupos", x = "grupo", y = "media",
                               inferior = "ic_inferior", superior = "ic_superior")),
       variables_nuevas = list(), avisos = avisos, interpretacion = interpretacion)
}

# Umbrales de Cohen (1988) para eta cuadrada.
tamano_eta <- function(e) if (e < .01) "trivial" else if (e < .06) "pequeno" else if (e < .14) "mediano" else "grande"
