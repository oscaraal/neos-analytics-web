# Análisis factorial exploratorio y de componentes principales.
#
# Componentes principales es un método de extracción más (Hair et al., 2019),
# con los mismos valores por defecto de rotación y de número de factores.
#
# Por defecto (requerimientos de Óscar): correlaciones de Pearson, exclusión
# según lista, máxima verosimilitud y rotación promax. Si la petición no trae
# el número de factores, se ajustan los que sugiere el análisis paralelo
# (decisión de Óscar, 19 dic 2026) y se dice si el criterio de Kaiser y el
# MAP de Velicer coinciden. KMO y Bartlett van siempre, antes de las cargas.
#
# La extracción y la rotación son las de psych::fa, las mismas que usa JASP.
# KMO, Bartlett, el análisis paralelo, el MAP, el SRMR y el CFI son código
# propio:
#   KMO de Kaiser (1974) con la inversa de la matriz de correlaciones.
#   Bartlett (1950): -(n - 1 - (2p + 5) / 6) ln|R|, con p(p - 1) / 2 gl.
#   Análisis paralelo de Horn (1965) con componentes: se retienen los valores
#     propios mayores que la media de los de datos normales aleatorios del
#     mismo tamaño (100 réplicas, semilla 25); también se informa el
#     percentil 95.
#   MAP de Velicer (1976), versión original con componentes principales.
#   SRMR: raíz de la media de los residuos al cuadrado en el triángulo
#     inferior con la diagonal, como lavaan y JASP.
#   CFI de Bentler (1990) contra el modelo nulo de independencia.
#   Puntuaciones factoriales (opción guardar): por regresión (Thurstone, 1935;
#     la de SPSS y JASP por omisión), W = R⁻¹ L Φ, o de Bartlett (1937),
#     W = Ψ⁻¹ L (L' Ψ⁻¹ L)⁻¹, sobre las variables estandarizadas. Con
#     componentes principales, las de regresión son las exactas.

METODOS_FACTORIAL <- c(maxima_verosimilitud = "ml", ejes_principales = "pa", minimos_residuos = "minres",
                       componentes_principales = "pc")
ROTACIONES_FACTORIAL <- c(promax = "promax", oblimin = "oblimin", varimax = "varimax", ninguna = "none")
ROTACIONES_OBLICUAS <- c("promax", "oblimin")

tecnica_factorial <- function(p) {
  op <- combinar_opciones("factorial", p$opciones)
  metodo <- elegir(METODOS_FACTORIAL, op$metodo, "metodo")
  rotacion <- elegir(ROTACIONES_FACTORIAL, op$rotacion, "rotacion")
  if (!op$matriz %in% c("pearson", "policorica")) {
    detener("contrato.valor_invalido", opcion = "matriz", valor = op$matriz)
  }
  if (!requireNamespace("psych", quietly = TRUE)) detener("motor.paquete_falta", paquete = "psych")
  # psych reparte cálculos entre procesos; en el navegador no hay procesos.
  viejas <- options(mc.cores = 1L)
  on.exit(options(viejas), add = TRUE)
  prep <- preparar_casos(p$datos, p$variables, p$faltantes %||% "lista")
  x <- as.matrix(prep$datos)
  n <- nrow(x)
  k <- ncol(x)
  if (k < 3) detener("factorial.pocas_variables", variables = k)
  if (n <= k) detener("datos.pocos_casos", casos = n)
  constantes <- colnames(x)[apply(x, 2, stats::var) == 0]
  if (length(constantes) > 0) detener("factorial.sin_varianza", variables = constantes)

  r <- if (op$matriz == "pearson") stats::cor(x) else psych::polychoric(x)$rho
  if (det(r) <= 0) detener("factorial.matriz_singular")

  # Adecuación: KMO y Bartlett.
  ad <- kmo(r)
  bart <- bartlett(r, n)
  adecuacion <- data.frame(
    medida = c("kmo", "bartlett_ji2", "bartlett_gl", "bartlett_p"),
    valor = c(ad$global, bart$ji2, bart$gl, bart$p)
  )
  msa <- data.frame(variable = colnames(x), msa = ad$variables, row.names = NULL)

  # Número de factores.
  valores <- eigen(r, symmetric = TRUE, only.values = TRUE)$values
  par <- paralelo(n, k, op$replicas, op$semilla)
  maximo <- max_factores(k)
  sug_paralelo <- min(primeros_mayores(valores, par$media), maximo)
  sug_kaiser <- min(sum(valores > 1), maximo)
  sug_map <- min(map_velicer(r), maximo)
  valores_propios <- data.frame(
    numero = seq_len(k), valor_propio = valores, aleatorio_media = par$media,
    aleatorio_p95 = par$p95, retiene = seq_len(k) <= sug_paralelo
  )
  criterios <- data.frame(
    criterio = c("paralelo", "kaiser", "map"),
    regla = c("mayor_que_media_aleatoria", "valor_propio_mayor_que_1", "minimo_promedio_parcial"),
    factores_sugeridos = c(sug_paralelo, sug_kaiser, sug_map)
  )

  avisos <- list()
  if (prep$casos$excluidos > 0) {
    avisos <- c(avisos, list(aviso("datos.casos_excluidos", excluidos = prep$casos$excluidos,
                                   total = prep$casos$total)))
  }
  if (ad$global < op$umbral_kmo) avisos <- c(avisos, list(aviso("factorial.kmo_bajo", kmo = ad$global)))
  # Hair et al. (2019): no menos de 50 casos (de preferencia 100) y al menos
  # cinco casos por variable.
  if (n < 50 || n < 5 * ncol(x)) avisos <- c(avisos, list(aviso("factorial.muestra_pequena", casos = n,
                                                                 variables = ncol(x), razon = round(n / ncol(x), 2))))
  bajas_msa <- msa$variable[msa$msa < op$umbral_kmo]
  if (length(bajas_msa) > 0) avisos <- c(avisos, list(aviso("factorial.msa_bajo", variables = bajas_msa)))
  if (bart$p >= .05) avisos <- c(avisos, list(aviso("factorial.bartlett_no_significativo", p = bart$p)))

  nf <- op$factores
  elegido_por <- "usuario"
  if (is.null(nf)) {
    nf <- max(sug_paralelo, 1L)
    elegido_por <- "paralelo"
  }
  nf <- as.integer(nf)
  if (nf < 1 || nf > maximo) detener("factorial.factores_fuera_de_rango", factores = nf, maximo = maximo)
  if (length(unique(criterios$factores_sugeridos)) == 1) {
    avisos <- c(avisos, list(aviso("factorial.criterios_coinciden", factores = sug_paralelo)))
  } else {
    avisos <- c(avisos, list(aviso("factorial.criterios_discrepan", paralelo = sug_paralelo,
                                   kaiser = sug_kaiser, map = sug_map)))
  }

  # Extracción y rotación.
  ajuste_fa <- withCallingHandlers(
    if (metodo == "pc") {
      psych::principal(r, nfactors = nf, n.obs = n, rotate = rotacion)
    } else {
      psych::fa(r, nfactors = nf, n.obs = n, fm = metodo, rotate = rotacion, warnings = FALSE)
    },
    warning = function(w) invokeRestart("muffleWarning"),
    message = function(m) invokeRestart("muffleMessage")
  )
  L <- unclass(ajuste_fa$loadings)
  nombres_f <- paste0("F", seq_len(nf))
  colnames(L) <- nombres_f
  comunalidad <- rowSums(L^2)
  oblicua <- rotacion %in% ROTACIONES_OBLICUAS && nf > 1
  phi <- if (oblicua) ajuste_fa$Phi else diag(nf)
  dimnames(phi) <- list(nombres_f, nombres_f)
  if (oblicua) comunalidad <- rowSums((L %*% phi) * L)
  propio <- apply(abs(L), 1, which.max)
  cargas <- data.frame(variable = colnames(x), L, comunalidad = comunalidad,
                       unicidad = 1 - comunalidad, factor = nombres_f[propio],
                       row.names = NULL, check.names = FALSE)
  carga_propia <- abs(L[cbind(seq_len(k), propio)])
  # Una variable que no llega a la carga mínima en ningún factor no es de
  # ninguno: su columna queda vacía y no entra en la interpretación.
  cargas$factor[carga_propia < op$umbral_carga] <- NA
  cruzadas <- abs(L)
  cruzadas[cbind(seq_len(k), propio)] <- NA
  cruzada_max <- if (nf > 1) max(cruzadas, na.rm = TRUE) else NA_real_

  # Varianza común por factor (suma de cargas al cuadrado; con rotación
  # oblicua, la de psych, que reparte la varianza con la matriz Phi).
  va <- ajuste_fa$Vaccounted
  varianza <- data.frame(
    factor = nombres_f, ss_cargas = va["SS loadings", ],
    proporcion = va["Proportion Var", ],
    acumulada = if (nf > 1) va["Cumulative Var", ] else va["Proportion Var", ],
    row.names = NULL
  )

  # Ajuste.
  rhat <- L %*% phi %*% t(L)
  diag(rhat) <- 1
  res <- (r - rhat)[lower.tri(r, diag = TRUE)]
  srmr <- sqrt(mean(res^2))
  # Con componentes principales no hay modelo de factores comunes que probar:
  # la ji cuadrada, el RMSEA, el TLI y el CFI no se calculan.
  ji2 <- if (metodo == "pc") NA_real_ else ajuste_fa$STATISTIC %||% NA_real_
  gl <- if (metodo == "pc") NA_real_ else ajuste_fa$dof
  cfi <- if (is.na(ji2)) NA_real_ else {
    d_m <- max(ji2 - gl, 0)
    d_0 <- max(ajuste_fa$null.chisq - ajuste_fa$null.dof, d_m)
    if (d_0 == 0) 1 else 1 - d_m / d_0
  }
  rmsea <- if (metodo == "pc") NULL else ajuste_fa$RMSEA
  rmsea <- rmsea %||% c(NA_real_, NA_real_, NA_real_)
  ajuste <- data.frame(
    medida = c("ji2", "gl", "p", "rmsea", "rmsea_inferior", "rmsea_superior", "srmr", "tli", "cfi",
               "varianza_comun", "carga_cruzada_maxima"),
    valor = c(ji2, gl, if (metodo == "pc") NA_real_ else ajuste_fa$PVAL %||% NA_real_,
              unname(rmsea[1]), unname(rmsea[2]), unname(rmsea[3]),
              srmr, if (metodo == "pc") NA_real_ else ajuste_fa$TLI %||% NA_real_, cfi, sum(varianza$proporcion), cruzada_max)
  )

  if (any(comunalidad >= .999)) {
    avisos <- c(avisos, list(aviso("factorial.heywood", variables = colnames(x)[comunalidad >= .999])))
  }
  bajas <- colnames(x)[carga_propia < op$umbral_carga]
  if (length(bajas) > 0) avisos <- c(avisos, list(aviso("factorial.carga_baja", variables = bajas,
                                                         umbral = op$umbral_carga)))
  if (nf > 1) {
    dobles <- colnames(x)[apply(cruzadas, 1, function(f) any(f >= op$umbral_cruzada, na.rm = TRUE))]
    if (length(dobles) > 0) avisos <- c(avisos, list(aviso("factorial.carga_cruzada", variables = dobles,
                                                            umbral = op$umbral_cruzada)))
  }
  vacios <- nombres_f[!nombres_f %in% cargas$factor]
  if (length(vacios) > 0) avisos <- c(avisos, list(aviso("factorial.factor_sin_variables", factores = vacios)))

  interpretacion <- list(aviso(
    if (elegido_por == "paralelo") "factorial.factores_por_paralelo" else "factorial.factores_por_usuario",
    factores = nf, varianza = sum(varianza$proporcion)
  ))
  for (f in nombres_f[nombres_f %in% cargas$factor]) {
    en_f <- cargas[cargas$factor %in% f, ]
    en_f <- en_f[order(-abs(en_f[[f]])), ]
    interpretacion <- c(interpretacion, list(aviso("factorial.factor_agrupa", factor = f,
                                                   variables = en_f$variable)))
  }

  tablas <- list(
    tabla("adecuacion", adecuacion), tabla("msa", msa),
    tabla("valores_propios", valores_propios), tabla("criterios", criterios),
    tabla("cargas", cargas), tabla("varianza", varianza), tabla("ajuste", ajuste)
  )
  if (oblicua) tablas <- c(tablas, list(tabla("correlaciones_factores",
                                              data.frame(factor = nombres_f, phi, row.names = NULL,
                                                         check.names = FALSE))))
  op$factores <- nf

  variables_nuevas <- list()
  if (isTRUE(op$guardar)) {
    metodo_p <- op$puntuaciones %||% "regresion"
    if (!metodo_p %in% c("regresion", "bartlett")) detener("contrato.valor_invalido", opcion = "puntuaciones", valor = metodo_p)
    if (metodo == "pc") metodo_p <- "regresion"
    w <- if (metodo_p == "regresion") {
      solve(r, L %*% phi)
    } else {
      psi_inv <- diag(1 / pmax(1 - comunalidad, 1e-6), k)
      psi_inv %*% L %*% solve(t(L) %*% psi_inv %*% L)
    }
    dimnames(w) <- list(colnames(x), nombres_f)
    z <- scale(x)
    punt <- z %*% w
    prefijo <- nombre_variable_valido(op$nombre_puntuaciones %||% "factor")
    variables_nuevas <- lapply(seq_len(nf), function(j) list(nombre = paste0(prefijo, "_", nombres_f[j]),
                                                             filas = prep$filas, valores = unname(punt[, j])))
    tablas <- c(tablas, list(tabla("coeficientes_puntuaciones",
                                   data.frame(variable = colnames(x), w, row.names = NULL, check.names = FALSE))))
    interpretacion <- c(interpretacion, list(aviso(if (metodo_p == "regresion") "factorial.puntuaciones_regresion" else "factorial.puntuaciones_bartlett",
                                                   variables = vapply(variables_nuevas, `[[`, "", "nombre"))))
  }

  list(
    casos = prep$casos,
    opciones = op,
    tablas = tablas,
    graficos = list(
      grafico("sedimentacion", "lineas", "valores_propios", x = "numero",
              y = c("valor_propio", "aleatorio_media"), referencia = 1),
      grafico("cargas", "mapa_calor", "cargas", x = nombres_f, y = "variable", umbral = op$umbral_carga)
    ),
    variables_nuevas = variables_nuevas,
    avisos = avisos,
    interpretacion = interpretacion
  )
}

kmo <- function(r) {
  inv <- solve(r)
  parcial <- -inv / sqrt(outer(diag(inv), diag(inv)))
  diag(parcial) <- 0
  r0 <- r
  diag(r0) <- 0
  list(global = sum(r0^2) / (sum(r0^2) + sum(parcial^2)),
       variables = colSums(r0^2) / (colSums(r0^2) + colSums(parcial^2)))
}

bartlett <- function(r, n) {
  p <- ncol(r)
  ji2 <- -(n - 1 - (2 * p + 5) / 6) * log(det(r))
  gl <- p * (p - 1) / 2
  list(ji2 = ji2, gl = gl, p = stats::pchisq(ji2, gl, lower.tail = FALSE))
}

paralelo <- function(n, k, replicas, semilla) {
  # La semilla se fija aquí y se devuelve el estado anterior, para no alterar
  # otros cálculos de la sesión.
  previa <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(previa)) rm(".Random.seed", envir = globalenv()) else
    assign(".Random.seed", previa, envir = globalenv()))
  set.seed(semilla)
  sim <- vapply(seq_len(replicas), function(i) {
    eigen(stats::cor(matrix(stats::rnorm(n * k), n, k)), symmetric = TRUE, only.values = TRUE)$values
  }, numeric(k))
  list(media = rowMeans(sim), p95 = apply(sim, 1, stats::quantile, probs = .95, names = FALSE))
}

# Cuántos de los primeros valores propios superan su referencia, sin saltos.
primeros_mayores <- function(valores, referencia) {
  mayor <- valores > referencia
  if (!mayor[1]) 0L else as.integer(which.min(c(mayor, FALSE)) - 1L)
}

map_velicer <- function(r) {
  p <- ncol(r)
  e <- eigen(r, symmetric = TRUE)
  promedio <- vapply(0:(p - 2), function(m) {
    c_m <- if (m == 0) r else {
      a <- e$vectors[, seq_len(m), drop = FALSE] %*% diag(sqrt(e$values[seq_len(m)]), m)
      r - a %*% t(a)
    }
    d <- 1 / sqrt(diag(c_m))
    parcial <- c_m * outer(d, d)
    mean(parcial[upper.tri(parcial)]^2)
  }, numeric(1))
  as.integer(which.min(promedio) - 1L)
}

# Máximo de factores que admite la máxima verosimilitud con gl >= 0.
max_factores <- function(k) {
  m <- 1L
  while (((k - (m + 1))^2 - (k + (m + 1))) / 2 >= 0 && m + 1 < k) m <- m + 1L
  m
}
