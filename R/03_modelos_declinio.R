# =============================================================================
# Modelos de Declínio de Arps
# Autor: Luiz Tiago Wilcke
# =============================================================================

# --- Funções dos Modelos de Declínio ---

# Modelo Exponencial: q(t) = qi * exp(-Di * t)
modelo_exponencial <- function(t, qi, Di) {
  qi * exp(-Di * t)
}

# Modelo Hiperbólico: q(t) = qi / (1 + b * Di * t)^(1/b)
modelo_hiperbolico <- function(t, qi, Di, b) {
  if (b <= 0 || b >= 1) b <- 0.5  # Valor padrão
  qi / ((1 + b * Di * t)^(1/b))
}

# Modelo Harmônico: q(t) = qi / (1 + Di * t)
modelo_harmonico <- function(t, qi, Di) {
  qi / (1 + Di * t)
}

# --- Funções de Produção Acumulada ---

# Produção acumulada - Exponencial
producao_acumulada_exponencial <- function(t, qi, Di) {
  (qi / Di) * (1 - exp(-Di * t))
}

# Produção acumulada - Hiperbólico
producao_acumulada_hiperbolico <- function(t, qi, Di, b) {
  if (b == 1) {
    return(producao_acumulada_harmonico(t, qi, Di))
  }
  (qi / ((1 - b) * Di)) * (1 - (1 + b * Di * t)^(1 - 1/b))
}

# Produção acumulada - Harmônico
producao_acumulada_harmonico <- function(t, qi, Di) {
  (qi / Di) * log(1 + Di * t)
}

# --- Função de Ajuste de Curvas ---

ajustar_modelo_declinio <- function(dados_poco, tipo_modelo = "auto") {
  
  t <- dados_poco$mes
  q <- dados_poco$producao_diaria_bbl
  
  # Valores iniciais para otimização
  qi_inicial <- max(q, na.rm = TRUE)
  Di_inicial <- 0.03
  
  resultados <- list()
  
  # --- Ajuste Exponencial ---
  tryCatch({
    fit_exp <- nlsLM(
      q ~ qi * exp(-Di * t),
      data = data.frame(t = t, q = q),
      start = list(qi = qi_inicial, Di = Di_inicial),
      lower = c(qi = 0, Di = 0.001),
      upper = c(qi = qi_inicial * 2, Di = 0.5),
      control = nls.lm.control(maxiter = 100)
    )
    
    resultados$exponencial <- list(
      modelo = fit_exp,
      qi = coef(fit_exp)["qi"],
      Di = coef(fit_exp)["Di"],
      b = 0,
      residuos = residuals(fit_exp),
      r_quadrado = 1 - sum(residuals(fit_exp)^2) / sum((q - mean(q))^2),
      aic = AIC(fit_exp),
      bic = BIC(fit_exp)
    )
  }, error = function(e) {
    resultados$exponencial <<- NULL
  })
  
  # --- Ajuste Harmônico ---
  tryCatch({
    fit_har <- nlsLM(
      q ~ qi / (1 + Di * t),
      data = data.frame(t = t, q = q),
      start = list(qi = qi_inicial, Di = Di_inicial),
      lower = c(qi = 0, Di = 0.001),
      upper = c(qi = qi_inicial * 2, Di = 0.5),
      control = nls.lm.control(maxiter = 100)
    )
    
    resultados$harmonico <- list(
      modelo = fit_har,
      qi = coef(fit_har)["qi"],
      Di = coef(fit_har)["Di"],
      b = 1,
      residuos = residuals(fit_har),
      r_quadrado = 1 - sum(residuals(fit_har)^2) / sum((q - mean(q))^2),
      aic = AIC(fit_har),
      bic = BIC(fit_har)
    )
  }, error = function(e) {
    resultados$harmonico <<- NULL
  })
  
  # --- Ajuste Hiperbólico ---
  tryCatch({
    fit_hip <- nlsLM(
      q ~ qi / ((1 + b * Di * t)^(1/b)),
      data = data.frame(t = t, q = q),
      start = list(qi = qi_inicial, Di = Di_inicial, b = 0.5),
      lower = c(qi = 0, Di = 0.001, b = 0.01),
      upper = c(qi = qi_inicial * 2, Di = 0.5, b = 0.99),
      control = nls.lm.control(maxiter = 100)
    )
    
    resultados$hiperbolico <- list(
      modelo = fit_hip,
      qi = coef(fit_hip)["qi"],
      Di = coef(fit_hip)["Di"],
      b = coef(fit_hip)["b"],
      residuos = residuals(fit_hip),
      r_quadrado = 1 - sum(residuals(fit_hip)^2) / sum((q - mean(q))^2),
      aic = AIC(fit_hip),
      bic = BIC(fit_hip)
    )
  }, error = function(e) {
    resultados$hiperbolico <<- NULL
  })
  
  # --- Seleção do Melhor Modelo ---
  modelos_validos <- resultados[!sapply(resultados, is.null)]
  
  if (length(modelos_validos) == 0) {
    return(NULL)
  }
  
  if (tipo_modelo == "auto") {
    # Selecionar por menor AIC
    aic_valores <- sapply(modelos_validos, function(x) x$aic)
    melhor_modelo <- names(which.min(aic_valores))
  } else {
    melhor_modelo <- tipo_modelo
  }
  
  resultado_final <- modelos_validos[[melhor_modelo]]
  resultado_final$tipo <- melhor_modelo
  resultado_final$todos_modelos <- modelos_validos
  
  return(resultado_final)
}

# --- Função para Ajustar Todos os Poços ---

ajustar_todos_pocos <- function(dados_producao, dados_pocos) {
  
  pocos_ids <- unique(dados_producao$poco_id)
  resultados_ajuste <- list()
  
  for (poco_id in pocos_ids) {
    cat(paste0("  Ajustando poço: ", poco_id, "\r"))
    
    dados_poco <- dados_producao %>% 
      filter(poco_id == !!poco_id)
    
    ajuste <- ajustar_modelo_declinio(dados_poco)
    
    if (!is.null(ajuste)) {
      resultados_ajuste[[poco_id]] <- ajuste
    }
  }
  
  cat("\n")
  
  # Criar resumo dos ajustes
  resumo_ajustes <- data.frame(
    poco_id = names(resultados_ajuste),
    qi_ajustado = sapply(resultados_ajuste, function(x) x$qi),
    Di_ajustado = sapply(resultados_ajuste, function(x) x$Di),
    b_ajustado = sapply(resultados_ajuste, function(x) x$b),
    r_quadrado = sapply(resultados_ajuste, function(x) x$r_quadrado),
    aic = sapply(resultados_ajuste, function(x) x$aic),
    melhor_modelo = sapply(resultados_ajuste, function(x) x$tipo),
    stringsAsFactors = FALSE
  )
  
  row.names(resumo_ajustes) <- NULL
  
  list(
    ajustes = resultados_ajuste,
    resumo = resumo_ajustes
  )
}

# --- Função de Previsão ---

prever_producao <- function(ajuste, t_futuro) {
  qi <- ajuste$qi
  Di <- ajuste$Di
  b <- ajuste$b
  
  if (ajuste$tipo == "exponencial") {
    q_prev <- modelo_exponencial(t_futuro, qi, Di)
    np_prev <- producao_acumulada_exponencial(t_futuro, qi, Di)
  } else if (ajuste$tipo == "harmonico") {
    q_prev <- modelo_harmonico(t_futuro, qi, Di)
    np_prev <- producao_acumulada_harmonico(t_futuro, qi, Di)
  } else {
    q_prev <- modelo_hiperbolico(t_futuro, qi, Di, b)
    np_prev <- producao_acumulada_hiperbolico(t_futuro, qi, Di, b)
  }
  
  data.frame(
    mes = t_futuro,
    producao_diaria = q_prev,
    producao_acumulada = np_prev
  )
}

cat("✓ Funções de modelos de declínio carregadas!\n")
