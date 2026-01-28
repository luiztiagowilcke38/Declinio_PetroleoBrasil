# =============================================================================
# Análise Probabilística - Simulação de Monte Carlo
# Autor: Luiz Tiago Wilcke
# =============================================================================

# --- Função de Simulação Monte Carlo ---

simular_monte_carlo <- function(
    ajuste,
    n_simulacoes = 1000,
    horizonte_meses = 60,
    incerteza_qi = 0.10,    # 10% de incerteza no qi
    incerteza_Di = 0.15,    # 15% de incerteza no Di
    incerteza_b = 0.20      # 20% de incerteza no b
) {
  
  qi_base <- ajuste$qi
  Di_base <- ajuste$Di
  b_base <- ajuste$b
  tipo_modelo <- ajuste$tipo
  
  # Matriz para armazenar simulações
  t_futuro <- 1:horizonte_meses
  matriz_producao <- matrix(0, nrow = n_simulacoes, ncol = horizonte_meses)
  matriz_acumulada <- matrix(0, nrow = n_simulacoes, ncol = horizonte_meses)
  
  # Armazenar parâmetros simulados
  params_simulados <- data.frame(
    simulacao = 1:n_simulacoes,
    qi = numeric(n_simulacoes),
    Di = numeric(n_simulacoes),
    b = numeric(n_simulacoes),
    eur = numeric(n_simulacoes)
  )
  
  for (i in 1:n_simulacoes) {
    # Gerar parâmetros com incerteza (distribuição log-normal para qi e Di)
    qi_sim <- qi_base * exp(rnorm(1, 0, incerteza_qi))
    Di_sim <- Di_base * exp(rnorm(1, 0, incerteza_Di))
    
    if (tipo_modelo == "hiperbolico") {
      b_sim <- b_base * (1 + rnorm(1, 0, incerteza_b))
      b_sim <- max(0.01, min(0.99, b_sim))  # Manter entre 0.01 e 0.99
    } else if (tipo_modelo == "harmonico") {
      b_sim <- 1
    } else {
      b_sim <- 0
    }
    
    # Calcular produção
    if (tipo_modelo == "exponencial" || b_sim == 0) {
      q_sim <- modelo_exponencial(t_futuro, qi_sim, Di_sim)
      np_sim <- producao_acumulada_exponencial(t_futuro, qi_sim, Di_sim)
    } else if (tipo_modelo == "harmonico" || b_sim == 1) {
      q_sim <- modelo_harmonico(t_futuro, qi_sim, Di_sim)
      np_sim <- producao_acumulada_harmonico(t_futuro, qi_sim, Di_sim)
    } else {
      q_sim <- modelo_hiperbolico(t_futuro, qi_sim, Di_sim, b_sim)
      np_sim <- producao_acumulada_hiperbolico(t_futuro, qi_sim, Di_sim, b_sim)
    }
    
    matriz_producao[i, ] <- q_sim
    matriz_acumulada[i, ] <- np_sim
    
    # Armazenar parâmetros
    params_simulados$qi[i] <- qi_sim
    params_simulados$Di[i] <- Di_sim
    params_simulados$b[i] <- b_sim
    params_simulados$eur[i] <- max(np_sim) * 30  # EUR em barris (mensal)
  }
  
  # Calcular percentis
  calcular_percentis <- function(matriz) {
    apply(matriz, 2, function(col) {
      c(
        P10 = as.numeric(quantile(col, 0.10, na.rm = TRUE, names = FALSE)),
        P50 = as.numeric(quantile(col, 0.50, na.rm = TRUE, names = FALSE)),
        P90 = as.numeric(quantile(col, 0.90, na.rm = TRUE, names = FALSE)),
        media = mean(col, na.rm = TRUE),
        desvio = sd(col, na.rm = TRUE)
      )
    })
  }
  
  percentis_producao <- calcular_percentis(matriz_producao)
  percentis_acumulada <- calcular_percentis(matriz_acumulada)
  
  # Criar data frame de resultados
  resultados_percentis <- data.frame(
    mes = t_futuro,
    q_P10 = percentis_producao["P10", ],
    q_P50 = percentis_producao["P50", ],
    q_P90 = percentis_producao["P90", ],
    q_media = percentis_producao["media", ],
    q_desvio = percentis_producao["desvio", ],
    np_P10 = percentis_acumulada["P10", ],
    np_P50 = percentis_acumulada["P50", ],
    np_P90 = percentis_acumulada["P90", ]
  )
  
  # Estatísticas EUR
  eur_stats <- list(
    P10 = quantile(params_simulados$eur, 0.10),
    P50 = quantile(params_simulados$eur, 0.50),
    P90 = quantile(params_simulados$eur, 0.90),
    media = mean(params_simulados$eur),
    desvio = sd(params_simulados$eur)
  )
  
  list(
    percentis = resultados_percentis,
    matriz_producao = matriz_producao,
    matriz_acumulada = matriz_acumulada,
    params_simulados = params_simulados,
    eur_stats = eur_stats,
    n_simulacoes = n_simulacoes,
    horizonte = horizonte_meses
  )
}

# --- Executar Monte Carlo para Todos os Poços ---

executar_monte_carlo_todos <- function(ajustes, n_simulacoes = 500, horizonte = 60) {
  
  resultados_mc <- list()
  
  for (poco_id in names(ajustes$ajustes)) {
    cat(paste0("  Simulação Monte Carlo: ", poco_id, "\r"))
    
    ajuste <- ajustes$ajustes[[poco_id]]
    mc_resultado <- simular_monte_carlo(
      ajuste = ajuste,
      n_simulacoes = n_simulacoes,
      horizonte_meses = horizonte
    )
    
    resultados_mc[[poco_id]] <- mc_resultado
  }
  
  cat("\n")
  
  # Criar resumo das simulações
  resumo_mc <- data.frame(
    poco_id = names(resultados_mc),
    eur_P10 = sapply(resultados_mc, function(x) x$eur_stats$P10),
    eur_P50 = sapply(resultados_mc, function(x) x$eur_stats$P50),
    eur_P90 = sapply(resultados_mc, function(x) x$eur_stats$P90),
    eur_media = sapply(resultados_mc, function(x) x$eur_stats$media),
    eur_desvio = sapply(resultados_mc, function(x) x$eur_stats$desvio),
    stringsAsFactors = FALSE
  )
  
  row.names(resumo_mc) <- NULL
  
  list(
    simulacoes = resultados_mc,
    resumo = resumo_mc
  )
}

# --- Análise de Sensibilidade ---

analise_sensibilidade <- function(ajuste, parametro, variacao_pct = seq(-30, 30, 10)) {
  
  qi_base <- ajuste$qi
  Di_base <- ajuste$Di
  b_base <- ajuste$b
  
  t <- 1:60
  resultados <- list()
  
  for (var in variacao_pct) {
    fator <- 1 + var/100
    
    if (parametro == "qi") {
      qi_var <- qi_base * fator
      Di_var <- Di_base
      b_var <- b_base
    } else if (parametro == "Di") {
      qi_var <- qi_base
      Di_var <- Di_base * fator
      b_var <- b_base
    } else {
      qi_var <- qi_base
      Di_var <- Di_base
      b_var <- b_base * fator
      b_var <- max(0.01, min(0.99, b_var))
    }
    
    if (ajuste$tipo == "exponencial") {
      q <- modelo_exponencial(t, qi_var, Di_var)
    } else if (ajuste$tipo == "harmonico") {
      q <- modelo_harmonico(t, qi_var, Di_var)
    } else {
      q <- modelo_hiperbolico(t, qi_var, Di_var, b_var)
    }
    
    resultados[[as.character(var)]] <- data.frame(
      mes = t,
      producao = q,
      variacao = paste0(ifelse(var >= 0, "+", ""), var, "%")
    )
  }
  
  do.call(rbind, resultados)
}

cat("✓ Funções de análise probabilística carregadas!\n")
