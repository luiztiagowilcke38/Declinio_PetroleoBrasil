# =============================================================================
# Análise Regional por Bacia Sedimentar
# Autor: Luiz Tiago Wilcke
# =============================================================================

# --- Estatísticas por Bacia ---

calcular_estatisticas_bacia <- function(dados_pocos, dados_producao, ajustes_resumo) {
  
  # Juntar dados
  dados_completos <- dados_pocos %>%
    left_join(ajustes_resumo, by = "poco_id")
  
  # Estatísticas por bacia
  stats_bacia <- dados_completos %>%
    group_by(bacia, estado) %>%
    summarise(
      numero_pocos = n(),
      producao_total_mbbl = sum(producao_total_bbl, na.rm = TRUE) / 1e6,
      producao_media_diaria = mean(producao_media_diaria, na.rm = TRUE),
      qi_medio = mean(qi_ajustado, na.rm = TRUE),
      Di_medio = mean(Di_ajustado, na.rm = TRUE),
      r2_medio = mean(r_quadrado, na.rm = TRUE),
      pocos_modelo_exp = sum(melhor_modelo == "exponencial", na.rm = TRUE),
      pocos_modelo_hip = sum(melhor_modelo == "hiperbolico", na.rm = TRUE),
      pocos_modelo_har = sum(melhor_modelo == "harmonico", na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(producao_total_mbbl))
  
  return(stats_bacia)
}

# --- Estatísticas por Estado ---

calcular_estatisticas_estado <- function(dados_pocos) {
  
  stats_estado <- dados_pocos %>%
    group_by(estado) %>%
    summarise(
      numero_pocos = n(),
      numero_bacias = n_distinct(bacia),
      producao_total_mbbl = sum(producao_total_bbl, na.rm = TRUE) / 1e6,
      producao_media_diaria = mean(producao_media_diaria, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(producao_total_mbbl))
  
  return(stats_estado)
}

# --- Estatísticas por Estágio de Declínio ---

calcular_estatisticas_estagio <- function(dados_pocos) {
  
  stats_estagio <- dados_pocos %>%
    group_by(estagio_declinio) %>%
    summarise(
      numero_pocos = n(),
      percentual = n() / nrow(dados_pocos) * 100,
      producao_media_atual = mean(producao_atual_diaria, na.rm = TRUE),
      Di_medio = mean(Di_mensal, na.rm = TRUE),
      .groups = "drop"
    )
  
  return(stats_estagio)
}

# --- Gráficos Regionais ---

grafico_producao_por_bacia <- function(dados_pocos) {
  
  stats <- dados_pocos %>%
    group_by(bacia) %>%
    summarise(
      producao_total = sum(producao_total_bbl, na.rm = TRUE) / 1e6,
      n_pocos = n(),
      .groups = "drop"
    ) %>%
    arrange(desc(producao_total))
  
  p <- ggplot(stats, aes(x = reorder(bacia, producao_total), y = producao_total)) +
    geom_col(aes(fill = producao_total), show.legend = FALSE) +
    geom_text(aes(label = paste0(n_pocos, " poços")), 
              hjust = -0.1, size = 3.5) +
    coord_flip() +
    scale_fill_viridis_c(option = "plasma") +
    labs(
      title = "Produção Total por Bacia Sedimentar",
      subtitle = "Milhões de barris acumulados",
      x = "",
      y = "Produção Total (MM bbl)",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))
  
  return(p)
}

grafico_estagio_declinio <- function(dados_pocos) {
  
  stats <- calcular_estatisticas_estagio(dados_pocos)
  
  # Ordenar fatores
  stats$estagio_declinio <- factor(
    stats$estagio_declinio,
    levels = c("Inicial", "Intermediário", "Avançado", "Maduro")
  )
  
  p <- ggplot(stats, aes(x = estagio_declinio, y = numero_pocos)) +
    geom_col(aes(fill = estagio_declinio), show.legend = FALSE) +
    geom_text(aes(label = paste0(round(percentual, 1), "%")), 
              vjust = -0.5, size = 4, fontface = "bold") +
    scale_fill_manual(values = c(
      "Inicial" = "#2ECC71",
      "Intermediário" = "#F39C12",
      "Avançado" = "#E74C3C",
      "Maduro" = "#8E44AD"
    )) +
    labs(
      title = "Distribuição de Poços por Estágio de Declínio",
      subtitle = "Classificação baseada na taxa de declínio atual",
      x = "Estágio de Declínio",
      y = "Número de Poços",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))
  
  return(p)
}

grafico_distribuicao_modelos <- function(ajustes_resumo) {
  
  stats <- ajustes_resumo %>%
    count(melhor_modelo) %>%
    mutate(
      percentual = n / sum(n) * 100,
      modelo = tools::toTitleCase(melhor_modelo)
    )
  
  p <- ggplot(stats, aes(x = "", y = n, fill = modelo)) +
    geom_col(width = 1, color = "white") +
    coord_polar("y", start = 0) +
    geom_text(aes(label = paste0(modelo, "\n", round(percentual, 1), "%")),
              position = position_stack(vjust = 0.5),
              color = "white", fontface = "bold", size = 4) +
    scale_fill_manual(values = c(
      "Exponencial" = "#E41A1C",
      "Hiperbólico" = "#377EB8",
      "Harmônico" = "#4DAF4A"
    )) +
    labs(
      title = "Distribuição dos Modelos de Declínio",
      subtitle = "Modelo de melhor ajuste por poço",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5),
      legend.position = "none"
    )
  
  return(p)
}

grafico_boxplot_qi_bacia <- function(dados_pocos) {
  
  p <- ggplot(dados_pocos, aes(x = reorder(bacia, qi_bbl_dia, FUN = median), 
                                y = qi_bbl_dia)) +
    geom_boxplot(aes(fill = bacia), show.legend = FALSE, alpha = 0.7) +
    geom_jitter(width = 0.2, alpha = 0.3, size = 1.5) +
    coord_flip() +
    scale_fill_viridis_d(option = "turbo") +
    labs(
      title = "Distribuição de Taxa Inicial (qi) por Bacia",
      subtitle = "Boxplot com pontos individuais dos poços",
      x = "",
      y = "qi (bbl/dia)",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(labels = comma)
  
  return(p)
}

grafico_correlacao_parametros <- function(dados_pocos) {
  
  p <- ggplot(dados_pocos, aes(x = qi_bbl_dia, y = Di_mensal * 100)) +
    geom_point(aes(color = bacia, size = producao_total_bbl), alpha = 0.6) +
    geom_smooth(method = "lm", se = TRUE, color = "#2C3E50", linetype = "dashed") +
    scale_color_viridis_d(option = "turbo") +
    scale_size_continuous(range = c(2, 10), labels = comma) +
    labs(
      title = "Correlação entre qi e Di",
      subtitle = "Relação entre taxa inicial e taxa de declínio",
      x = "Taxa Inicial - qi (bbl/dia)",
      y = "Taxa de Declínio - Di (% mensal)",
      color = "Bacia",
      size = "Produção Total (bbl)",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_x_continuous(labels = comma)
  
  return(p)
}

# --- Salvar Gráficos Regionais ---

salvar_graficos_regionais <- function(dados_pocos, ajustes_resumo, diretorio) {
  
  cat("Salvando gráficos de análise regional...\n")
  
  # Produção por bacia
  p1 <- grafico_producao_por_bacia(dados_pocos)
  ggsave(file.path(diretorio, "regional_producao_bacia.png"), p1, 
         width = 10, height = 6, dpi = 150)
  
  # Estágio de declínio
  p2 <- grafico_estagio_declinio(dados_pocos)
  ggsave(file.path(diretorio, "regional_estagio_declinio.png"), p2, 
         width = 10, height = 6, dpi = 150)
  
  # Distribuição de modelos
  p3 <- grafico_distribuicao_modelos(ajustes_resumo)
  ggsave(file.path(diretorio, "regional_distribuicao_modelos.png"), p3, 
         width = 8, height = 8, dpi = 150)
  
  # Boxplot qi por bacia
  p4 <- grafico_boxplot_qi_bacia(dados_pocos)
  ggsave(file.path(diretorio, "regional_qi_por_bacia.png"), p4, 
         width = 10, height = 6, dpi = 150)
  
  # Correlação parâmetros
  p5 <- grafico_correlacao_parametros(dados_pocos)
  ggsave(file.path(diretorio, "regional_correlacao_parametros.png"), p5, 
         width = 10, height = 7, dpi = 150)
  
  cat("✓ Gráficos regionais salvos!\n")
}

# --- Gerar Relatório Resumo ---

gerar_relatorio_resumo <- function(dados_pocos, ajustes_resumo, mc_resumo) {
  
  cat("\n", paste(rep("=", 60), collapse = ""), "\n")
  cat("RELATÓRIO DE ANÁLISE DE CURVAS DE DECLÍNIO (DCA)\n")
  cat("Autor: Luiz Tiago Wilcke\n")
  cat(paste(rep("=", 60), collapse = ""), "\n\n")
  
  # Estatísticas gerais
  cat("ESTATÍSTICAS GERAIS\n")
  cat(paste(rep("-", 40), collapse = ""), "\n")
  cat("Total de poços analisados:", nrow(dados_pocos), "\n")
  cat("Total de bacias:", n_distinct(dados_pocos$bacia), "\n")
  cat("Produção total acumulada:", 
      format(sum(dados_pocos$producao_total_bbl)/1e6, big.mark = ".", nsmall = 2), 
      "MM bbl\n\n")
  
  # Estatísticas por bacia
  stats_bacia <- calcular_estatisticas_bacia(
    dados_pocos, NULL, ajustes_resumo
  )
  
  cat("PRODUÇÃO POR BACIA (Top 5)\n")
  cat(paste(rep("-", 40), collapse = ""), "\n")
  print(head(stats_bacia[, c("bacia", "numero_pocos", "producao_total_mbbl")], 5))
  cat("\n")
  
  # Estatísticas por estágio
  stats_estagio <- calcular_estatisticas_estagio(dados_pocos)
  cat("DISTRIBUIÇÃO POR ESTÁGIO DE DECLÍNIO\n")
  cat(paste(rep("-", 40), collapse = ""), "\n")
  print(stats_estagio)
  cat("\n")
  
  # Estatísticas EUR (Monte Carlo)
  if (!is.null(mc_resumo)) {
    cat("ESTATÍSTICAS EUR (Monte Carlo)\n")
    cat(paste(rep("-", 40), collapse = ""), "\n")
    cat("EUR médio P50:", 
        format(mean(mc_resumo$eur_P50)/1e6, big.mark = ".", nsmall = 3), 
        "MM bbl\n")
    cat("EUR total P50:", 
        format(sum(mc_resumo$eur_P50)/1e6, big.mark = ".", nsmall = 2), 
        "MM bbl\n\n")
  }
  
  cat(paste(rep("=", 60), collapse = ""), "\n")
}

cat("✓ Funções de análise regional carregadas!\n")
