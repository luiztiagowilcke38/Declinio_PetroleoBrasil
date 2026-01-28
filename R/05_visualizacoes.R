# =============================================================================
# Visualizações de Curvas de Declínio
# Autor: Luiz Tiago Wilcke
# =============================================================================

# --- Gráfico de Declínio Individual ---

grafico_declinio_poco <- function(poco_id, dados_producao, ajuste, mc_resultado = NULL) {
  
  dados_poco <- dados_producao %>% filter(poco_id == !!poco_id)
  
  # Gerar previsão do modelo ajustado
  t_max <- max(dados_poco$mes)
  t_previsao <- 1:(t_max + 24)  # Adicionar 24 meses de previsão
  
  previsao <- prever_producao(ajuste, t_previsao)
  
  # Dados para plotagem
  dados_plot <- data.frame(
    mes = t_previsao,
    producao_ajustada = previsao$producao_diaria,
    tipo = "Modelo Ajustado"
  )
  
  # Criar gráfico base
  p <- ggplot() +
    geom_point(
      data = dados_poco,
      aes(x = mes, y = producao_diaria_bbl),
      color = cores_modelos["Observado"],
      size = 2,
      alpha = 0.7
    ) +
    geom_line(
      data = dados_plot,
      aes(x = mes, y = producao_ajustada),
      color = cores_modelos[paste0(tools::toTitleCase(ajuste$tipo))],
      linewidth = 1.2
    )
  
  # Adicionar faixas de incerteza se disponível
  if (!is.null(mc_resultado)) {
    dados_incerteza <- mc_resultado$percentis %>%
      filter(mes <= t_max + 24)
    
    p <- p +
      geom_ribbon(
        data = dados_incerteza,
        aes(x = mes, ymin = q_P10, ymax = q_P90),
        fill = "steelblue",
        alpha = 0.2
      ) +
      geom_ribbon(
        data = dados_incerteza,
        aes(x = mes, ymin = q_P10 * 1.3, ymax = q_P90 * 0.7),
        fill = "steelblue",
        alpha = 0.1
      )
  }
  
  # Adicionar linha vertical separando histórico de previsão
  p <- p +
    geom_vline(xintercept = t_max, linetype = "dashed", color = "gray50") +
    annotate("text", x = t_max, y = max(dados_poco$producao_diaria_bbl) * 0.9,
             label = "Previsão →", hjust = -0.1, size = 3, color = "gray40")
  
  # Finalizar gráfico
  p <- p +
    labs(
      title = paste("Curva de Declínio -", poco_id),
      subtitle = paste("Modelo:", tools::toTitleCase(ajuste$tipo),
                       "| R² =", round(ajuste$r_quadrado, 3),
                       "| Di =", round(ajuste$Di, 4)),
      x = "Mês de Produção",
      y = "Produção (bbl/dia)",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(labels = comma) +
    theme(plot.caption = element_text(face = "italic", color = "gray50"))
  
  return(p)
}

# --- Gráfico Comparativo de Modelos ---

grafico_comparativo_modelos <- function(poco_id, dados_producao, ajuste) {
  
  dados_poco <- dados_producao %>% filter(poco_id == !!poco_id)
  t <- 1:max(dados_poco$mes)
  
  # Obter todos os modelos ajustados
  todos_modelos <- ajuste$todos_modelos
  
  dados_modelos <- data.frame()
  
  for (nome_modelo in names(todos_modelos)) {
    modelo <- todos_modelos[[nome_modelo]]
    
    if (nome_modelo == "exponencial") {
      q <- modelo_exponencial(t, modelo$qi, modelo$Di)
    } else if (nome_modelo == "harmonico") {
      q <- modelo_harmonico(t, modelo$qi, modelo$Di)
    } else {
      q <- modelo_hiperbolico(t, modelo$qi, modelo$Di, modelo$b)
    }
    
    dados_modelos <- rbind(dados_modelos, data.frame(
      mes = t,
      producao = q,
      modelo = tools::toTitleCase(nome_modelo),
      r_quadrado = modelo$r_quadrado
    ))
  }
  
  p <- ggplot() +
    geom_point(
      data = dados_poco,
      aes(x = mes, y = producao_diaria_bbl),
      color = "gray30",
      size = 2,
      alpha = 0.6
    ) +
    geom_line(
      data = dados_modelos,
      aes(x = mes, y = producao, color = modelo),
      linewidth = 1
    ) +
    scale_color_manual(values = c(
      "Exponencial" = "#E41A1C",
      "Hiperbólico" = "#377EB8",
      "Harmônico" = "#4DAF4A"
    )) +
    labs(
      title = paste("Comparação de Modelos -", poco_id),
      subtitle = "Ajuste dos três modelos de Arps",
      x = "Mês de Produção",
      y = "Produção (bbl/dia)",
      color = "Modelo",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(labels = comma)
  
  return(p)
}

# --- Gráfico de Fan Chart (Incerteza) ---

grafico_fan_chart <- function(poco_id, mc_resultado, horizonte = 60) {
  
  dados <- mc_resultado$percentis %>%
    filter(mes <= horizonte)
  
  p <- ggplot(dados, aes(x = mes)) +
    geom_ribbon(aes(ymin = q_P10 * 0.8, ymax = q_P90 * 1.2), 
                fill = "#3498DB", alpha = 0.15) +
    geom_ribbon(aes(ymin = q_P10, ymax = q_P90), 
                fill = "#3498DB", alpha = 0.25) +
    geom_ribbon(aes(ymin = q_P50 * 0.9, ymax = q_P50 * 1.1), 
                fill = "#3498DB", alpha = 0.35) +
    geom_line(aes(y = q_P50), color = "#2C3E50", linewidth = 1.2) +
    geom_line(aes(y = q_P10), color = "#E74C3C", linetype = "dashed") +
    geom_line(aes(y = q_P90), color = "#27AE60", linetype = "dashed") +
    labs(
      title = paste("Previsão Probabilística -", poco_id),
      subtitle = paste("Monte Carlo:", mc_resultado$n_simulacoes, "simulações"),
      x = "Mês",
      y = "Produção (bbl/dia)",
      caption = "Faixas: P10-P90 | Linha: P50\nAutor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(labels = comma) +
    annotate("text", x = horizonte * 0.9, y = max(dados$q_P90) * 0.95,
             label = "P90", color = "#27AE60", fontface = "bold") +
    annotate("text", x = horizonte * 0.9, y = max(dados$q_P10) * 1.05,
             label = "P10", color = "#E74C3C", fontface = "bold")
  
  return(p)
}

# --- Histograma de EUR ---

grafico_histograma_eur <- function(poco_id, mc_resultado) {
  
  dados <- mc_resultado$params_simulados
  eur_stats <- mc_resultado$eur_stats
  
  p <- ggplot(dados, aes(x = eur / 1000)) +
    geom_histogram(
      bins = 40,
      fill = "#3498DB",
      color = "white",
      alpha = 0.7
    ) +
    geom_vline(xintercept = eur_stats$P10 / 1000, 
               color = "#E74C3C", linewidth = 1, linetype = "dashed") +
    geom_vline(xintercept = eur_stats$P50 / 1000, 
               color = "#2C3E50", linewidth = 1.2) +
    geom_vline(xintercept = eur_stats$P90 / 1000, 
               color = "#27AE60", linewidth = 1, linetype = "dashed") +
    labs(
      title = paste("Distribuição EUR -", poco_id),
      subtitle = paste0("P10: ", round(eur_stats$P10/1000, 1), "k | ",
                        "P50: ", round(eur_stats$P50/1000, 1), "k | ",
                        "P90: ", round(eur_stats$P90/1000, 1), "k bbl"),
      x = "EUR (mil barris)",
      y = "Frequência",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_x_continuous(labels = comma)
  
  return(p)
}

# --- Gráfico de Todos os Poços ---

grafico_todos_pocos <- function(dados_producao, dados_pocos) {
  
  # Juntar com metadados
  dados_plot <- dados_producao %>%
    left_join(dados_pocos %>% select(poco_id, bacia, estagio_declinio), 
              by = "poco_id")
  
  p <- ggplot(dados_plot, aes(x = mes, y = producao_diaria_bbl, 
                               group = poco_id, color = bacia)) +
    geom_line(alpha = 0.5, linewidth = 0.5) +
    scale_color_viridis_d(option = "turbo") +
    labs(
      title = "Curvas de Declínio - Todos os Poços Brasileiros",
      subtitle = paste(length(unique(dados_producao$poco_id)), "poços analisados"),
      x = "Mês de Produção",
      y = "Produção (bbl/dia)",
      color = "Bacia",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(labels = comma) +
    theme(legend.position = "right")
  
  return(p)
}

# --- Gráfico por Bacia ---

grafico_por_bacia <- function(dados_producao, dados_pocos) {
  
  dados_plot <- dados_producao %>%
    left_join(dados_pocos %>% select(poco_id, bacia), by = "poco_id")
  
  p <- ggplot(dados_plot, aes(x = mes, y = producao_diaria_bbl, 
                               group = poco_id)) +
    geom_line(alpha = 0.4, color = "#3498DB") +
    facet_wrap(~ bacia, scales = "free_y", ncol = 3) +
    labs(
      title = "Curvas de Declínio por Bacia Sedimentar",
      x = "Mês de Produção",
      y = "Produção (bbl/dia)",
      caption = "Autor: Luiz Tiago Wilcke"
    ) +
    scale_y_continuous(labels = comma)
  
  return(p)
}

# --- Função para Salvar Todos os Gráficos ---

salvar_graficos <- function(dados, ajustes, mc_resultados, diretorio) {
  
  cat("Gerando e salvando gráficos...\n")
  
  # Gráfico de todos os poços
  p_todos <- grafico_todos_pocos(dados$producao, dados$pocos)
  ggsave(file.path(diretorio, "01_todos_pocos.png"), p_todos, 
         width = 14, height = 8, dpi = 150)
  
  # Gráfico por bacia
  p_bacias <- grafico_por_bacia(dados$producao, dados$pocos)
  ggsave(file.path(diretorio, "02_pocos_por_bacia.png"), p_bacias, 
         width = 14, height = 10, dpi = 150)
  
  # Gráficos individuais (primeiros 12 poços)
  pocos_exemplo <- head(names(ajustes$ajustes), 12)
  
  for (i in seq_along(pocos_exemplo)) {
    poco_id <- pocos_exemplo[i]
    cat(paste0("  Salvando gráficos: ", poco_id, "\r"))
    
    ajuste <- ajustes$ajustes[[poco_id]]
    mc <- mc_resultados$simulacoes[[poco_id]]
    
    # Gráfico de declínio
    p_dec <- grafico_declinio_poco(poco_id, dados$producao, ajuste, mc)
    ggsave(file.path(diretorio, paste0("declinio_", poco_id, ".png")), 
           p_dec, width = 10, height = 6, dpi = 150)
    
    # Gráfico comparativo
    p_comp <- grafico_comparativo_modelos(poco_id, dados$producao, ajuste)
    ggsave(file.path(diretorio, paste0("comparativo_", poco_id, ".png")), 
           p_comp, width = 10, height = 6, dpi = 150)
    
    # Fan chart
    p_fan <- grafico_fan_chart(poco_id, mc)
    ggsave(file.path(diretorio, paste0("fanchart_", poco_id, ".png")), 
           p_fan, width = 10, height = 6, dpi = 150)
    
    # Histograma EUR
    p_eur <- grafico_histograma_eur(poco_id, mc)
    ggsave(file.path(diretorio, paste0("eur_", poco_id, ".png")), 
           p_eur, width = 8, height = 6, dpi = 150)
  }
  
  cat("\n✓ Gráficos salvos em:", diretorio, "\n")
}

cat("✓ Funções de visualização carregadas!\n")
