# =============================================================================
# Mapa Interativo do Brasil - Visualização de Poços
# Autor: Luiz Tiago Wilcke
# =============================================================================

# --- Função para Criar Mapa de Poços ---

criar_mapa_brasil <- function(dados_pocos, mc_resumo = NULL) {
  
  cat("Gerando mapa interativo do Brasil...\n")
  
  # Combinar com resultados Monte Carlo se disponível
  if (!is.null(mc_resumo)) {
    dados_mapa <- dados_pocos %>%
      left_join(mc_resumo, by = "poco_id")
  } else {
    dados_mapa <- dados_pocos
  }
  
  # Definir cores por estágio de declínio
  paleta_declinio <- colorFactor(
    palette = c("#2ECC71", "#F39C12", "#E74C3C", "#8E44AD"),
    domain = c("Inicial", "Intermediário", "Avançado", "Maduro")
  )
  
  # Definir tamanho do círculo baseado na produção
  dados_mapa$tamanho_circulo <- scales::rescale(
    dados_mapa$producao_total_bbl,
    to = c(5, 20)
  )
  
  # Criar popup HTML
  criar_popup <- function(row) {
    eur_info <- ""
    if (!is.null(mc_resumo) && "eur_P50" %in% names(dados_mapa)) {
      eur_info <- paste0(
        "<b>EUR P50:</b> ", format(round(row$eur_P50/1000, 1), big.mark = "."), " mil bbl<br>",
        "<b>EUR P10-P90:</b> ", format(round(row$eur_P10/1000, 1), big.mark = "."), 
        " - ", format(round(row$eur_P90/1000, 1), big.mark = "."), " mil bbl<br>"
      )
    }
    
    paste0(
      "<div style='font-family: Arial; min-width: 200px;'>",
      "<h4 style='margin: 0; color: #2C3E50;'>", row$nome_poco, "</h4>",
      "<hr style='margin: 5px 0;'>",
      "<b>Bacia:</b> ", row$bacia, "<br>",
      "<b>Estado:</b> ", row$estado, "<br>",
      "<b>Ambiente:</b> ", row$tipo_ambiente, "<br>",
      "<b>Estágio:</b> <span style='color:", 
        paleta_declinio(row$estagio_declinio), ";font-weight:bold;'>",
        row$estagio_declinio, "</span><br>",
      "<hr style='margin: 5px 0;'>",
      "<b>qi:</b> ", round(row$qi_bbl_dia, 1), " bbl/dia<br>",
      "<b>Di:</b> ", round(row$Di_mensal * 100, 2), "% ao mês<br>",
      "<b>b:</b> ", row$b_parametro, "<br>",
      "<b>Modelo:</b> ", row$tipo_modelo, "<br>",
      "<hr style='margin: 5px 0;'>",
      "<b>Produção Total:</b> ", format(round(row$producao_total_bbl/1000, 1), big.mark = "."), " mil bbl<br>",
      "<b>Produção Atual:</b> ", round(row$producao_atual_diaria, 1), " bbl/dia<br>",
      eur_info,
      "</div>"
    )
  }
  
  # Criar mapa base
  mapa <- leaflet(dados_mapa) %>%
    # Adicionar tiles de fundo
    addProviderTiles(providers$CartoDB.Positron, group = "Claro") %>%
    addProviderTiles(providers$CartoDB.DarkMatter, group = "Escuro") %>%
    addProviderTiles(providers$Esri.WorldImagery, group = "Satélite") %>%
    addProviderTiles(providers$OpenTopoMap, group = "Topográfico") %>%
    
    # Definir visualização inicial (Brasil)
    setView(lng = -50, lat = -15, zoom = 4)
  
  # Adicionar limites do Brasil
  tryCatch({
    brasil <- geobr::read_country(showProgress = FALSE)
    mapa <- mapa %>%
      addPolygons(
        data = brasil,
        fillColor = "transparent",
        color = "#2C3E50",
        weight = 2,
        opacity = 0.8,
        group = "Limites Brasil"
      )
  }, error = function(e) {
    cat("  Aviso: Não foi possível carregar limites do Brasil\n")
  })
  
  # Adicionar limites dos estados
  tryCatch({
    estados <- geobr::read_state(showProgress = FALSE)
    mapa <- mapa %>%
      addPolygons(
        data = estados,
        fillColor = "transparent",
        color = "#7F8C8D",
        weight = 1,
        opacity = 0.5,
        group = "Estados"
      )
  }, error = function(e) {
    cat("  Aviso: Não foi possível carregar limites dos estados\n")
  })
  
  # Adicionar marcadores dos poços
  for (i in 1:nrow(dados_mapa)) {
    row <- dados_mapa[i, ]
    
    mapa <- mapa %>%
      addCircleMarkers(
        lng = row$longitude,
        lat = row$latitude,
        radius = row$tamanho_circulo,
        color = "#2C3E50",
        weight = 1,
        fillColor = paleta_declinio(row$estagio_declinio),
        fillOpacity = 0.7,
        popup = criar_popup(row),
        label = row$nome_poco,
        group = row$estagio_declinio
      )
  }
  
  # Adicionar legenda
  mapa <- mapa %>%
    addLegend(
      position = "bottomright",
      pal = paleta_declinio,
      values = ~estagio_declinio,
      title = "Estágio de Declínio",
      opacity = 0.8
    )
  
  # Adicionar controles de camadas
  mapa <- mapa %>%
    addLayersControl(
      baseGroups = c("Claro", "Escuro", "Satélite", "Topográfico"),
      overlayGroups = c("Limites Brasil", "Estados", 
                        "Inicial", "Intermediário", "Avançado", "Maduro"),
      options = layersControlOptions(collapsed = FALSE)
    )
  
  # Adicionar título
  mapa <- mapa %>%
    addControl(
      html = "<div style='background: white; padding: 10px; border-radius: 5px; 
                          box-shadow: 0 2px 5px rgba(0,0,0,0.2);'>
                <h3 style='margin: 0; color: #2C3E50;'>
                  🛢️ Poços de Petróleo - Brasil
                </h3>
                <p style='margin: 5px 0 0 0; font-size: 12px; color: #7F8C8D;'>
                  Análise de Curvas de Declínio (DCA)<br>
                  Autor: Luiz Tiago Wilcke
                </p>
              </div>",
      position = "topright"
    )
  
  # Adicionar mini mapa
  mapa <- mapa %>%
    addMiniMap(
      tiles = providers$CartoDB.Positron,
      toggleDisplay = TRUE,
      position = "bottomleft"
    )
  
  return(mapa)
}

# --- Função para Criar Mapa por Bacia ---

criar_mapa_por_bacia <- function(dados_pocos, dados_bacias) {
  
  # Calcular estatísticas por bacia
  stats_bacia <- dados_pocos %>%
    group_by(bacia) %>%
    summarise(
      n_pocos = n(),
      producao_total = sum(producao_total_bbl, na.rm = TRUE),
      producao_media = mean(producao_media_diaria, na.rm = TRUE),
      lat = mean(latitude),
      lon = mean(longitude),
      .groups = "drop"
    )
  
  # Paleta de cores
  paleta_producao <- colorNumeric(
    palette = "YlOrRd",
    domain = stats_bacia$producao_total
  )
  
  mapa <- leaflet() %>%
    addProviderTiles(providers$CartoDB.Positron) %>%
    setView(lng = -50, lat = -15, zoom = 4)
  
  # Adicionar círculos das bacias
  for (i in 1:nrow(stats_bacia)) {
    row <- stats_bacia[i, ]
    
    popup_html <- paste0(
      "<div style='font-family: Arial;'>",
      "<h4>", row$bacia, "</h4>",
      "<b>Poços:</b> ", row$n_pocos, "<br>",
      "<b>Produção Total:</b> ", format(round(row$producao_total/1e6, 2), big.mark = "."), " MM bbl<br>",
      "<b>Média Diária:</b> ", round(row$producao_media, 1), " bbl/dia",
      "</div>"
    )
    
    mapa <- mapa %>%
      addCircleMarkers(
        lng = row$lon,
        lat = row$lat,
        radius = sqrt(row$n_pocos) * 5,
        color = "#2C3E50",
        weight = 2,
        fillColor = paleta_producao(row$producao_total),
        fillOpacity = 0.7,
        popup = popup_html,
        label = paste(row$bacia, "-", row$n_pocos, "poços")
      )
  }
  
  mapa <- mapa %>%
    addLegend(
      position = "bottomright",
      pal = paleta_producao,
      values = stats_bacia$producao_total,
      title = "Produção Total (bbl)",
      labFormat = labelFormat(big.mark = ".")
    )
  
  return(mapa)
}

# --- Salvar Mapas ---

salvar_mapas <- function(dados_pocos, mc_resumo, diretorio) {
  
  # Mapa principal
  mapa_principal <- criar_mapa_brasil(dados_pocos, mc_resumo)
  saveWidget(mapa_principal, 
             file.path(diretorio, "mapa_pocos.html"),
             selfcontained = TRUE,
             title = "Mapa de Poços - Brasil | DCA")
  
  # Mapa por bacia
  mapa_bacias <- criar_mapa_por_bacia(dados_pocos, NULL)
  saveWidget(mapa_bacias, 
             file.path(diretorio, "mapa_bacias.html"),
             selfcontained = TRUE,
             title = "Mapa por Bacia - Brasil | DCA")
  
  cat("✓ Mapas salvos em:", diretorio, "\n")
}

cat("✓ Funções de mapeamento carregadas!\n")
