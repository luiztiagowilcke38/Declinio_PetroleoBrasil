# =============================================================================
# Geração de Dados Simulados de Poços Brasileiros
# Autor: Luiz Tiago Wilcke
# =============================================================================

# --- Definição das Bacias Sedimentares Brasileiras ---
bacias_info <- data.frame(
  bacia = c("Campos", "Santos", "Potiguar", "Sergipe-Alagoas", 
            "Recôncavo", "Solimões", "Espírito Santo", "Ceará"),
  estado = c("RJ", "SP", "RN", "SE", "BA", "AM", "ES", "CE"),
  lat_centro = c(-22.5, -25.0, -5.0, -10.5, -12.5, -4.0, -19.5, -3.5),
  lon_centro = c(-40.5, -44.0, -36.5, -36.5, -39.0, -65.0, -39.5, -38.5),
  tipo = c("Offshore", "Offshore", "Onshore/Offshore", "Onshore/Offshore",
           "Onshore", "Onshore", "Offshore", "Offshore"),
  producao_tipica = c(800, 600, 200, 150, 100, 80, 120, 90),
  stringsAsFactors = FALSE
)

# --- Função para Gerar Histórico de Produção ---
gerar_historico_producao <- function(
    poco_id,
    qi,           # Taxa inicial (bbl/dia)
    Di,           # Taxa de declínio inicial
    b,            # Parâmetro de curvatura
    meses_producao,
    ruido = 0.05
) {
  t <- 1:meses_producao
  
  # Calcular produção teórica (modelo de Arps)
  if (b == 0) {
    # Modelo Exponencial
    q_teorico <- qi * exp(-Di * t)
  } else if (b == 1) {
    # Modelo Harmônico
    q_teorico <- qi / (1 + Di * t)
  } else {
    # Modelo Hiperbólico
    q_teorico <- qi / ((1 + b * Di * t)^(1/b))
  }
  
  # Adicionar ruído aleatório
  q_observado <- q_teorico * (1 + rnorm(length(t), 0, ruido))
  q_observado <- pmax(q_observado, 0)  # Garantir valores não negativos
  
  data.frame(
    poco_id = poco_id,
    mes = t,
    producao_diaria_bbl = round(q_observado, 2),
    producao_mensal_bbl = round(q_observado * 30, 2)
  )
}

# --- Gerar Dados de Poços ---
gerar_dados_pocos <- function(n_pocos = 60) {
  
  set.seed(42)
  
  # Distribuir poços entre bacias
  pocos_por_bacia <- ceiling(n_pocos / nrow(bacias_info))
  
  lista_pocos <- list()
  lista_producao <- list()
  poco_contador <- 1
  
  for (i in 1:nrow(bacias_info)) {
    bacia <- bacias_info[i, ]
    n_pocos_bacia <- sample(3:10, 1)  # Variação no número de poços por bacia
    
    for (j in 1:n_pocos_bacia) {
      # Gerar ID único do poço
      poco_id <- sprintf("%s-%03d", substr(bacia$bacia, 1, 3), poco_contador)
      
      # Parâmetros do poço (com variação)
      qi <- bacia$producao_tipica * runif(1, 0.5, 2.0)  # Taxa inicial
      Di <- runif(1, 0.01, 0.08)  # Taxa de declínio (1-8% ao mês)
      b <- sample(c(0, runif(1, 0.3, 0.7), 1), 1, prob = c(0.3, 0.5, 0.2))
      meses <- sample(24:120, 1)  # 2 a 10 anos de produção
      
      # Tipo de modelo baseado em b
      tipo_modelo <- ifelse(b == 0, "Exponencial",
                            ifelse(b == 1, "Harmônico", "Hiperbólico"))
      
      # Coordenadas com variação
      lat <- bacia$lat_centro + rnorm(1, 0, 0.5)
      lon <- bacia$lon_centro + rnorm(1, 0, 0.5)
      
      # Determinar estágio de declínio
      taxa_declinio_atual <- Di * (1 + b * Di * meses)^(1 + 1/max(b, 0.01))
      estagio <- cut(
        taxa_declinio_atual,
        breaks = c(0, 0.02, 0.05, 0.1, Inf),
        labels = c("Inicial", "Intermediário", "Avançado", "Maduro"),
        include.lowest = TRUE
      )
      
      # Metadados do poço
      lista_pocos[[poco_contador]] <- data.frame(
        poco_id = poco_id,
        nome_poco = paste0("Poço ", poco_id),
        bacia = bacia$bacia,
        estado = bacia$estado,
        tipo_ambiente = bacia$tipo,
        latitude = round(lat, 4),
        longitude = round(lon, 4),
        data_inicio = as.Date("2015-01-01") + sample(0:1825, 1),
        qi_bbl_dia = round(qi, 2),
        Di_mensal = round(Di, 4),
        b_parametro = round(b, 2),
        tipo_modelo = tipo_modelo,
        meses_producao = meses,
        estagio_declinio = as.character(estagio),
        stringsAsFactors = FALSE
      )
      
      # Histórico de produção
      lista_producao[[poco_contador]] <- gerar_historico_producao(
        poco_id = poco_id,
        qi = qi,
        Di = Di,
        b = b,
        meses_producao = meses
      )
      
      poco_contador <- poco_contador + 1
    }
  }
  
  # Combinar dados
  dados_pocos <- do.call(rbind, lista_pocos)
  dados_producao <- do.call(rbind, lista_producao)
  
  # Calcular estatísticas agregadas
  estatisticas_poco <- dados_producao %>%
    group_by(poco_id) %>%
    summarise(
      producao_total_bbl = sum(producao_mensal_bbl),
      producao_media_diaria = mean(producao_diaria_bbl),
      producao_atual_diaria = last(producao_diaria_bbl),
      producao_maxima_diaria = max(producao_diaria_bbl),
      .groups = "drop"
    )
  
  dados_pocos <- dados_pocos %>%
    left_join(estatisticas_poco, by = "poco_id")
  
  list(
    pocos = dados_pocos,
    producao = dados_producao,
    bacias = bacias_info
  )
}

# --- Executar Geração de Dados ---
cat("Gerando dados simulados de poços brasileiros...\n")
dados <- gerar_dados_pocos(60)

# Salvar dados
write.csv(dados$pocos, file.path(diretorio_dados, "pocos_metadata.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(dados$producao, file.path(diretorio_dados, "producao_historica.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")
write.csv(dados$bacias, file.path(diretorio_dados, "bacias_info.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

cat(paste0("✓ ", nrow(dados$pocos), " poços gerados com sucesso!\n"))
cat(paste0("✓ ", nrow(dados$producao), " registros de produção gerados!\n"))
cat(paste0("✓ Dados salvos em: ", diretorio_dados, "\n"))
