# =============================================================================
# Script Principal - Análise de Curvas de Declínio (DCA)
# Autor: Luiz Tiago Wilcke
# =============================================================================

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║   ANÁLISE DE CURVAS DE DECLÍNIO (DCA) - POÇOS BRASILEIROS       ║\n")
cat("║   Autor: Luiz Tiago Wilcke                                       ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")

# --- Configurar diretório de trabalho ---
args <- commandArgs(trailingOnly = FALSE)
script_path <- sub("--file=", "", args[grep("--file=", args)])
if (length(script_path) > 0) {
  diretorio_raiz <- dirname(script_path)
} else {
  diretorio_raiz <- getwd()
}
setwd(diretorio_raiz)

# --- Carregar Módulos ---
cat("► Carregando módulos...\n")

source("R/01_configuracao.R")
source("R/02_dados_simulados.R")
source("R/03_modelos_declinio.R")
source("R/04_analise_probabilistica.R")
source("R/05_visualizacoes.R")
source("R/06_mapa_brasil.R")
source("R/07_analise_regional.R")

cat("\n► Módulos carregados com sucesso!\n\n")

# =============================================================================
# ETAPA 1: Gerar/Carregar Dados
# =============================================================================

cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("ETAPA 1: Geração de Dados Simulados\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

# Os dados já foram gerados no módulo 02_dados_simulados.R
cat(paste0("  ✓ ", nrow(dados$pocos), " poços gerados\n"))
cat(paste0("  ✓ ", nrow(dados$producao), " registros de produção\n"))
cat(paste0("  ✓ ", nrow(dados$bacias), " bacias sedimentares\n\n"))

# =============================================================================
# ETAPA 2: Ajuste dos Modelos de Declínio
# =============================================================================

cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("ETAPA 2: Ajuste de Curvas de Declínio\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

ajustes <- ajustar_todos_pocos(dados$producao, dados$pocos)

cat(paste0("  ✓ ", nrow(ajustes$resumo), " poços ajustados com sucesso\n"))
cat(paste0("  ✓ R² médio: ", round(mean(ajustes$resumo$r_quadrado, na.rm = TRUE), 3), "\n\n"))

# Salvar resumo dos ajustes
write.csv(ajustes$resumo, file.path(diretorio_dados, "ajustes_resumo.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

# =============================================================================
# ETAPA 3: Simulação de Monte Carlo
# =============================================================================

cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("ETAPA 3: Análise Probabilística (Monte Carlo)\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

mc_resultados <- executar_monte_carlo_todos(
  ajustes = ajustes,
  n_simulacoes = 500,
  horizonte = 60
)

cat(paste0("  ✓ ", nrow(mc_resultados$resumo), " poços simulados\n"))
cat(paste0("  ✓ EUR P50 total: ", 
           format(sum(mc_resultados$resumo$eur_P50)/1e6, big.mark = ".", nsmall = 2), 
           " MM bbl\n\n"))

# Salvar resumo Monte Carlo
write.csv(mc_resultados$resumo, file.path(diretorio_dados, "monte_carlo_resumo.csv"), 
          row.names = FALSE, fileEncoding = "UTF-8")

# =============================================================================
# ETAPA 4: Geração de Gráficos
# =============================================================================

cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("ETAPA 4: Geração de Visualizações\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

# Gráficos de declínio
salvar_graficos(dados, ajustes, mc_resultados, diretorio_graficos)

# Gráficos regionais
salvar_graficos_regionais(dados$pocos, ajustes$resumo, diretorio_graficos)

# =============================================================================
# ETAPA 5: Geração de Mapas
# =============================================================================

cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("ETAPA 5: Geração de Mapas Interativos\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

salvar_mapas(dados$pocos, mc_resultados$resumo, diretorio_mapas)

# =============================================================================
# ETAPA 6: Relatório Final
# =============================================================================

cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("ETAPA 6: Relatório Final\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")

gerar_relatorio_resumo(dados$pocos, ajustes$resumo, mc_resultados$resumo)

# =============================================================================
# FINALIZAÇÃO
# =============================================================================

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════╗\n")
cat("║                    ANÁLISE CONCLUÍDA!                            ║\n")
cat("╠══════════════════════════════════════════════════════════════════╣\n")
cat("║  Arquivos gerados:                                               ║\n")
cat("║  • dados/pocos_metadata.csv                                      ║\n")
cat("║  • dados/producao_historica.csv                                  ║\n")
cat("║  • dados/ajustes_resumo.csv                                      ║\n")
cat("║  • dados/monte_carlo_resumo.csv                                  ║\n")
cat("║  • graficos/*.png (curvas de declínio, fan charts, etc.)         ║\n")
cat("║  • mapas/mapa_pocos.html (mapa interativo)                       ║\n")
cat("║  • mapas/mapa_bacias.html                                        ║\n")
cat("╠══════════════════════════════════════════════════════════════════╣\n")
cat("║  Autor: Luiz Tiago Wilcke                                        ║\n")
cat("╚══════════════════════════════════════════════════════════════════╝\n\n")
