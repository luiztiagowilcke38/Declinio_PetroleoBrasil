# =============================================================================
# Análise de Curvas de Declínio (DCA) - Configuração
# Autor: Luiz Tiago Wilcke
# =============================================================================

# --- Instalação e Carregamento de Pacotes ---
pacotes_necessarios <- c(
  "dplyr",
  "ggplot2", 
  "geobr",
  "sf",
  "leaflet",
  "minpack.lm",
  "purrr",
  "tidyr",
  "scales",
  "htmlwidgets",
  "ggthemes",
  "viridis"
)

# Instalar pacotes que não estão instalados
pacotes_faltando <- pacotes_necessarios[!pacotes_necessarios %in% installed.packages()[, "Package"]]
if (length(pacotes_faltando) > 0) {
  install.packages(pacotes_faltando, repos = "https://cloud.r-project.org/", dependencies = TRUE)
}

# Carregar pacotes
invisible(lapply(pacotes_necessarios, library, character.only = TRUE))

# --- Configuração de Diretórios ---
diretorio_raiz <- getwd()

diretorio_dados <- file.path(diretorio_raiz, "dados")
diretorio_graficos <- file.path(diretorio_raiz, "graficos")
diretorio_mapas <- file.path(diretorio_raiz, "mapas")

# Criar diretórios se não existirem
dir.create(diretorio_dados, showWarnings = FALSE, recursive = TRUE)
dir.create(diretorio_graficos, showWarnings = FALSE, recursive = TRUE)
dir.create(diretorio_mapas, showWarnings = FALSE, recursive = TRUE)

# --- Tema Visual para Gráficos ---
tema_dca <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_line(color = "gray90"),
    panel.grid.major = element_line(color = "gray85"),
    strip.text = element_text(face = "bold", size = 11)
  )

# Definir tema padrão
theme_set(tema_dca)

# --- Paleta de Cores ---
cores_modelos <- c(
  "Exponencial" = "#E41A1C",
  "Hiperbólico" = "#377EB8",
  "Harmônico" = "#4DAF4A",
  "Observado" = "#984EA3"
)

cores_declinio <- c(
  "Inicial" = "#2ECC71",
  "Intermediário" = "#F39C12",
  "Avançado" = "#E74C3C",
  "Maduro" = "#8E44AD"
)

# --- Configurações Gerais ---
set.seed(42)  # Para reprodutibilidade
options(scipen = 999)  # Evitar notação científica

cat("✓ Configuração carregada com sucesso!\n")
cat(paste0("  Diretório raiz: ", diretorio_raiz, "\n"))
