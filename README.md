# 🛢️ Análise de Curvas de Declínio (DCA) - Poços de Petróleo Brasileiros

[![R](https://img.shields.io/badge/R-276DC3?style=for-the-badge&logo=r&logoColor=white)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg?style=for-the-badge)](https://opensource.org/licenses/MIT)

**Autor:** Luiz Tiago Wilcke

---

## 📋 Descrição

Este projeto implementa uma análise completa de **Curvas de Declínio (DCA - Decline Curve Analysis)** para poços de petróleo brasileiros utilizando **modelos probabilísticos** e **simulação de Monte Carlo**.

### Funcionalidades

- ✅ Modelos de Arps (Exponencial, Hiperbólico, Harmônico)
- ✅ Seleção automática do melhor modelo
- ✅ Simulação de Monte Carlo para estimativa probabilística
- ✅ Intervalos de confiança P10, P50 e P90
- ✅ Mapa interativo do Brasil com localização dos poços
- ✅ Múltiplos gráficos de declínio e análise regional

---

## 📐 Modelos Matemáticos

### Equação Geral de Arps

Os modelos de declínio de Arps são baseados na equação fundamental:

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;q(t)=\frac{q_i}{(1&plus;b\cdot&space;D_i\cdot&space;t)^{1/b}}" title="Equação Geral de Arps"/>
</p>

Onde:
- **q(t)** = taxa de produção no tempo t (bbl/dia)
- **q<sub>i</sub>** = taxa inicial de produção (bbl/dia)
- **D<sub>i</sub>** = taxa inicial de declínio (1/mês)
- **b** = parâmetro de curvatura (adimensional)

---

### Modelo Exponencial (b = 0)

**Taxa de Produção:**

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;q(t)=q_i\cdot&space;e^{-D_i\cdot&space;t}" title="Modelo Exponencial"/>
</p>

**Produção Acumulada:**

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;N_p=\frac{q_i}{D_i}(1-e^{-D_i\cdot&space;t})" title="Produção Acumulada Exponencial"/>
</p>

---

### Modelo Hiperbólico (0 < b < 1)

**Taxa de Produção:**

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;q(t)=\frac{q_i}{(1&plus;b\cdot&space;D_i\cdot&space;t)^{1/b}}" title="Modelo Hiperbólico"/>
</p>

**Produção Acumulada:**

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;N_p=\frac{q_i}{(1-b)D_i}\left[1-(1&plus;bD_it)^{1-1/b}\right]" title="Produção Acumulada Hiperbólico"/>
</p>

---

### Modelo Harmônico (b = 1)

**Taxa de Produção:**

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;q(t)=\frac{q_i}{1&plus;D_i\cdot&space;t}" title="Modelo Harmônico"/>
</p>

**Produção Acumulada:**

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;N_p=\frac{q_i}{D_i}\ln(1&plus;D_i\cdot&space;t)" title="Produção Acumulada Harmônico"/>
</p>

---

### Tabela Resumo dos Modelos

| Modelo | Parâmetro b | Característica |
|--------|-------------|----------------|
| **Exponencial** | b = 0 | Declínio constante, reservatórios de baixa permeabilidade |
| **Hiperbólico** | 0 < b < 1 | Declínio variável, mais comum na prática |
| **Harmônico** | b = 1 | Declínio mais lento, reservatórios de alta permeabilidade |

---

### Taxa de Declínio

A taxa de declínio nominal é definida como:

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;D=-\frac{1}{q}\frac{dq}{dt}" title="Taxa de Declínio"/>
</p>

Para o modelo hiperbólico, a taxa de declínio varia com o tempo:

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;D(t)=\frac{D_i}{1&plus;b\cdot&space;D_i\cdot&space;t}" title="Taxa de Declínio Hiperbólico"/>
</p>

---

### EUR (Estimated Ultimate Recovery)

A reserva última recuperável é calculada como:

<p align="center">
  <img src="https://latex.codecogs.com/svg.image?\large&space;EUR=\frac{q_i}{D_i(1-b)}\quad\text{para}\quad&space;b<1" title="EUR"/>
</p>

---

## 📊 Simulação de Monte Carlo

O projeto utiliza simulação de Monte Carlo para quantificar incertezas nos parâmetros:

**Parâmetros incertos:**
| Parâmetro | Incerteza | Distribuição |
|-----------|-----------|--------------|
| q<sub>i</sub> | ±10% | Log-normal |
| D<sub>i</sub> | ±15% | Log-normal |
| b | ±20% | Normal truncada |

**Saídas probabilísticas:**
- **P10**: valor pessimista (10% de probabilidade de ser menor)
- **P50**: valor mais provável (mediana)
- **P90**: valor otimista (90% de probabilidade de ser menor)

---

## 🗺️ Bacias Sedimentares

O projeto inclui dados de poços das principais bacias sedimentares brasileiras:

| Bacia | Estado | Ambiente | Produção Típica |
|-------|--------|----------|-----------------|
| Campos | RJ | Offshore | Alta |
| Santos | SP | Offshore | Alta |
| Potiguar | RN | Onshore/Offshore | Média |
| Sergipe-Alagoas | SE | Onshore/Offshore | Média |
| Recôncavo | BA | Onshore | Média |
| Solimões | AM | Onshore | Baixa |
| Espírito Santo | ES | Offshore | Média |
| Ceará | CE | Offshore | Baixa |

---

## 📁 Estrutura do Projeto

```
Declinio_PetroleoBrasil/
├── R/
│   ├── 01_configuracao.R          # Pacotes e configurações
│   ├── 02_dados_simulados.R       # Geração de dados
│   ├── 03_modelos_declinio.R      # Modelos de Arps
│   ├── 04_analise_probabilistica.R # Monte Carlo
│   ├── 05_visualizacoes.R         # Gráficos
│   ├── 06_mapa_brasil.R           # Mapa interativo
│   └── 07_analise_regional.R      # Análise por bacia
├── dados/
│   ├── pocos_metadata.csv         # Metadados dos poços
│   ├── producao_historica.csv     # Histórico de produção
│   ├── ajustes_resumo.csv         # Parâmetros ajustados
│   └── monte_carlo_resumo.csv     # Resultados EUR
├── graficos/
│   └── *.png                      # Gráficos gerados
├── mapas/
│   ├── mapa_pocos.html            # Mapa interativo
│   └── mapa_bacias.html           # Mapa por bacia
├── main.R                         # Script principal
└── README.md
```

---

## 🚀 Instalação e Execução

### Pré-requisitos

- **R** versão 4.0 ou superior
- **RStudio** (recomendado)

### Pacotes Necessários

```r
install.packages(c(
  "dplyr", "ggplot2", "geobr", "sf", "leaflet",
  "minpack.lm", "purrr", "tidyr", "scales",
  "htmlwidgets", "ggthemes", "viridis"
))
```

### Executar Análise

```r
source("main.R")
```

Ou via terminal:

```bash
Rscript main.R
```

---

## 📈 Saídas

### Gráficos Gerados

| Tipo | Descrição |
|------|-----------|
| Curvas de Declínio | Modelo ajustado com previsão por poço |
| Comparação de Modelos | Exponencial vs Hiperbólico vs Harmônico |
| Fan Charts | Faixas de incerteza P10-P50-P90 |
| Distribuição EUR | Histogramas de reservas estimadas |
| Análise Regional | Estatísticas por bacia sedimentar |

### Mapas Interativos

- **mapa_pocos.html**: Todos os poços coloridos por estágio de declínio
- **mapa_bacias.html**: Resumo por bacia sedimentar

---

## 🎨 Estágios de Declínio

| Estágio | Taxa de Declínio | Cor |
|---------|------------------|-----|
| 🟢 Inicial | < 2% ao mês | Verde |
| 🟡 Intermediário | 2-5% ao mês | Amarelo |
| 🔴 Avançado | 5-10% ao mês | Vermelho |
| 🟣 Maduro | > 10% ao mês | Roxo |

---

## 📚 Referências

1. Arps, J.J. (1945). *Analysis of Decline Curves*. Transactions of the AIME, 160(01), 228-247.
2. Fetkovich, M.J. (1980). *Decline Curve Analysis Using Type Curves*. Journal of Petroleum Technology.
3. ANP - Agência Nacional do Petróleo, Gás Natural e Biocombustíveis.

---

## 📄 Licença

Este projeto está licenciado sob a Licença MIT.

---

## 👤 Autor

**Luiz Tiago Wilcke**

---

*Desenvolvido com R para análise de engenharia de reservatórios.*
