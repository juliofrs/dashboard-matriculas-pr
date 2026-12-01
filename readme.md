# 📊 Educação Básica em Dados | Paraná

![R](https://img.shields.io/badge/R-4.3%2B-276DC3?style=for-the-badge&logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/R%20Shiny-Interactive%20Dashboard-14532D?style=for-the-badge&logo=rstudio&logoColor=white)
![Bootstrap 5](https://img.shields.io/badge/bslib-Bootstrap%205-228B52?style=for-the-badge&logo=bootstrap&logoColor=white)
![Status](https://img.shields.io/badge/Deploy-shinyapps.io-success?style=for-the-badge)

Plataforma interativa de inteligência educacional e análise de dados desenvolvida em **R Shiny** para o acompanhamento de matrículas escolares (2016–2025), indicadores demográficos e repasses financeiros do **FUNDEB** (2024–2026) nos **399 municípios do Estado do Paraná**.

🔗 **Acesse a Aplicação Online:** [educacaoprdashboard.shinyapps.io/dashboard-matriculas-pr](https://educacaoprdashboard.shinyapps.io/dashboard-matriculas-pr/)

---

## 🎯 Visão Geral e Objetivos

Os dados oficiais da educação básica costumam estar dispersos em grandes bases administrativas de difícil navegação para gestores públicos, técnicos e pesquisadores. O projeto **Educação Básica em Dados** consolida, harmoniza e disponibiliza essas informações em um ambiente visual limpo e responsivo, permitindo responder a perguntas estratégicas como:

- Qual é a evolução histórica das matrículas no Paraná ao longo da última década (2016–2025) e qual foi o impacto da pandemia na demanda escolar?
- Como se distribui o atendimento entre as redes **Municipal, Estadual, Federal e Privada** em cada recorte territorial?
- Quais são as disparidades regionais considerando as **6 Macrorregiões PPA**, os **32 Núcleos Regionais de Educação (NRE)** e os **399 Municípios**?
- Qual é a relação entre o contingente de estudantes da rede pública e o volume de recursos repassados via **FUNDEB** (2024–2026)?

---

## ✨ Principais Funcionalidades

### 🎛️ Barra Lateral Inteligente e Multisseleção
- **Menus Suspensos Recolhíveis (`bslib::accordion`):** Organização limpa dividida em **Ano**, **Território**, **Recorte Educacional** e **Rede de Ensino**, acompanhada do seletor global de **Formato de Exibição** (*Números Absolutos* vs. *Percentuais*).
- **Filtragem Territorial em Cascata:** A seleção de uma ou mais **Macrorregiões PPA** filtra dinamicamente os **NREs** disponíveis, que por sua vez filtram a lista de **Municípios** com suporte a múltipla escolha.
- **Recorte Pedagógico Mutuamente Exclusivo:** Permite combinar múltiplas **Etapas de Ensino** (*Creche, Pré-escola, Anos Iniciais, Anos Finais, Ensino Médio*) ou múltiplas **Faixas Etárias** (*0 a 3 anos* até *18 anos ou mais*), impedindo sobreposição metodológica entre os dois grupos.
- **Agregação Temporal Dinâmica:** Ao selecionar múltiplos anos simultaneamente, os cartões de KPI exibem tanto a **soma acumulada** quanto a **Média / ano**, enquanto as abas de Ranking, Mapa e Tabela oferecem alternância instantânea entre **Soma (Total)** e **Média por Ano**.

### 📑 Estrutura das 6 Abas Analíticas
1. **Visão Geral:** Painel executivo com 6 cartões de KPI (Total Geral, Rede Pública, Privada, Estadual, Municipal e Federal) e grade visual 2x2 contendo série histórica resumida, distribuição proporcional por rede, Top 10 municípios e minimapa cartográfico.
2. **Ranking de Municípios:** Gráfico de barras horizontais interativo (`plotly`) com destaque visual para o pódio (Top 3), rótulos diretos ao lado de cada barra e alternância entre Top 15 estadual ou Top 20 regional.
3. **Evolução Histórica:** Série temporal comparativa (2016–2025) que mantém a curva total do **Paraná** como linha de base e sobrepõe individualmente cada PPA, NRE ou Município selecionado, com rótulos formatados no padrão brasileiro.
4. **Mapa Interativo:** Mapa coroplético municipal (`leaflet`) com ajuste automático de enquadramento territorial, troca de camadas base (*Cinza Minimalista Esri*, *Topográfico* e *OpenStreetMap*) e *tooltips* informativos em HTML.
5. **Tabela Detalhada:** Grade analítica (`DT`) com linha totalizadora fixa no cabeçalho adaptada ao recorte ativo, busca instantânea, ordenação por colunas e integração com estimativas populacionais do IBGE.
6. **Financiamento (FUNDEB):** Módulo isolado dedicado à análise de receitas, repasses anuais e indicadores financeiros por aluno da rede pública (2024–2026).

---

## 🏗️ Arquitetura do Projeto

A aplicação segue uma arquitetura modular em R, separando o motor de cálculo estatístico, os componentes visuais do *Design System* e os módulos independentes de financiamento:

```text
dashboard-matriculas-pr/
├── app.R                       # Orquestrador principal (UI, Server, reatividade e deploy)
├── R/
│   ├── funcoes_calculo.R       # Motor estatístico, formatação ABNT e regras de agregação
│   ├── componentes_ui.R        # Design System, CSS customizado, KPIs e gráficos Plotly
│   ├── funcoes_fundeb.R        # Tratamento e indicadores da base financeira FUNDEB
│   └── modulo_fundeb.R         # Shiny Module isolado (fundeb_ui / fundeb_server)
├── dados_educacionais.xlsx     # Base consolidada de matrículas (INEP) e população (IBGE)
├── Fundeb.xlsx                 # Base de transferências financeiras do FUNDEB (2024–2026)
├── mapa_pr_2020.rds            # Malha vetorial sf pré-processada dos 399 municípios (WGS84)
└── www/
    └── logo_seed.png           # Identidade visual institucional (SEED-PR)
```

---

## 🗄️ Fontes de Dados

| Base de Dados | Fonte Oficial | Cobertura | Chave de Integração |
| :--- | :--- | :--- | :--- |
| **Matrículas da Educação Básica** | Censo Escolar — INEP / MEC | 2016 – 2025 | Código IBGE (7 dígitos) |
| **Estimativa Populacional** | IBGE | 2024 | Código IBGE (7 dígitos) |
| **Repasses Financeiros** | FUNDEB — FNDE / MEC | 2024 – 2026 | Código IBGE / Município |
| **Malha Cartográfica Municipal** | IBGE via pacote `geobr` | 399 Municípios (PR) | `code_muni` (`EPSG:4326`) |

---

## 🛠️ Stack Tecnológica e Pacotes R

- **Interface & Framework Web:** `shiny`, `bslib` (Bootstrap 5), `htmltools`, `base64enc`
- **Manipulação & Limpeza de Dados:** `dplyr`, `tidyr`, `readxl`, `janitor`, `scales`
- **Visualização & Cartografia:** `plotly`, `leaflet`, `sf`, `DT`

---

## 🚀 Como Executar Localmente

1. **Clone o repositório:**
   ```bash
   git clone https://github.com/juliofrs/dashboard-matriculas-pr.git
   cd dashboard-matriculas-pr
   ```

2. **Instale as dependências no R / RStudio:**
   ```r
   install.packages(c(
     "shiny", "bslib", "readxl", "dplyr", "janitor",
     "DT", "tidyr", "ggplot2", "plotly", "scales",
     "leaflet", "sf", "htmltools", "base64enc"
   ))
   ```

3. **Inicie a aplicação:**
   ```r
   shiny::runApp()
   ```

---

## 📐 Diretrizes de Excelência Gráfica

O design visual do painel aplica os princípios de **Edward Tufte** para visualização quantitativa:
- **Maximização da Razão Dados-Tinta (*Data-Ink Ratio*):** Remoção de linhas de grade pesadas, fundos limpos (`#FFFFFF` / `#F5F7F6`) e mapa base minimalista (`Esri.WorldGrayCanvas`).
- **Redução de Ruído Visual (*Chartjunk*):** Uso de rotulagem direta (*direct labeling*) nos gráficos de linha e barras horizontais e supressão de barras de ferramentas flutuantes desnecessárias.
- **Integridade Gráfica:** Eixos iniciando estritamente em zero nos gráficos de barras, paletas monocromáticas perceptualmente uniformes (`ColorBrewer`) e travas lógicas contra dupla contagem entre redes de ensino.

---

## 👤 Autor

**Julio César Souza Freitas**  
Projeto desenvolvido no âmbito da disciplina **CE303 — Visualização de Dados Aplicada** (Departamento de Estatística — UFPR).