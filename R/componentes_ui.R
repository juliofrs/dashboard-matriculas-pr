# =============================================================================
# R/componentes_ui.R: DESIGN SYSTEM, ESTILOS, KPIS E VISUALIZAÇÃO INTERATIVA
# =============================================================================

suppressPackageStartupMessages({
  library(htmltools)
  library(plotly)
  library(leaflet)
  library(scales)
})

# Folha de Estilos Customizada (Tokens do Design System)
estilos_customizados <- function() {
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap');
      
      :root {
        --pr-green-dark: #14532D;
        --pr-green-main: #228B52;
        --pr-green-light: #E8F3EC;
        --bg-canvas: #F5F7F6;
        --bg-surface: #FFFFFF;
        --text-primary: #26332C;
        --text-secondary: #64748B;
        --border-subtle: #E2E8F0;
        --accent-blue: #0284C7;
        --accent-teal: #0D9488;
        --accent-amber: #D97706;
        --accent-indigo: #6366F1;
      }
      
      body, .navbar, .card, .btn, .form-control, .selectize-input {
        font-family: 'Inter', -apple-system, BlinkMacSystemFont, sans-serif !important;
      }
      
      body {
        background-color: var(--bg-canvas) !important;
        color: var(--text-primary) !important;
        overflow-y: auto !important;
      }
      
      .navbar {
      background-color: var(--pr-green-dark) !important;
      border-bottom: 2px solid var(--pr-green-main);
      box-shadow: 0 2px 4px rgba(0,0,0,0.08);
      padding-top: 0.5rem;
      padding-bottom: 0.5rem;
    }

    .navbar > .container-fluid {
      display: flex;
      align-items: center;
    }

    .navbar .navbar-brand {
      color: #FFFFFF !important;
      font-weight: 700;
      letter-spacing: -0.02em;
      font-size: 1.18rem;
      margin-left: 0.5rem;
      padding-top: 0;
      padding-bottom: 0;
      display: flex;
      align-items: center;
    }

    /* Barra de navegação ocupa largura total mantendo itens alinhados ao centro */
    .navbar .navbar-nav {
      width: 100%;
      align-items: center;
      gap: 0;
      background: transparent !important;
      border: none !important;
      padding: 0;
    }

    /* Caixa segmentada envolve APENAS os 6 itens de aba (2º ao 7º filho de .navbar-nav) */
    .navbar .navbar-nav > .nav-item:nth-child(n+2):nth-child(-n+7) {
      background-color: rgba(0, 0, 0, 0.22);
      padding: 4px 3px;
      border-top: 1px solid rgba(255, 255, 255, 0.14);
      border-bottom: 1px solid rgba(255, 255, 255, 0.14);
      position: relative;
    }

    /* Borda esquerda arredondada na primeira aba (Visão Geral) */
    .navbar .navbar-nav > .nav-item:nth-child(2) {
      padding-left: 5px;
      border-left: 1px solid rgba(255, 255, 255, 0.14);
      border-top-left-radius: 9px;
      border-bottom-left-radius: 9px;
    }

    /* Borda direita arredondada na última aba (Financiamento FUNDEB) */
    .navbar .navbar-nav > .nav-item:nth-child(7) {
      padding-right: 5px;
      border-right: 1px solid rgba(255, 255, 255, 0.14);
      border-top-right-radius: 9px;
      border-bottom-right-radius: 9px;
    }

    /* Divisória vertical sutil entre cada aba */
    .navbar .navbar-nav > .nav-item:nth-child(n+2):nth-child(-n+6)::after {
      content: '';
      position: absolute;
      right: 0;
      top: 22%;
      height: 56%;
      width: 1px;
      background-color: rgba(255, 255, 255, 0.18);
    }

    /* Estilo de botão para cada aba */
    .navbar .nav-link {
      color: #D1FAE5 !important;
      font-weight: 500;
      font-size: 0.88rem;
      padding: 0.42rem 0.85rem !important;
      border-radius: 6px;
      border: 1px solid transparent;
      transition: all 0.18s ease;
      white-space: nowrap;
    }

    .navbar .nav-link:hover {
      color: #FFFFFF !important;
      background-color: rgba(255, 255, 255, 0.10);
      border-color: rgba(255, 255, 255, 0.16);
    }

    /* Estado de botão pressionado na aba selecionada */
    .navbar .nav-link.active,
    .navbar .nav-item .nav-link.active {
      color: #FFFFFF !important;
      font-weight: 600;
      background-color: #0B351C !important;
      border: 1px solid rgba(167, 243, 208, 0.45) !important;
      box-shadow: inset 0 2px 4px rgba(0, 0, 0, 0.45), 0 1px 0 rgba(255, 255, 255, 0.12);
      transform: translateY(1px);
    }

    /* Remove o sublinhado padrão do tema flatly na aba ativa */
    .navbar .nav-link.active::after,
    .navbar .nav-link::before {
      display: none !important;
    }

    /* Logotipo SEED-PR livre fora da caixa das abas, maior e com margem da borda direita */
    .seed-logo-right {
      display: flex;
      align-items: center;
      background: transparent;
      padding: 2px 4px;
      margin-right: 1.5rem;
    }

    .seed-logo-right img {
      height: 68px;
      width: auto !important;
      max-width: none !important;
      display: block;
      object-fit: contain;
    }

    @media (max-width: 991px) {
      .navbar .navbar-nav {
        align-items: flex-start;
        margin-top: 8px;
      }
      .navbar .navbar-nav > .nav-item:nth-child(n+2):nth-child(-n+7) {
        background-color: transparent;
        border: none;
        padding: 2px 0;
      }
      .navbar .navbar-nav > .nav-item::after {
        display: none !important;
      }
      .seed-logo-right {
        margin-top: 10px;
        margin-right: 0;
        width: fit-content;
      }
      .seed-logo-right img {
        height: 52px;
      }
    }
      
      /* Previne compressão vertical de cards e layouts em páginas com rolagem */
      .bslib-page-navbar .tab-content,
      .bslib-page-navbar .tab-pane {
        height: auto !important;
        min-height: calc(100vh - 70px);
        overflow: visible !important;
      }
      
      .bslib-grid {
        height: auto !important;
      }
      
      .card, .bslib-card {
        background: var(--bg-surface);
        border: 1px solid var(--border-subtle);
        border-radius: 10px;
        box-shadow: 0 1px 3px rgba(20, 83, 45, 0.05);
        margin-bottom: 1rem;
        height: auto !important;
        max-height: none !important;
        flex: none !important;
        overflow: visible !important;
      }
      
      .card-header {
        background-color: #FAFCFB;
        border-bottom: 1px solid var(--border-subtle);
        font-weight: 600;
        font-size: 0.92rem;
        color: var(--text-primary);
        padding: 0.75rem 1.1rem;
      }
      
      .card-header .form-group,
      .card-header .shiny-input-container {
        margin-bottom: 0 !important;
      }
      
      .card-body, .bslib-card .card-body {
        height: auto !important;
        max-height: none !important;
        flex: none !important;
        overflow: visible !important;
      }
      
        .datatables, .dataTables_wrapper {
        height: auto !important;
        overflow: visible !important;
      }
      
      /* Componente: Card de KPI Executivo */
      .kpi-container {
        padding: 0.95rem 1.1rem;
        background: #FFFFFF;
        border: 1px solid var(--border-subtle);
        border-radius: 10px;
        border-left: 4px solid var(--pr-green-main);
        box-shadow: 0 1px 3px rgba(20, 83, 45, 0.05);
        min-height: 132px;
        height: 100%;
        display: flex;
        flex-direction: column;
        justify-content: space-between;
        gap: 4px;
      }
      
      .kpi-title {
        font-size: 0.76rem;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: 0.04em;
        color: var(--text-secondary);
        display: flex;
        justify-content: space-between;
        align-items: center;
        gap: 6px;
      }
      
      .kpi-value {
        font-size: 1.45rem;
        font-weight: 700;
        color: var(--text-primary);
        font-variant-numeric: tabular-nums;
        line-height: 1.25;
        margin: 0.2rem 0;
        word-break: break-word;
      }
      
      .kpi-badge {
        font-size: 0.72rem;
        font-weight: 500;
        padding: 0.2rem 0.5rem;
        border-radius: 4px;
        display: inline-block;
        width: fit-content;
        max-width: 100%;
        line-height: 1.3;
      }
      
      .kpi-badge-positive {
        background-color: #DEF7EC;
        color: #03543F;
      }
      
      .kpi-badge-negative {
        background-color: #FDE8E8;
        color: #9B1C1C;
      }
      
      .kpi-badge-neutral {
        background-color: #F3F4F6;
        color: #4B5563;
      }
      
      .kpi-subtext {
        font-size: 0.72rem;
        color: var(--text-secondary);
        margin-top: 0.15rem;
        line-height: 1.3;
      }
      
      /* Filtros Laterais e Menus Suspensos (Accordion) */
    .sidebar-section-title {
      font-size: 0.74rem;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.05em;
      color: var(--pr-green-dark);
      margin-top: 0.9rem;
      margin-bottom: 0.45rem;
      padding-bottom: 0.25rem;
      border-bottom: 1px solid var(--border-subtle);
    }

    .accordion-filtros .accordion-item {
      border: 1px solid var(--border-subtle);
      border-radius: 8px !important;
      margin-bottom: 0.55rem;
      background-color: #FFFFFF;
      overflow: visible !important;
    }

    .accordion-filtros .accordion-button {
      font-size: 0.82rem;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.04em;
      color: var(--pr-green-dark);
      background-color: #FAFCFB;
      padding: 0.65rem 0.85rem;
      border-radius: 8px !important;
      box-shadow: none !important;
    }

    .accordion-filtros .accordion-button:not(.collapsed) {
      background-color: var(--pr-green-light);
      color: var(--pr-green-dark);
      border-bottom: 1px solid #C6E2D0;
      border-bottom-left-radius: 0 !important;
      border-bottom-right-radius: 0 !important;
    }

    .accordion-filtros .accordion-body {
      padding: 0.75rem 0.85rem;
      overflow: visible !important;
    }

    .accordion-filtros .form-group:last-child,
    .accordion-filtros .shiny-input-container:last-child {
      margin-bottom: 0 !important;
    }

    .formato-exibicao-box {
      margin-top: 0.75rem;
      padding: 0.75rem 0.85rem;
      background-color: #FFFFFF;
      border: 1px solid var(--border-subtle);
      border-radius: 8px;
    }

    .btn-limpar-filtros {
      background-color: var(--pr-green-light);
      color: var(--pr-green-dark);
      border: 1px solid #C6E2D0;
      font-weight: 600;
      font-size: 0.82rem;
      width: 100%;
      transition: all 0.2s ease;
    }

    .btn-limpar-filtros:hover {
      background-color: #D1EADE;
      color: var(--pr-green-dark);
    }
      
      /* Tabela DT Customizada */
      table.dataTable thead th {
        background-color: var(--pr-green-dark) !important;
        color: #FFFFFF !important;
        font-weight: 600 !important;
        border-color: var(--pr-green-dark) !important;
      }
      
      .linha-totalizador-dt {
        background-color: var(--pr-green-light) !important;
        font-weight: 700 !important;
        color: var(--pr-green-dark) !important;
      }
      
      /* Isolamento de z-index do Leaflet para não sobrepor cabeçalhos */
      .leaflet-container {
        z-index: 1 !important;
        border-radius: 6px;
      }
    "))
  )
}

# Construtor do Cartão de KPI
kpi_card_ui <- function(id, titulo, borda_cor = "var(--pr-green-main)", tooltip_desc = "") {
  div(
    class = "kpi-container",
    style = paste0("border-left-color: ", borda_cor, ";"),
    div(
      class = "kpi-title",
      span(titulo),
      if (nzchar(tooltip_desc)) {
        span(
          style = "cursor: help; color: #94A3B8; font-size: 0.85rem;",
          title = tooltip_desc,
          "ⓘ"
        )
      } else NULL
    ),
    uiOutput(id)
  )
}

render_kpi_conteudo <- function(indicador, is_total = FALSE) {
  badge_class <- "kpi-badge-neutral"
  if (!is.na(indicador$dif_abs)) {
    if (indicador$dif_abs > 0) badge_class <- "kpi-badge-positive"
    if (indicador$dif_abs < 0) badge_class <- "kpi-badge-negative"
  }
  
  tem_media <- !is.null(indicador$media_ano) && !is.na(indicador$media_ano)
  
  tagList(
    div(class = "kpi-value", formatar_numero_br(indicador$valor)),
    if (tem_media) {
      div(
        style = "font-size: 0.80rem; font-weight: 700; color: var(--pr-green-dark); background-color: var(--pr-green-light); padding: 0.22rem 0.5rem; border-radius: 5px; border: 1px solid #C6E2D0; width: fit-content;",
        paste0("Média / ano: ", formatar_numero_br(round(indicador$media_ano, 0)))
      )
    } else NULL,
    div(
      class = paste("kpi-badge", badge_class),
      indicador$label_var
    ),
    if (!is_total) {
      div(
        class = "kpi-subtext",
        paste("Participação no recorte:", formatar_percentual_br(indicador$participacao))
      )
    } else {
      div(
        class = "kpi-subtext",
        if (tem_media) "Soma acumulada no período selecionado" else "Totalização do recorte selecionado"
      )
    }
  )
}

# Gráfico Interativo do Ranking (Plotly)
render_plotly_ranking <- function(tabela_ordenada, tipo_valor, rede_nome) {
  tabela <- tabela_ordenada
  tabela$municipio <- factor(tabela$municipio, levels = rev(tabela$municipio))
  
  n_linhas <- nrow(tabela)
  cores <- rep("#228B52", n_linhas)
  if (n_linhas >= 1) cores[n_linhas]     <- "#14532D" # 1º lugar
  if (n_linhas >= 2) cores[n_linhas - 1] <- "#166534" # 2º lugar
  if (n_linhas >= 3) cores[n_linhas - 2] <- "#15803D" # 3º lugar
  
  if (tipo_valor == "percentual") {
    tabela$rotulo_barra <- paste0(
      " ",
      format(round(tabela$valor_final * 100, 1), big.mark = ".", decimal.mark = ",", nsmall = 1, trim = TRUE),
      "%"
    )
    hover_template <- paste0(
      "<b>%{y}</b><br>",
      "Proporção: <b>%{text}</b><br>",
      "Total Geral: %{customdata:,.0f}<extra></extra>"
    )
    eixo_x <- list(
      title = "Proporção de Matrículas",
      tickformat = ".0%",
      range = c(0, max(tabela$valor_final * 1.18, 0.1))
    )
  } else {
    tabela$rotulo_barra <- paste0(
      " ",
      format(round(tabela$valor_final, 0), big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)
    )
    hover_template <- paste0(
      "<b>%{y}</b><br>",
      "Matrículas: <b>%{text}</b><br>",
      "Total Geral: %{customdata:,.0f}<extra></extra>"
    )
    eixo_x <- list(
      title = "Total de Matrículas",
      range = c(0, max(tabela$valor_final * 1.20, 100))
    )
  }
  
  plot_ly(
    data = tabela,
    x = ~valor_final,
    y = ~municipio,
    text = ~rotulo_barra,
    textposition = "outside",
    textfont = list(size = 11.5, color = "#26332C", family = "Inter, sans-serif"),
    cliponaxis = FALSE,
    type = "bar",
    orientation = "h",
    marker = list(color = cores),
    customdata = ~total,
    hovertemplate = hover_template
  ) |>
    layout(
      margin = list(l = 140, r = 65, t = 20, b = 40),
      xaxis = eixo_x,
      yaxis = list(title = "", dtick = 1),
      paper_bgcolor = "#FFFFFF",
      plot_bgcolor = "#FFFFFF",
      font = list(family = "Inter, sans-serif")
    ) |>
    config(displayModeBar = FALSE)
}

# Gráfico Interativo de Evolução Histórica (Plotly)
render_plotly_historico <- function(df_plot, tipo_valor, rede_nome) {
  df_dados <- df_plot
  
  if (tipo_valor == "percentual") {
    df_dados$rotulo_ponto <- paste0(
      format(round(df_dados$valor_final * 100, 1), big.mark = ".", decimal.mark = ",", nsmall = 1, trim = TRUE),
      "%"
    )
    hover_template <- paste0("<b>%{fullData.name}</b><br>Ano %{x}: <b>%{text}</b><extra></extra>")
    eixo_y <- list(title = paste("Proporção (", rede_nome, ")"), tickformat = ".1%")
  } else {
    df_dados$rotulo_ponto <- format(
      round(df_dados$valor_final, 0),
      big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE
    )
    hover_template <- paste0("<b>%{fullData.name}</b><br>Ano %{x}: <b>%{text}</b> matrículas<extra></extra>")
    eixo_y <- list(title = paste("Total de Matrículas (", rede_nome, ")"))
  }
  
  plot_ly(
    data = df_dados,
    x = ~ano,
    y = ~valor_final,
    color = ~local,
    text = ~rotulo_ponto,
    type = "scatter",
    mode = "lines+markers+text",
    textposition = "top center",
    textfont = list(size = 11, color = "#26332C"),
    cliponaxis = FALSE,
    marker = list(size = 8),
    line = list(width = 2.5),
    hovertemplate = hover_template
  ) |>
    layout(
      margin = list(l = 65, r = 35, t = 45, b = 45),
      xaxis = list(title = "Ano do Censo Escolar", dtick = 1),
      yaxis = eixo_y,
      legend = list(orientation = "h", x = 0, y = 1.14),
      paper_bgcolor = "#FFFFFF",
      plot_bgcolor = "#FFFFFF",
      font = list(family = "Inter, sans-serif")
    ) |>
    config(displayModeBar = FALSE)
}