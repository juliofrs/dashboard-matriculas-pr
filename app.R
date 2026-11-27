# =============================================================================
# PROJETO: PLATAFORMA DE INTELIGÊNCIA EDUCACIONAL DO PARANÁ
# CÓDIGO PRINCIPAL: app.R (MATRÍCULAS 2016-2025 + FINANCIAMENTO FUNDEB 2024-2026)
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(readxl)
  library(dplyr)
  library(janitor)
  library(DT)
  library(tidyr)
  library(ggplot2)
  library(plotly)
  library(scales)
  library(leaflet)
  library(sf)
})

# Carregamento modular resiliente
if (dir.exists("R")) {
  source("R/funcoes_calculo.R")
  source("R/funcoes_fundeb.R")
  source("R/componentes_ui.R")
  source("R/modulo_fundeb.R")
}

# =============================================================================
# 1. CARREGAMENTO E PREPARAÇÃO DOS DADOS (EXECUÇÃO ÚNICA NO ARRANQUE)
# =============================================================================
caminho_base <- "dados_educacionais.xlsx"
dados_matriculas <- read_excel(caminho_base, sheet = "Plan1") |> clean_names()
dados_matriculas$codigo_municipio <- as.numeric(dados_matriculas$codigo_municipio)

dados_populacao <- read_excel(caminho_base, sheet = "População") |> clean_names()
dados_populacao$codigo_ibge <- as.numeric(dados_populacao$codigo_ibge)

dados_matriculas <- dados_matriculas |>
  left_join(dados_populacao |> select(codigo_ibge, populacao_2024), 
            by = c("codigo_municipio" = "codigo_ibge"))

lista_anos       <- sort(unique(dados_matriculas$ano), decreasing = TRUE) 
lista_municipios <- sort(unique(dados_matriculas$municipio))
lista_nre        <- sort(unique(na.omit(dados_matriculas$nome_nre)))
lista_ppa        <- sort(unique(na.omit(dados_matriculas$regiao_ppa)))

# Carregamento e integração da base financeira FUNDEB (2024 a 2026)
caminho_fundeb <- "Fundeb.xlsx"
res_fundeb <- carregar_dados_fundeb(caminho_fundeb, dados_matriculas)
dados_fundeb_mun    <- res_fundeb$municipios
dados_fundeb_estado <- res_fundeb$estado
lista_anos_fundeb   <- sort(unique(dados_fundeb_mun$ano), decreasing = TRUE)

# Carregamento do mapa a partir da cache rápida ou geobr como fallback
ficheiro_mapa_rds <- "mapa_pr_2020.rds"
if (file.exists(ficheiro_mapa_rds)) {
  mapa_pr <- readRDS(ficheiro_mapa_rds)
} else {
  mapa_pr <- geobr::read_municipality(code_muni = "PR", year = 2020, showProgress = FALSE) |>
    sf::st_transform(4326)
  mapa_pr$code_muni <- as.numeric(mapa_pr$code_muni)
}

# =============================================================================
# 2. INTERFACE DO UTILIZADOR (UI)
# =============================================================================

# Carrega o logotipo da SEED-PR de forma resiliente (local e shinyapps.io)
carregar_logo_seed_base64 <- function() {
  candidatos <- c(
    list.files("www", pattern = "^logo_seed\\.(png|jpg|jpeg)$", full.names = TRUE, ignore.case = TRUE),
    list.files(".", pattern = "^logo_seed\\.(png|jpg|jpeg)$", full.names = TRUE, ignore.case = TRUE)
  )
  if (length(candidatos) == 0) return(NULL)
  
  # Prioriza PNG caso exista, senão usa JPG
  arq_png <- candidatos[grepl("\\.png$", candidatos, ignore.case = TRUE)]
  arq     <- if (length(arq_png) > 0) arq_png[1] else candidatos[1]
  
  # Se o pacote magick estiver disponível e o arquivo ainda for JPG, remove fundo preto e deixa texto branco
  if (grepl("\\.(jpg|jpeg)$", arq, ignore.case = TRUE) && requireNamespace("magick", quietly = TRUE)) {
    img <- magick::image_read(arq)
    img_transp <- magick::image_transparent(img, color = "black", fuzz = 18)
    arr <- as.integer(magick::image_data(img_transp, channels = "rgba"))
    r <- arr[,,1]; g <- arr[,,2]; b <- arr[,,3]; a <- arr[,,4]
    eh_texto <- (a > 0) & (r < 95) & (g < 110) & (b < 115) & (abs(r - b) < 35)
    r[eh_texto] <- 255L; g[eh_texto] <- 255L; b[eh_texto] <- 255L
    arr[,,1] <- r; arr[,,2] <- g; arr[,,3] <- b
    img_final <- magick::image_trim(magick::image_read(as.raster(arr / 255)))
    arq_temp <- tempfile(fileext = ".png")
    magick::image_write(img_final, path = arq_temp, format = "png")
    return(base64enc::dataURI(file = arq_temp, mime = "image/png"))
  }
  
  mime_tipo <- if (grepl("\\.png$", arq, ignore.case = TRUE)) "image/png" else "image/jpeg"
  base64enc::dataURI(file = arq, mime = mime_tipo)
}

src_logo_seed <- carregar_logo_seed_base64()

ui <- page_navbar(
  id = "nav_principal",
  title = "Educação Básica em Dados",
  window_title = "Educação Básica em Dados | Paraná",
  fillable = FALSE,
  theme = bs_theme(
    version = 5,
    preset = "flatly",
    primary = "#14532D",
    base_font = font_google("Inter")
  ),
  header = estilos_customizados(),
  
  sidebar = sidebar(
    id = "sidebar_principal",
    width = 310,
    title = tagList(
      conditionalPanel(
        condition = "input.nav_principal != 'Financiamento (FUNDEB)'",
        span(style = "font-weight: 700; font-size: 0.95rem;", "Filtros de Matrículas")
      ),
      conditionalPanel(
        condition = "input.nav_principal == 'Financiamento (FUNDEB)'",
        span(style = "font-weight: 700; font-size: 0.95rem;", "Filtros da Dimensão Financeira")
      )
    ),
    
    # --- BLOCO 1: FILTROS DE MATRÍCULAS ---
    conditionalPanel(
      condition = "input.nav_principal != 'Financiamento (FUNDEB)'",
      div(
        actionButton("limpar_filtros", "↺ Restaurar Filtros Padrão", class = "btn btn-limpar-filtros mb-2")
      ),
      
      accordion(
        id = "acordeao_filtros_matriculas",
        open = "Ano",
        multiple = TRUE,
        class = "accordion-filtros",
        
        # 1. MENU SUSPENSO: ANO
        accordion_panel(
          title = "Ano",
          value = "Ano",
          selectizeInput(
            "ano_selecionado", "Ano(s) de Referência:",
            choices = lista_anos,
            multiple = TRUE,
            selected = max(lista_anos),
            options = list(
              placeholder = "Selecione um ou mais anos...",
              plugins = list("remove_button")
            )
          )
        ),
        
        # 2. MENU SUSPENSO: TERRITÓRIO
        accordion_panel(
          title = "Território",
          value = "Território",
          selectizeInput(
            "regiao_ppa", "Macrorregião PPA:",
            choices = lista_ppa,
            multiple = TRUE,
            selected = NULL,
            options = list(
              placeholder = "Todas as regiões (ou selecione...)",
              plugins = list("remove_button")
            )
          ),
          selectizeInput(
            "nre_selecionado", "Núcleo Regional (NRE):",
            choices = lista_nre,
            multiple = TRUE,
            selected = NULL,
            options = list(
              placeholder = "Todos os NREs (ou selecione...)",
              plugins = list("remove_button")
            )
          ),
          selectizeInput(
            "municipios_historico", "Município(s):",
            choices = lista_municipios,
            multiple = TRUE,
            selected = NULL,
            options = list(
              placeholder = "Todos os municípios (ou selecione...)",
              plugins = list("remove_button")
            )
          )
        ),
        
        # 3. MENU SUSPENSO: RECORTE EDUCACIONAL
        accordion_panel(
          title = "Recorte Educacional",
          value = "Recorte Educacional",
          selectizeInput(
            "etapa_ensino", "Etapa de Ensino:",
            choices = c(
              "Creche"        = "creche",
              "Pré-escola"    = "pre_escola",
              "Anos Iniciais" = "ai", 
              "Anos Finais"   = "af", 
              "Ensino Médio"  = "em"
            ),
            multiple = TRUE,
            selected = NULL,
            options = list(
              placeholder = "Geral (Todas as Etapas)",
              plugins = list("remove_button")
            )
          ),
          selectizeInput(
            "faixa_etaria", "Faixa Etária:",
            choices = c(
              "0 a 3 anos"      = "0_3",
              "4 a 5 anos"      = "4_5",
              "6 a 10 anos"     = "6_10",
              "11 a 14 anos"    = "11_14",
              "15 a 17 anos"    = "15_17",
              "18 anos ou mais" = "18_mais"
            ),
            multiple = TRUE,
            selected = NULL,
            options = list(
              placeholder = "Geral (Todas as Idades)",
              plugins = list("remove_button")
            )
          )
        ),
        
        # 4. MENU SUSPENSO: REDE DE ENSINO
        accordion_panel(
          title = "Rede de Ensino",
          value = "Rede de Ensino",
          selectizeInput(
            "rede_selecionada", "Rede(s) de Ensino:",
            choices = c(
              "Rede Pública (Soma)" = "publico",
              "Estadual"            = "estadual",
              "Municipal"           = "municipal",
              "Federal"             = "federal",
              "Privada"             = "privada"
            ),
            multiple = TRUE,
            selected = NULL,
            options = list(
              placeholder = "Total Geral (Todas as Redes)",
              plugins = list("remove_button")
            )
          )
        )
      ),
      
      # FORMATO DE EXIBIÇÃO FIXO ABAIXO DOS 4 MENUS SUSPENSOS
      div(
        class = "formato-exibicao-box",
        radioButtons(
          "tipo_valor", "Formato de Exibição:",
          choices = c(
            "Números Absolutos" = "absoluto", 
            "Percentuais (%)"   = "percentual"
          ),
          selected = "absoluto"
        )
      )
    ),
    
    # --- BLOCO 2: FILTROS DA DIMENSÃO FINANCEIRA (EXCLUSIVO NA ABA FUNDEB) ---
    conditionalPanel(
      condition = "input.nav_principal == 'Financiamento (FUNDEB)'",
      fundeb_sidebar_ui("fundeb", lista_anos_fundeb)
    )
  ),
  
  # Espaçador esquerdo para centralizar o bloco de abas entre o título e o logotipo
  nav_spacer(),
  
  # --- ABA 1: VISÃO GERAL ---
  nav_panel(
    title = "Visão Geral",
    div(
      class = "mb-3 p-3 bg-white border rounded",
      style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",
      div(
        h5(style = "margin: 0; font-weight: 700; color: var(--pr-green-dark);", "Painel Executivo de Indicadores Educacionais"),
        span(style = "color: var(--text-secondary); font-size: 0.85rem;", 
             "Acompanhamento da Educação Básica no Paraná com base nos microdados do Censo Escolar (2016 a 2025).")
      ),
      div(
        uiOutput("badge_contexto_ativo")
      )
    ),
    
    layout_column_wrap(
      width = "190px",
      fill = FALSE,
      kpi_card_ui("kpi_total", "Total de Matrículas", "#14532D", "Volume consolidado de matrículas no recorte selecionado."),
      kpi_card_ui("kpi_publico", "Rede Pública", "#228B52", "Soma das redes Estadual, Municipal e Federal."),
      kpi_card_ui("kpi_privada", "Rede Privada", "#D97706", "Total de matrículas da rede particular no recorte."),
      kpi_card_ui("kpi_estadual", "Rede Estadual", "#0284C7", "Matrículas geridas pelo Estado do Paraná."),
      kpi_card_ui("kpi_municipal", "Rede Municipal", "#0D9488", "Matrículas geridas pelas redes municipais."),
      kpi_card_ui("kpi_federal", "Rede Federal", "#6366F1", "Institutos e Colégios de aplicação federais.")
    ),
    
    layout_column_wrap(
      width = "450px",
      fill = FALSE,
      card(
        card_header("Evolução Histórica do Recorte (2016-2025)"),
        plotlyOutput("grafico_vg_historico", height = "330px")
      ),
      card(
        card_header("Distribuição Proporcional por Rede de Ensino"),
        plotlyOutput("grafico_vg_redes", height = "330px")
      ),
      card(
        card_header("Top 10 Municípios no Recorte Selecionado"),
        plotlyOutput("grafico_vg_top", height = "340px")
      ),
      card(
        card_header("Síntese Cartográfica Estadual"),
        leafletOutput("mapa_vg_resumo", height = "340px")
      )
    )
  ),
  
  # --- ABA 2: RANKING DE MUNICÍPIOS ---
  nav_panel(
    title = "Ranking de Municípios",
    card(
      full_screen = TRUE,
      card_header(
        div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",
          span("Ranking Municipal Interativo (Top 15 Estadual ou Top 20 Regional)"),
          div(
            style = "display: flex; align-items: center; gap: 8px; font-weight: 500; font-size: 0.85rem;",
            span(style = "color: var(--text-secondary);", "Agregação dos anos:"),
            radioButtons(
              "agregacao_ranking", label = NULL,
              choices = c("Soma (Total)" = "soma", "Média por Ano" = "media"),
              selected = "soma", inline = TRUE
            )
          )
        )
      ),
      plotlyOutput("grafico_ranking", height = "560px")
    )
  ),
  
  # --- ABA 3: EVOLUÇÃO HISTÓRICA ---
  nav_panel(
    title = "Evolução Histórica",
    card(
      full_screen = TRUE,
      card_header("Série Histórica Multirrecorte (Paraná x Região PPA x NRE x Municípios)"),
      plotlyOutput("grafico_historico", height = "560px")
    )
  ),
  
  # --- ABA 4: MAPA INTERATIVO ---
  nav_panel(
    title = "Mapa Interativo",
    card(
      full_screen = TRUE,
      card_header(
        div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",
          span("Distribuição Espacial das Matrículas no Território Paranaense"),
          div(
            style = "display: flex; align-items: center; gap: 8px; font-weight: 500; font-size: 0.85rem;",
            span(style = "color: var(--text-secondary);", "Agregação dos anos:"),
            radioButtons(
              "agregacao_mapa", label = NULL,
              choices = c("Soma (Total)" = "soma", "Média por Ano" = "media"),
              selected = "soma", inline = TRUE
            )
          )
        )
      ),
      leafletOutput("mapa_interativo", height = "600px")
    )
  ),
  
  # --- ABA 5: TABELA DETALHADA ---
  nav_panel(
    title = "Tabela Detalhada",
    card(
      fill = FALSE,
      card_header(
        div(
          style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",
          span("Detalhamento por Município, Redes de Ensino e População IBGE"),
          div(
            style = "display: flex; align-items: center; gap: 8px; font-weight: 500; font-size: 0.85rem;",
            span(style = "color: var(--text-secondary);", "Agregação dos anos:"),
            radioButtons(
              "agregacao_tabela", label = NULL,
              choices = c("Soma (Total)" = "soma", "Média por Ano" = "media"),
              selected = "soma", inline = TRUE
            )
          )
        )
      ),
      DTOutput("tabela_dinamica")
    )
  ),
  
  # --- ABA 6: FINANCIAMENTO DA EDUCAÇÃO (FUNDEB) ---
  nav_panel(
    title = "Financiamento (FUNDEB)",
    fundeb_ui("fundeb")
  ),
  
  # --- LOGOTIPO INSTITUCIONAL NO CANTO SUPERIOR DIREITO ---
  nav_spacer(),
  if (!is.null(src_logo_seed)) {
    nav_item(
      div(
        class = "seed-logo-right",
        tags$img(
          src = src_logo_seed,
          alt = "SEED-PR"
        )
      )
    )
  } else NULL
)

# =============================================================================
# 3. SERVIDOR (SERVER)
# =============================================================================
server <- function(input, output, session) {
  
  # Executa o módulo independente do FUNDEB
  fundeb_server(
    id = "fundeb",
    dados_fundeb_mun    = dados_fundeb_mun,
    dados_fundeb_estado = dados_fundeb_estado,
    dados_matriculas    = dados_matriculas,
    mapa_pr             = mapa_pr
  )
  
  # Botão Restaurar Filtros de Matrículas
  observeEvent(input$limpar_filtros, {
    updateSelectizeInput(session, "ano_selecionado", selected = max(lista_anos))
    updateSelectizeInput(session, "regiao_ppa", selected = character(0))
    updateSelectizeInput(session, "nre_selecionado", selected = character(0))
    updateSelectizeInput(session, "municipios_historico", selected = character(0))
    updateSelectizeInput(session, "etapa_ensino", selected = character(0))
    updateSelectizeInput(session, "faixa_etaria", selected = character(0))
    updateSelectizeInput(session, "rede_selecionada", selected = character(0))
    updateRadioButtons(session, "tipo_valor", selected = "absoluto")
  })
  
  # Cascata de Seletores Múltiplos: PPA(s) -> NRE(s)
  observeEvent(input$regiao_ppa, {
    if (length(input$regiao_ppa) == 0) {
      nres_disponiveis <- lista_nre
    } else {
      nres_disponiveis <- sort(unique(na.omit(dados_matriculas$nome_nre[dados_matriculas$regiao_ppa %in% input$regiao_ppa])))
    }
    sel_atual <- intersect(input$nre_selecionado, nres_disponiveis)
    updateSelectizeInput(session, "nre_selecionado", choices = nres_disponiveis, selected = sel_atual)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  # Cascata de Seletores Múltiplos: PPA(s)/NRE(s) -> Município(s)
  observeEvent(list(input$regiao_ppa, input$nre_selecionado), {
    df_muni_filt <- dados_matriculas
    if (length(input$regiao_ppa) > 0) df_muni_filt <- df_muni_filt |> filter(regiao_ppa %in% input$regiao_ppa)
    if (length(input$nre_selecionado) > 0) df_muni_filt <- df_muni_filt |> filter(nome_nre %in% input$nre_selecionado)
    
    munis_disp <- sort(unique(df_muni_filt$municipio))
    sel_existente <- intersect(input$municipios_historico, munis_disp)
    updateSelectizeInput(session, "municipios_historico", choices = munis_disp, selected = sel_existente, server = TRUE)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  # Exclusividade mútua entre Etapa de Ensino e Faixa Etária (suportando múltiplas escolhas)
  observeEvent(input$etapa_ensino, {
    if (length(input$etapa_ensino) > 0 && length(input$faixa_etaria) > 0) {
      updateSelectizeInput(session, "faixa_etaria", selected = character(0))
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$faixa_etaria, {
    if (length(input$faixa_etaria) > 0 && length(input$etapa_ensino) > 0) {
      updateSelectizeInput(session, "etapa_ensino", selected = character(0))
    }
  }, ignoreInit = TRUE)
  
  # Base Reativa Central de Matrículas (soma múltipla de etapas ou faixas etárias)
  dados_reativos <- reactive({
    df <- dados_matriculas
    
    mapa_faixas <- c(
      "0_3"     = "matriculas_0_a_3_anos",
      "4_5"     = "matriculas_4_a_5_anos",
      "6_10"    = "matriculas_6_a_10_anos",
      "11_14"   = "matriculas_11_a_14_anos",
      "15_17"   = "matriculas_15_a_17_anos",
      "18_mais" = "matriculas_18_anos_ou_mais"
    )
    
    mapa_etapas <- c(
      "creche"     = "matriculas_creche",
      "pre_escola" = "matriculas_pre_escola",
      "ai"         = "matriculas_anos_iniciais",
      "af"         = "matriculas_anos_finais",
      "em"         = "matriculas_ensino_medio"
    )
    
    if (length(input$faixa_etaria) > 0) {
      colunas_alvo <- unname(mapa_faixas[input$faixa_etaria])
      df$valor_etapa <- rowSums(df[, colunas_alvo, drop = FALSE], na.rm = TRUE)
    } else if (length(input$etapa_ensino) > 0) {
      colunas_alvo <- unname(mapa_etapas[input$etapa_ensino])
      df$valor_etapa <- rowSums(df[, colunas_alvo, drop = FALSE], na.rm = TRUE)
    } else {
      df$valor_etapa <- df[["total_educacao_basica"]]
    }
    
    df
  })
  
  # Garante fallback para o ano mais recente caso o usuário apague todos os anos
  anos_ativos <- reactive({
    if (length(input$ano_selecionado) > 0) {
      sort(unique(as.numeric(input$ano_selecionado)), decreasing = TRUE)
    } else {
      max(lista_anos)
    }
  })
  
  dados_ano_consolidados <- reactive({
    consolidar_matriculas_rede(
      dados_reativos(), 
      anos_filtro  = anos_ativos(),
      nres_filtro  = input$nre_selecionado,
      ppas_filtro  = input$regiao_ppa,
      munis_filtro = input$municipios_historico,
      modo_agregacao = "soma"
    )
  })
  
  tabela_metrica_final <- reactive({
    calcular_metrica_final(
      dados_ano_consolidados(),
      redes_selecionadas = input$rede_selecionada,
      tipo_valor = input$tipo_valor
    )
  })
  
  output$badge_contexto_ativo <- renderUI({
    anos_sel <- sort(anos_ativos())
    txt_anos <- if (length(anos_sel) == 1) {
      paste("Ano:", anos_sel)
    } else {
      paste0("Anos (", length(anos_sel), "): ", paste(anos_sel, collapse = ", "))
    }
    
    txt_territorio <- if (length(input$municipios_historico) > 0) {
      if (length(input$municipios_historico) <= 3) {
        paste("Município(s):", paste(input$municipios_historico, collapse = ", "))
      } else {
        sprintf("%d municípios selecionados", length(input$municipios_historico))
      }
    } else if (length(input$nre_selecionado) > 0) {
      if (length(input$nre_selecionado) <= 2) {
        paste("NRE(s):", paste(input$nre_selecionado, collapse = ", "))
      } else {
        sprintf("%d NREs selecionados", length(input$nre_selecionado))
      }
    } else if (length(input$regiao_ppa) > 0) {
      paste("PPA(s):", paste(input$regiao_ppa, collapse = ", "))
    } else {
      "Paraná (Todo o Estado)"
    }
    
    nomes_faixas <- c(
      "0_3" = "0 a 3 anos", "4_5" = "4 a 5 anos", "6_10" = "6 a 10 anos",
      "11_14" = "11 a 14 anos", "15_17" = "15 a 17 anos", "18_mais" = "18+ anos"
    )
    nomes_etapas <- c(
      "creche" = "Creche", "pre_escola" = "Pré-escola",
      "ai" = "Anos Iniciais", "af" = "Anos Finais", "em" = "Ensino Médio"
    )
    
    txt_recorte <- if (length(input$faixa_etaria) > 0) {
      paste("Idades:", paste(nomes_faixas[input$faixa_etaria], collapse = " + "))
    } else if (length(input$etapa_ensino) > 0) {
      paste("Etapas:", paste(nomes_etapas[input$etapa_ensino], collapse = " + "))
    } else {
      "Todas as Etapas"
    }
    
    span(
      class = "badge",
      style = "background-color: var(--pr-green-light); color: var(--pr-green-dark); font-size: 0.85rem; padding: 0.4rem 0.75rem; border: 1px solid #C6E2D0;",
      paste0(txt_anos, " | ", txt_territorio, " | ", txt_recorte)
    )
  })
  
  kpis_calculados <- reactive({
    calcular_kpis_executivos(
      dados_reativos(),
      anos_filtro  = anos_ativos(),
      nres_filtro  = input$nre_selecionado,
      ppas_filtro  = input$regiao_ppa,
      munis_filtro = input$municipios_historico
    )
  })
  
  output$kpi_total     <- renderUI({ render_kpi_conteudo(kpis_calculados()$total, is_total = TRUE) })
  output$kpi_publico   <- renderUI({ render_kpi_conteudo(kpis_calculados()$publico) })
  output$kpi_privada   <- renderUI({ render_kpi_conteudo(kpis_calculados()$privada) })
  output$kpi_estadual  <- renderUI({ render_kpi_conteudo(kpis_calculados()$estadual) })
  output$kpi_municipal <- renderUI({ render_kpi_conteudo(kpis_calculados()$municipal) })
  output$kpi_federal   <- renderUI({ render_kpi_conteudo(kpis_calculados()$federal) })
  
  output$grafico_vg_historico <- renderPlotly({
    df_todos <- dados_reativos()
    if (length(input$regiao_ppa) > 0) df_todos <- df_todos |> filter(regiao_ppa %in% input$regiao_ppa)
    if (length(input$nre_selecionado) > 0) df_todos <- df_todos |> filter(nome_nre %in% input$nre_selecionado)
    if (length(input$municipios_historico) > 0) {
      df_todos <- df_todos |> filter(municipio %in% input$municipios_historico)
    }
    
    resumo_hist <- df_todos |>
      group_by(ano) |>
      summarise(total_matriculas = sum(valor_etapa, na.rm = TRUE), .groups = 'drop')
    
    plot_ly(resumo_hist, x = ~ano, y = ~total_matriculas, type = 'scatter', mode = 'lines+markers',
            line = list(color = "#14532D", width = 3), marker = list(size = 8, color = "#228B52"),
            hovertemplate = "Ano %{x}: <b>%{y:,.0f}</b> matrículas<extra></extra>") |>
      layout(
        margin = list(l = 60, r = 20, t = 20, b = 40),
        xaxis = list(title = "Ano", dtick = 1),
        yaxis = list(title = "Total de Matrículas"),
        paper_bgcolor = "#FFFFFF", plot_bgcolor = "#FFFFFF",
        font = list(family = "Inter, sans-serif")
      ) |> config(displayModeBar = FALSE)
  })
  
  output$grafico_vg_redes <- renderPlotly({
    k <- kpis_calculados()
    df_redes <- data.frame(
      Rede = c("Estadual", "Municipal", "Privada", "Federal"),
      Matriculas = c(k$estadual$valor, k$municipal$valor, k$privada$valor, k$federal$valor),
      Cor = c("#0284C7", "#0D9488", "#D97706", "#6366F1")
    )
    
    plot_ly(df_redes, labels = ~Rede, values = ~Matriculas, type = 'pie',
            marker = list(colors = df_redes$Cor),
            textinfo = 'percent', hoverinfo = 'label+value+percent') |>
      layout(
        margin = list(l = 20, r = 20, t = 10, b = 20),
        showlegend = TRUE,
        legend = list(orientation = "h", x = 0, y = -0.1),
        paper_bgcolor = "#FFFFFF", font = list(family = "Inter, sans-serif")
      ) |> config(displayModeBar = FALSE)
  })
  
  output$grafico_vg_top <- renderPlotly({
    df_top <- tabela_metrica_final() |>
      arrange(desc(valor_final)) |>
      head(10)
    
    render_plotly_ranking(df_top, input$tipo_valor, tools::toTitleCase(input$rede_selecionada))
  })
  
  output$mapa_vg_resumo <- renderLeaflet({
    metricas <- tabela_metrica_final() |> select(codigo_municipio, municipio, valor_final)
    mapa_dados <- mapa_pr |> inner_join(metricas, by = c("code_muni" = "codigo_municipio"))
    
    pal <- colorNumeric("Greens", domain = mapa_dados$valor_final, na.color = "transparent")
    
    leaflet(mapa_dados) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      addPolygons(
        fillColor = ~pal(valor_final), weight = 1, opacity = 1, color = "#64748B", fillOpacity = 0.85,
        label = ~paste0(name_muni, ": ", format(valor_final, big.mark = ".", decimal.mark = ","))
      )
  })
  
  # Helper para formatar o nome da(s) rede(s) selecionada(s) nos rótulos
  rotulo_redes_ativas <- reactive({
    if (length(input$rede_selecionada) == 0) return("Total")
    mapa_nomes <- c(
      "publico" = "Rede Pública", "estadual" = "Estadual",
      "municipal" = "Municipal", "federal" = "Federal", "privada" = "Privada"
    )
    paste(mapa_nomes[input$rede_selecionada], collapse = " + ")
  })
  
  output$grafico_ranking <- renderPlotly({
    qtd_linhas <- ifelse(length(input$regiao_ppa) == 0 && length(input$nre_selecionado) == 0, 15, 20)
    
    dados_rank <- consolidar_matriculas_rede(
      dados_reativos(),
      anos_filtro    = anos_ativos(),
      nres_filtro    = input$nre_selecionado,
      ppas_filtro    = input$regiao_ppa,
      munis_filtro   = input$municipios_historico,
      modo_agregacao = input$agregacao_ranking
    )
    
    metricas <- calcular_metrica_final(
      dados_rank,
      redes_selecionadas = input$rede_selecionada,
      tipo_valor         = input$tipo_valor
    ) |>
      arrange(desc(valor_final)) |>
      head(qtd_linhas)
    
    render_plotly_ranking(metricas, input$tipo_valor, rotulo_redes_ativas())
  })
  
  output$grafico_historico <- renderPlotly({
    df_todos <- dados_reativos()
    
    # Helper interno para consolidar série histórica (2016-2025) por qualquer recorte territorial
    preparar_serie <- function(df_sub, agrupar_por = NULL, prefixo = "") {
      if (is.null(agrupar_por)) {
        res <- df_sub |>
          group_by(ano, rede) |>
          summarise(valor_etapa = sum(valor_etapa, na.rm = TRUE), .groups = "drop") |>
          pivot_wider(names_from = rede, values_from = valor_etapa, values_fill = 0) |>
          clean_names()
        res$local <- prefixo
      } else {
        res <- df_sub |>
          group_by(ano, local_raw = .data[[agrupar_por]], rede) |>
          summarise(valor_etapa = sum(valor_etapa, na.rm = TRUE), .groups = "drop") |>
          pivot_wider(names_from = rede, values_from = valor_etapa, values_fill = 0) |>
          clean_names()
        res$local <- paste0(prefixo, res$local_raw)
      }
      
      if (!"federal" %in% names(res))   res$federal   <- 0
      if (!"municipal" %in% names(res)) res$municipal <- 0
      if (!"estadual" %in% names(res))  res$estadual  <- 0
      if (!"privada" %in% names(res))   res$privada   <- 0
      
      res <- res |>
        mutate(
          publico = estadual + municipal + federal,
          total   = publico + privada
        )
      
      calcular_metrica_final(
        res,
        redes_selecionadas = input$rede_selecionada,
        tipo_valor         = input$tipo_valor
      ) |>
        select(ano, local, valor_final)
    }
    
    # 1. Série base do Estado (sempre exibida como referência)
    df_plot <- preparar_serie(df_todos, agrupar_por = NULL, prefixo = "PARANÁ (Total Estadual)")
    
    # 2. Séries individuais para cada Macrorregião PPA selecionada
    if (length(input$regiao_ppa) > 0) {
      df_ppa <- df_todos |> filter(regiao_ppa %in% input$regiao_ppa)
      df_plot <- bind_rows(df_plot, preparar_serie(df_ppa, agrupar_por = "regiao_ppa", prefixo = "Região PPA "))
    }
    
    # 3. Séries individuais para cada NRE selecionado
    if (length(input$nre_selecionado) > 0) {
      df_nre <- df_todos |> filter(nome_nre %in% input$nre_selecionado)
      df_plot <- bind_rows(df_plot, preparar_serie(df_nre, agrupar_por = "nome_nre", prefixo = "NRE "))
    }
    
    # 4. Séries individuais para cada Município selecionado
    if (length(input$municipios_historico) > 0) {
      df_muni <- df_todos |> filter(municipio %in% input$municipios_historico)
      df_plot <- bind_rows(df_plot, preparar_serie(df_muni, agrupar_por = "municipio", prefixo = ""))
    }
    
    render_plotly_historico(df_plot, input$tipo_valor, rotulo_redes_ativas())
  })
  
  output$mapa_interativo <- renderLeaflet({
    dados_mapa_cons <- consolidar_matriculas_rede(
      dados_reativos(),
      anos_filtro    = anos_ativos(),
      nres_filtro    = input$nre_selecionado,
      ppas_filtro    = input$regiao_ppa,
      munis_filtro   = input$municipios_historico,
      modo_agregacao = input$agregacao_mapa
    )
    
    metricas <- calcular_metrica_final(
      dados_mapa_cons,
      redes_selecionadas = input$rede_selecionada,
      tipo_valor         = input$tipo_valor
    ) |> select(codigo_municipio, municipio, valor_final)
    
    tem_filtro_terr <- length(input$regiao_ppa) > 0 || length(input$nre_selecionado) > 0 || length(input$municipios_historico) > 0
    if (tem_filtro_terr) {
      mapa_pr_dados <- mapa_pr |> inner_join(metricas, by = c("code_muni" = "codigo_municipio"))
    } else {
      mapa_pr_dados <- mapa_pr |> left_join(metricas, by = c("code_muni" = "codigo_municipio"))
      mapa_pr_dados$valor_final[is.na(mapa_pr_dados$valor_final)] <- 0
    }
    
    nome_rede <- rotulo_redes_ativas()
    sufixo_agreg <- if (input$agregacao_mapa == "media" && length(anos_ativos()) > 1) " (Média/Ano)" else ""
    
    if (input$tipo_valor == "percentual") {
      pal <- colorNumeric("YlGn", domain = c(0, 1), na.color = "transparent")
      popup_texto <- sprintf("<strong>%s</strong><br/>%s%s: <strong>%s%%</strong>", 
                             mapa_pr_dados$name_muni, nome_rede, sufixo_agreg,
                             format(round(mapa_pr_dados$valor_final * 100, 1), big.mark = ".", decimal.mark = ",", nsmall = 1))
      titulo_legenda <- paste0("<strong>% de ", nome_rede, sufixo_agreg, "</strong>")
      
      leaflet(mapa_pr_dados) |>
        addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Cinza Minimalista (Padrão)") |>
        addProviderTiles(providers$Esri.WorldTopoMap, group = "Topográfico") |>
        addTiles(group = "OpenStreetMap (Ruas)") |>
        addPolygons(fillColor = ~pal(valor_final), weight = 1, opacity = 1, color = "#64748B", fillOpacity = 0.85,
                    highlightOptions = highlightOptions(weight = 2, color = "#14532D", fillOpacity = 1, bringToFront = TRUE),
                    label = lapply(popup_texto, htmltools::HTML)) |>
        addLegend(pal = pal, values = c(0, 1), opacity = 0.85, title = titulo_legenda, position = "bottomright", labFormat = labelFormat(suffix = "%", transform = function(x) x * 100)) |>
        addLayersControl(baseGroups = c("Cinza Minimalista (Padrão)", "Topográfico", "OpenStreetMap (Ruas)"), options = layersControlOptions(collapsed = TRUE))
    } else {
      d_min <- min(mapa_pr_dados$valor_final, na.rm = TRUE)
      d_max <- max(mapa_pr_dados$valor_final, na.rm = TRUE)
      if (d_min == d_max) d_max <- d_min + 1
      pal <- colorNumeric("Greens", domain = c(d_min, d_max), na.color = "transparent")
      popup_texto <- sprintf("<strong>%s</strong><br/>%s%s: <strong>%s</strong> matrículas", 
                             mapa_pr_dados$name_muni, nome_rede, sufixo_agreg,
                             format(round(mapa_pr_dados$valor_final, 0), big.mark = ".", decimal.mark = ","))
      titulo_legenda <- paste0("<strong>", nome_rede, sufixo_agreg, "</strong>")
      
      leaflet(mapa_pr_dados) |>
        addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Cinza Minimalista (Padrão)") |>
        addProviderTiles(providers$Esri.WorldTopoMap, group = "Topográfico") |>
        addTiles(group = "OpenStreetMap (Ruas)") |>
        addPolygons(fillColor = ~pal(valor_final), weight = 1, opacity = 1, color = "#64748B", fillOpacity = 0.85,
                    highlightOptions = highlightOptions(weight = 2, color = "#14532D", fillOpacity = 1, bringToFront = TRUE),
                    label = lapply(popup_texto, htmltools::HTML)) |>
        addLegend(
          pal = pal,
          values = c(d_min, d_max),
          opacity = 0.85,
          title = titulo_legenda,
          position = "bottomright",
          labFormat = function(type, cuts, p) {
            format(round(cuts, 0), big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE)
          }
        ) |>
        addLayersControl(baseGroups = c("Cinza Minimalista (Padrão)", "Topográfico", "OpenStreetMap (Ruas)"), options = layersControlOptions(collapsed = TRUE))
    }
  })
  
  output$tabela_dinamica <- renderDT({
    tabela_larga <- consolidar_matriculas_rede(
      dados_reativos(),
      anos_filtro    = anos_ativos(),
      nres_filtro    = input$nre_selecionado,
      ppas_filtro    = input$regiao_ppa,
      munis_filtro   = input$municipios_historico,
      modo_agregacao = input$agregacao_tabela
    )
    
    tabela_municipios <- tabela_larga |>
      select(municipio, estadual, municipal, federal, publico, privada, total, populacao_2024) |>
      arrange(desc(total))
    
    val_est  <- sum(tabela_municipios$estadual, na.rm = TRUE)
    val_mun  <- sum(tabela_municipios$municipal, na.rm = TRUE)
    val_fed  <- sum(tabela_municipios$federal, na.rm = TRUE)
    val_pub  <- sum(tabela_municipios$publico, na.rm = TRUE)
    val_priv <- sum(tabela_municipios$privada, na.rm = TRUE)
    val_tot  <- sum(tabela_municipios$total, na.rm = TRUE)
    val_pop  <- sum(tabela_municipios$populacao_2024, na.rm = TRUE)
    
    sufixo_tab <- if (input$agregacao_tabela == "media" && length(anos_ativos()) > 1) " — Média/Ano" else ""
    
    nome_linha_fixa <- if (length(input$municipios_historico) > 0) {
      if (length(input$municipios_historico) == 1) {
        paste0(input$municipios_historico[1], " (Município Selecionado", sufixo_tab, ")")
      } else {
        sprintf("Municípios Selecionados (%d%s)", length(input$municipios_historico), sufixo_tab)
      }
    } else if (length(input$nre_selecionado) > 0) {
      if (length(input$nre_selecionado) == 1) {
        paste0("NRE ", input$nre_selecionado[1], " (Total Regional", sufixo_tab, ")")
      } else {
        sprintf("NREs Selecionados (%d%s)", length(input$nre_selecionado), sufixo_tab)
      }
    } else if (length(input$regiao_ppa) > 0) {
      if (length(input$regiao_ppa) == 1) {
        paste0("Região PPA ", input$regiao_ppa[1], " (Total Macrorregional", sufixo_tab, ")")
      } else {
        sprintf("Regiões PPA Selecionadas (%d%s)", length(input$regiao_ppa), sufixo_tab)
      }
    } else {
      paste0("PARANÁ (Total Estadual", sufixo_tab, ")")
    }
    
    if (input$tipo_valor == "percentual") {
      p_est  <- ifelse(val_tot == 0, "0,0%", percent(val_est / val_tot, accuracy = 0.1, decimal.mark = ","))
      p_mun  <- ifelse(val_tot == 0, "0,0%", percent(val_mun / val_tot, accuracy = 0.1, decimal.mark = ","))
      p_fed  <- ifelse(val_tot == 0, "0,0%", percent(val_fed / val_tot, accuracy = 0.1, decimal.mark = ","))
      p_pub  <- ifelse(val_tot == 0, "0,0%", percent(val_pub / val_tot, accuracy = 0.1, decimal.mark = ","))
      p_priv <- ifelse(val_tot == 0, "0,0%", percent(val_priv / val_tot, accuracy = 0.1, decimal.mark = ","))
      p_tot  <- "100,0%"
      p_pop  <- format(val_pop, big.mark = ".", decimal.mark = ",")
      
      tabela_municipios <- tabela_municipios |> mutate(
        estadual = ifelse(total == 0, 0, estadual / total),
        municipal = ifelse(total == 0, 0, municipal / total),
        federal = ifelse(total == 0, 0, federal / total),
        publico = ifelse(total == 0, 0, publico / total),
        privada = ifelse(total == 0, 0, privada / total)
      )
    } else {
      p_est  <- format(val_est, big.mark = ".", decimal.mark = ",")
      p_mun  <- format(val_mun, big.mark = ".", decimal.mark = ",")
      p_fed  <- format(val_fed, big.mark = ".", decimal.mark = ",")
      p_pub  <- format(val_pub, big.mark = ".", decimal.mark = ",")
      p_priv <- format(val_priv, big.mark = ".", decimal.mark = ",")
      p_tot  <- format(val_tot, big.mark = ".", decimal.mark = ",")
      p_pop  <- format(val_pop, big.mark = ".", decimal.mark = ",")
    }
    
    sketch <- htmltools::withTags(table(
      class = 'display',
      thead(
        tr(th("Município"), th("Estadual"), th("Municipal"), th("Federal"), th("Público"), th("Privado"), th("Total Geral"), th("População (2024)")),
        tr(
          class = "linha-totalizador-dt",
          th(style = "text-align: left; padding: 10px;", nome_linha_fixa),
          th(style = "text-align: right; padding: 10px;", p_est),
          th(style = "text-align: right; padding: 10px;", p_mun),
          th(style = "text-align: right; padding: 10px;", p_fed),
          th(style = "text-align: right; padding: 10px;", p_pub),
          th(style = "text-align: right; padding: 10px;", p_priv),
          th(style = "text-align: right; padding: 10px;", p_tot),
          th(style = "text-align: right; padding: 10px;", p_pop)
        )
      )
    ))
    
    dt <- datatable(
      tabela_municipios, 
      container = sketch, 
      rownames = FALSE,
      options = list(
        pageLength = 10, 
        orderCellsTop = TRUE, 
        language = list(url = '//cdn.datatables.net/plug-ins/1.10.11/i18n/Portuguese-Brasil.json')
      )
    )
    
    if (input$tipo_valor == "percentual") {
      dt <- dt |> formatPercentage(c("estadual", "municipal", "federal", "publico", "privada"), 1)
    } else {
      dt <- dt |> formatCurrency(c("estadual", "municipal", "federal", "publico", "privada", "total", "populacao_2024"), currency = "", interval = 3, mark = ".", digits = 0)
    }
    dt
  })
}

# =============================================================================
# 4. INICIALIZAÇÃO DA APLICAÇÃO
# =============================================================================
shinyApp(ui, server)
