# =============================================================================
# R/funcoes_calculo.R: REGRAS ESTATÍSTICAS E CONSOLIDAÇÃO DE DADOS
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(scales)
  library(janitor)
})

# Formatação estrita no padrão brasileiro
formatar_numero_br <- function(valor, decimais = 0) {
  if (is.na(valor) || is.null(valor)) return("—")
  format(round(valor, decimais), big.mark = ".", decimal.mark = ",", scientific = FALSE)
}

formatar_percentual_br <- function(valor, decimais = 1) {
  if (is.na(valor) || is.null(valor)) return("—")
  paste0(format(round(valor * 100, decimais), big.mark = ".", decimal.mark = ",", nsmall = decimais), "%")
}

# Helper interno para somar uma ou mais redes selecionadas sem dupla contagem
somar_redes_selecionadas <- function(df, redes_selecionadas = NULL) {
  if (is.null(redes_selecionadas) || length(redes_selecionadas) == 0) {
    return(df$total)
  }
  
  soma <- rep(0, nrow(df))
  if ("publico" %in% redes_selecionadas) {
    soma <- soma + df$publico
    if ("privada" %in% redes_selecionadas) soma <- soma + df$privada
  } else {
    if ("estadual"  %in% redes_selecionadas) soma <- soma + df$estadual
    if ("municipal" %in% redes_selecionadas) soma <- soma + df$municipal
    if ("federal"   %in% redes_selecionadas) soma <- soma + df$federal
    if ("privada"   %in% redes_selecionadas) soma <- soma + df$privada
  }
  soma
}

# Consolidação da tabela por município e rede de ensino (suporta múltiplos anos e territórios)
consolidar_matriculas_rede <- function(dados, anos_filtro, nres_filtro = NULL, ppas_filtro = NULL, munis_filtro = NULL, modo_agregacao = "soma") {
  anos_num <- as.numeric(anos_filtro)
  if (length(anos_num) == 0) anos_num <- max(dados$ano, na.rm = TRUE)
  n_anos <- length(unique(anos_num))
  
  df <- dados |> filter(ano %in% anos_num)
  
  if (!is.null(ppas_filtro) && length(ppas_filtro) > 0) {
    df <- df |> filter(regiao_ppa %in% ppas_filtro)
  }
  if (!is.null(nres_filtro) && length(nres_filtro) > 0) {
    df <- df |> filter(nome_nre %in% nres_filtro)
  }
  if (!is.null(munis_filtro) && length(munis_filtro) > 0) {
    df <- df |> filter(municipio %in% munis_filtro)
  }
  
  # Agrega primeiro entre os anos selecionados por município e rede
  df_agrupado <- df |>
    group_by(codigo_municipio, municipio, regiao_ppa, nome_nre, rede, populacao_2024) |>
    summarise(valor_etapa = sum(valor_etapa, na.rm = TRUE), .groups = "drop")
  
  if (modo_agregacao == "media" && n_anos > 1) {
    df_agrupado$valor_etapa <- df_agrupado$valor_etapa / n_anos
  }
  
  tabela <- df_agrupado |>
    pivot_wider(names_from = rede, values_from = valor_etapa, values_fill = 0) |>
    clean_names()
  
  if (!"federal" %in% names(tabela))   tabela$federal   <- 0
  if (!"municipal" %in% names(tabela)) tabela$municipal <- 0
  if (!"estadual" %in% names(tabela))  tabela$estadual  <- 0
  if (!"privada" %in% names(tabela))   tabela$privada   <- 0
  
  tabela <- tabela |>
    mutate(
      publico = estadual + municipal + federal,
      total   = publico + privada
    )
  
  tabela
}

# Cálculo do valor absoluto ou relativo conforme as redes e métrica escolhidas
calcular_metrica_final <- function(tabela_consolidada, redes_selecionadas = NULL, tipo_valor = "absoluto") {
  tabela <- tabela_consolidada
  tabela$valor_base <- somar_redes_selecionadas(tabela, redes_selecionadas)
  
  eh_todas_redes <- is.null(redes_selecionadas) || length(redes_selecionadas) == 0 ||
    (("publico" %in% redes_selecionadas || all(c("estadual", "municipal", "federal") %in% redes_selecionadas)) && "privada" %in% redes_selecionadas)
  
  if (tipo_valor == "percentual" && !eh_todas_redes) {
    tabela$valor_final <- ifelse(tabela$total == 0, 0, tabela$valor_base / tabela$total)
  } else {
    tabela$valor_final <- as.numeric(tabela$valor_base)
  }
  
  tabela
}

# Resumo executivo de KPIs (Soma acumulada + Média/Ano quando 2+ anos selecionados)
calcular_kpis_executivos <- function(dados, anos_filtro, nres_filtro = NULL, ppas_filtro = NULL, munis_filtro = NULL) {
  anos_num <- sort(unique(as.numeric(anos_filtro)))
  if (length(anos_num) == 0) anos_num <- max(dados$ano, na.rm = TRUE)
  n_anos <- length(anos_num)
  
  filtrar_base <- function(anos_alvo) {
    df <- dados |> filter(ano %in% anos_alvo)
    if (!is.null(ppas_filtro) && length(ppas_filtro) > 0) df <- df |> filter(regiao_ppa %in% ppas_filtro)
    if (!is.null(nres_filtro) && length(nres_filtro) > 0) df <- df |> filter(nome_nre %in% nres_filtro)
    if (!is.null(munis_filtro) && length(munis_filtro) > 0) df <- df |> filter(municipio %in% munis_filtro)
    df
  }
  
  df_atual <- filtrar_base(anos_num)
  # Comparativo com ano anterior disponível apenas quando 1 único ano está selecionado
  df_ant <- if (n_anos == 1 && anos_num[1] > min(dados$ano)) filtrar_base(anos_num[1] - 1) else NULL
  
  somar_redes <- function(df) {
    if (is.null(df) || nrow(df) == 0) {
      return(list(total = 0, publico = 0, privada = 0, estadual = 0, municipal = 0, federal = 0))
    }
    res <- df |>
      group_by(rede) |>
      summarise(v = sum(valor_etapa, na.rm = TRUE), .groups = "drop")
    
    est  <- sum(res$v[tolower(res$rede) == "estadual"], na.rm = TRUE)
    mun  <- sum(res$v[tolower(res$rede) == "municipal"], na.rm = TRUE)
    fed  <- sum(res$v[tolower(res$rede) == "federal"], na.rm = TRUE)
    priv <- sum(res$v[tolower(res$rede) == "privada"], na.rm = TRUE)
    pub  <- est + mun + fed
    tot  <- pub + priv
    
    list(total = tot, publico = pub, privada = priv, estadual = est, municipal = mun, federal = fed)
  }
  
  v_atual <- somar_redes(df_atual)
  v_ant   <- somar_redes(df_ant)
  
  montar_indicador <- function(chave) {
    val       <- v_atual[[chave]]
    media_ano <- if (n_anos > 1) val / n_anos else NA_real_
    ant       <- v_ant[[chave]]
    part      <- if (v_atual$total > 0) val / v_atual$total else 0
    
    if (n_anos > 1) {
      dif_abs   <- NA
      dif_pct   <- NA
      label_var <- sprintf("Soma de %d anos selecionados", n_anos)
    } else if (is.null(df_ant) || ant == 0) {
      dif_abs   <- NA
      dif_pct   <- NA
      label_var <- "Sem base comparativa anterior"
    } else {
      dif_abs   <- val - ant
      dif_pct   <- (val - ant) / ant
      sinal     <- ifelse(dif_abs > 0, "+", "")
      label_var <- sprintf("%s%s (%s%s vs %d)", 
                           sinal, formatar_numero_br(dif_abs),
                           sinal, format(round(dif_pct * 100, 1), decimal.mark = ",", nsmall = 1),
                           anos_num[1] - 1)
    }
    
    list(
      valor        = val,
      media_ano    = media_ano,
      n_anos       = n_anos,
      participacao = part,
      dif_abs      = dif_abs,
      dif_pct      = dif_pct,
      label_var    = label_var
    )
  }
  
  list(
    total     = montar_indicador("total"),
    publico   = montar_indicador("publico"),
    privada   = montar_indicador("privada"),
    estadual  = montar_indicador("estadual"),
    municipal = montar_indicador("municipal"),
    federal   = montar_indicador("federal")
  )
}