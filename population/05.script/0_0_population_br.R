# -------------------------------------------------------------------------
# 0. INSTALAÇÃO DE PACOTES PARA BUSCA DE DADOS
# -------------------------------------------------------------------------

rm(list = ls())

if (!require(pacman)) {
  install.packages("pacman")
}
pacman::p_load(tidyverse, janitor, sidrar, rio)

anos_alvo <- 2010:2025
cols_anos <- as.character(anos_alvo)

# -------------------------------------------------------------------------
# 1. FUNÇÃO AUXILIAR PARA BUSCAR DADOS NO SIDRA COM SEGURANÇA
# -------------------------------------------------------------------------
buscar_sidra_seguro <- function(label, expr) {
  message("Baixando: ", label, "...")
  out <- tryCatch(
    expr,
    error = function(e) {
      message("  [Aviso] Falha em '", label, "': ", conditionMessage(e))
      tibble()
    }
  )
  if (nrow(out) == 0) return(tibble())
  out |> clean_names()
}

# Coleta dados para um nível geográfico: "City" (n6), "State" (n3) ou "Brazil" (n1)
coletar_nivel_ibge <- function(nivel_geo = c("City", "State", "Brazil")) {
  nivel_geo <- match.arg(nivel_geo)

  # 1.1 Censo 2010 (Tabela 200, variável 93 = População residente)
  # Nota: para City (n6), filtramos categorias totais c1/0, c2/0, c58/0
  df_2010 <- buscar_sidra_seguro(
    paste0("Censo 2010 (", nivel_geo, ")"),
    {
      if (nivel_geo == "City") {
        get_sidra(
          api = "/t/200/n6/all/p/2010/v/93/c1/0/c2/0/c58/0/f/a/h/y/d/s"
        )
      } else {
        get_sidra(
          x = 200,
          variable = 93,
          period = "2010",
          geo = nivel_geo
        )
      }
    }
  )

  # 1.2 Censo 2022 (Tabela 4714, variável 93 = População residente)
  df_2022 <- buscar_sidra_seguro(
    paste0("Censo 2022 (", nivel_geo, ")"),
    get_sidra(
      x = 4714,
      variable = 93,
      period = "2022",
      geo = nivel_geo
    )
  )

  # 1.3 Estimativas populacionais (Tabela 6579, variável 9324 = População residente estimada)
  # Solicita o intervalo 2011:2025; anos inexistentes na tabela ficam como NA
  periodos_est <- as.character(2011:2025)

  if (nivel_geo == "City") {
    ufs_codigos <- c(
      11, 12, 13, 14, 15, 16, 17, 21, 22, 23, 24, 25, 26, 27, 28, 29,
      31, 32, 33, 35, 41, 42, 43, 50, 51, 52, 53
    )

    lista_est <- map(ufs_codigos, function(uf) {
      res <- buscar_sidra_seguro(
        paste0("Estimativas 2011-2025 - UF ", uf),
        get_sidra(
          x = 6579,
          variable = 9324,
          period = periodos_est,
          geo = "City",
          geo.filter = list("State" = uf)
        )
      )
      Sys.sleep(0.3)
      res
    })
    df_est <- bind_rows(lista_est)
  } else {
    df_est <- buscar_sidra_seguro(
      paste0("Estimativas 2011-2025 (", nivel_geo, ")"),
      get_sidra(
        x = 6579,
        variable = 9324,
        period = periodos_est,
        geo = nivel_geo
      )
    )
  }

  # Padroniza colunas de código e nome conforme o nível geográfico
  padronizar <- function(df) {
    if (nrow(df) == 0) {
      return(tibble(
        codigo_ibge_7 = character(),
        codigo_ibge_6 = character(),
        nome = character(),
        ano = integer(),
        populacao = numeric()
      ))
    }

    col_cod <- dplyr::case_when(
      "municipio_codigo" %in% names(df) ~ "municipio_codigo",
      "unidade_da_federacao_codigo" %in% names(df) ~ "unidade_da_federacao_codigo",
      "brasil_codigo" %in% names(df) ~ "brasil_codigo",
      TRUE ~ names(df)[str_detect(names(df), "_codigo$")][1]
    )

    col_nome <- dplyr::case_when(
      "municipio" %in% names(df) ~ "municipio",
      "unidade_da_federacao" %in% names(df) ~ "unidade_da_federacao",
      "brasil" %in% names(df) ~ "brasil",
      TRUE ~ names(df)[str_detect(names(df), "^(municipio|unidade_da_federacao|brasil)$")][1]
    )

    df |>
      transmute(
        codigo_ibge_7 = as.character(.data[[col_cod]]),
        codigo_ibge_6 = if (nivel_geo == "City") {
          str_sub(as.character(.data[[col_cod]]), 1, 6)
        } else {
          NA_character_
        },
        nome = as.character(.data[[col_nome]]),
        nome = if (nivel_geo == "City") {
          str_squish(str_remove(nome, "\\s*-\\s*[A-Z]{2}$"))
        } else {
          str_squish(nome)
        },
        ano = as.integer(ano),
        populacao = suppressWarnings(as.numeric(valor))
      ) |>
      filter(ano %in% anos_alvo) |>
      distinct(codigo_ibge_7, ano, .keep_all = TRUE)
  }

  # Ordem de prioridade: Censos (2010, 2022) primeiro, depois estimativas
  empilhado <- bind_rows(
    padronizar(df_2010),
    padronizar(df_2022),
    padronizar(df_est)
  ) |>
    distinct(codigo_ibge_7, ano, .keep_all = TRUE)

  # Garante grade completa de entes x anos (2010:2025) e pivota para formato largo
  entes_base <- empilhado |>
    distinct(codigo_ibge_7, codigo_ibge_6, nome)

  grade_completa <- crossing(
    entes_base,
    ano = anos_alvo
  ) |>
    left_join(
      empilhado |> select(codigo_ibge_7, ano, populacao),
      by = c("codigo_ibge_7", "ano")
    ) |>
    mutate(ano_chr = as.character(ano))

  wide_df <- grade_completa |>
    select(codigo_ibge_7, codigo_ibge_6, nome, ano_chr, populacao) |>
    pivot_wider(
      names_from = ano_chr,
      values_from = populacao
    ) |>
    select(codigo_ibge_7, codigo_ibge_6, nome, all_of(cols_anos)) |>
    arrange(codigo_ibge_7)

  return(wide_df)
}

# -------------------------------------------------------------------------
# 2. GERAR AS TRÊS SAÍDAS SOLICITADAS
# -------------------------------------------------------------------------
pop_local_br    <- coletar_nivel_ibge("City")
pop_regional_br <- coletar_nivel_ibge("State")
pop_uniao_br    <- coletar_nivel_ibge("Brazil")

# Conferência rápida da estrutura e das colunas
glimpse(pop_uniao_br)
glimpse(pop_regional_br)
head(pop_local_br$nome, 10)
nrow(pop_local_br)

# -------------------------------------------------------------------------
# 3. EXPORTAR
# -------------------------------------------------------------------------
dir.create("02.metadata", showWarnings = FALSE, recursive = TRUE)
export(pop_local_br,    "02.metadata/pop_local_br.rds")
export(pop_regional_br, "02.metadata/pop_regional_br.rds")
export(pop_uniao_br,    "02.metadata/pop_uniao_br.rds")