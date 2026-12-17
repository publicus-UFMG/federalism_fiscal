# -------------------------------------------------------------------------
# 0. CONFIGURAÇÃO E PACOTES
# -------------------------------------------------------------------------

rm(list = ls())

if (!require(pacman)) {
  install.packages("pacman")
}
pacman::p_load(tidyverse, janitor, httr2, rio)

# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>
# CHAVE PRINCIPAL: número(s) da função de despesa a extrair

FUNCAO_ALVO <- 12

# Coluna do anexo I-E usada como valor do gasto:

COLUNA_VALOR <- "Despesas Liquidadas"
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

anos_alvo <- 2013:2025
cols_anos <- as.character(anos_alvo)

ANEXO     <- "DCA-Anexo I-E"   # Despesas Orçamentárias por Função (DCA)
API_BASE  <- "https://apidatalake.tesouro.gov.br/ords/siconfi/tt"
DIR_CACHE <- "02.metadata/cache_siconfi"
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)

# Remove acentos e padroniza texto para comparações
norm_txt <- function(x) {
  x |> iconv(to = "ASCII//TRANSLIT") |> str_to_lower() |> str_squish()
}

# -------------------------------------------------------------------------
# 1. FUNÇÕES AUXILIARES DE API
# -------------------------------------------------------------------------

# Monta a requisição (endpoint + parâmetros de consulta)
montar_req <- function(endpoint, query = list(), offset = 0) {
  request(paste0(API_BASE, "/", endpoint)) |>
    req_url_query(!!!query, offset = offset) |>
    req_timeout(90) |>
    req_retry(max_tries = 4, backoff = ~ 2 * .x) |>
    req_user_agent("pesquisa-academica-siconfi (R/httr2)")
}

# Lê o corpo da resposta -> list(items = tibble, has_more = logical)
ler_resp <- function(resp) {
  corpo <- resp_body_json(resp, simplifyVector = TRUE)
  itens <- corpo$items
  list(
    items    = if (is.null(itens) || length(itens) == 0) tibble() else as_tibble(itens),
    has_more = isTRUE(corpo$hasMore),
    limit    = corpo$limit %||% 5000
  )
}

# Baixa todas as páginas de um endpoint (paginação por offset)
baixar_todas_paginas <- function(endpoint, query = list()) {
  saida  <- list()
  offset <- 0
  repeat {
    resp <- req_perform(montar_req(endpoint, query, offset))
    r    <- ler_resp(resp)
    saida[[length(saida) + 1]] <- r$items
    if (!r$has_more) break
    offset <- offset + r$limit
  }
  bind_rows(saida)
}

# -------------------------------------------------------------------------
# 2. LISTA DE ENTES (município, estado/DF, União)
# -------------------------------------------------------------------------
message("Baixando lista de entes...")

entes <- baixar_todas_paginas("entes") |>
  clean_names() |>
  transmute(
    cod_ibge = as.character(cod_ibge),
    nome     = str_squish(as.character(ente)),
    esfera   = norm_txt(esfera)
  ) |>
  distinct(cod_ibge, .keep_all = TRUE) |>
  mutate(
    nivel = case_when(
      str_detect(esfera, "^(m|municip)")           ~ "local",
      str_detect(esfera, "^(e|estad|d|distrito)")  ~ "regional",   # estados + DF
      str_detect(esfera, "^(u|uniao)")             ~ "uniao",
      TRUE                                         ~ NA_character_
    )
  ) |>
  filter(!is.na(nivel))

print(count(entes, nivel))

# -------------------------------------------------------------------------
# 3. DOWNLOAD DO ANEXO I-E (com cache por nível e ano)
# -------------------------------------------------------------------------

# definir anexo relativo ao ano (mudou de nome em 2014)

anexo_do_ano <- function(ano) {
  if (ano <= 2013) "Anexo I-E" else "DCA-Anexo I-E"
}

# Baixa o anexo I-E de um conjunto de entes para um ano (requisições em paralelo)
baixar_ie_ano <- function(ids, ano) {
  reqs <- map(ids, ~ montar_req(
    "dca",
    list(an_exercicio = ano, id_ente = .x, no_anexo = anexo_do_ano(ano))
  ))

  resps <- req_perform_parallel(
    reqs,
    max_active = 5,
    on_error   = "continue",
    progress   = paste0("DCA I-E ", ano)
  )

  ok     <- logical(length(ids))
  tabelas <- vector("list", length(ids))

  for (i in seq_along(ids)) {
    r <- resps[[i]]
    if (!inherits(r, "httr2_response")) next          # falhou: tenta de novo na próxima execução
    lido <- tryCatch(ler_resp(r), error = function(e) NULL)
    if (is.null(lido)) next

    itens <- lido$items
    # Paginação extra, caso o ente tenha mais linhas que o limite da API
    off <- 0
    while (lido$has_more) {
      off <- off + lido$limit
      r2 <- tryCatch(
        req_perform(montar_req("dca",
          list(an_exercicio = ano, id_ente = ids[i], no_anexo = anexo_do_ano(ano)), off)),
        error = function(e) NULL
      )
      if (is.null(r2)) break
      lido  <- ler_resp(r2)
      itens <- bind_rows(itens, lido$items)
    }

    ok[i] <- TRUE
    if (nrow(itens) > 0) tabelas[[i]] <- itens |> mutate(id_ente = ids[i])
  }

  list(dados = bind_rows(tabelas), ids_ok = ids[ok])
}

# Retorna os dados do I-E de um nível para todos os anos (usa e atualiza cache)
coletar_ie_nivel <- function(nivel_geo = c("local", "regional", "uniao")) {
  nivel_geo <- match.arg(nivel_geo)
  ids_nivel <- entes |> filter(nivel == nivel_geo) |> pull(cod_ibge)

  map_dfr(anos_alvo, function(ano) {
    arq <- file.path(DIR_CACHE, paste0("ie_", nivel_geo, "_", ano, ".rds"))

    cache <- if (file.exists(arq)) {
      readRDS(arq)
    } else {
      list(dados = tibble(), ids_ok = character())
    }

    faltam <- setdiff(ids_nivel, cache$ids_ok)

    if (length(faltam) > 0) {
      message("[", nivel_geo, " ", ano, "] baixando ", length(faltam), " entes...")
      novo <- tryCatch(
        baixar_ie_ano(faltam, ano),
        error = function(e) {
          message("  [Aviso] Falha geral em ", ano, ": ", conditionMessage(e))
          list(dados = tibble(), ids_ok = character())
        }
      )
      cache <- list(
        dados  = bind_rows(cache$dados, novo$dados),
        ids_ok = union(cache$ids_ok, novo$ids_ok)
      )
      saveRDS(cache, arq)

      n_falha <- length(setdiff(ids_nivel, cache$ids_ok))
      if (n_falha > 0) {
        message("  [Aviso] ", n_falha, " entes falharam em ", ano,
                " (rode o script de novo para tentar apenas esses).")
      }
    }

    cache$dados |> mutate(ano = ano)
  })
}

# -------------------------------------------------------------------------
# 4. FILTRAR FUNÇÃO + COLUNA E MONTAR TABELA LARGA
# -------------------------------------------------------------------------

# Extrai o número (2 dígitos) da função a partir de cod_conta ou conta.
# Só mantém linhas de FUNÇÃO (descarta subfunções e totais).
extrair_funcao <- function(df) {
  df |>
    mutate(
      cod_conta_chr = as.character(cod_conta),
      funcao_cod = coalesce(
        str_match(cod_conta_chr, "^(?:FU)?(\\d{1,2})$")[, 2],
        str_match(conta, "^(\\d{1,2})\\s*-\\s*\\D")[, 2]
      ),
      funcao_cod = str_pad(funcao_cod, 2, pad = "0")
    )
}

montar_saida <- function(nivel_geo, funcao) {
  funcao_chr <- str_pad(as.character(funcao), 2, pad = "0")
  bruto <- coletar_ie_nivel(nivel_geo) |> clean_names()

  if (nrow(bruto) == 0) {
    warning("Nenhum dado baixado para o nível ", nivel_geo)
    return(tibble())
  }

  filtrado <- bruto |>
    filter(norm_txt(coluna) == norm_txt(COLUNA_VALOR)) |>
    extrair_funcao() |>
    filter(funcao_cod == funcao_chr) |>
    mutate(valor = suppressWarnings(as.numeric(valor))) |>
    group_by(id_ente, ano) |>
    summarise(gasto = sum(valor, na.rm = TRUE), .groups = "drop")

  if (nrow(filtrado) == 0) {
    message("[Aviso] Nenhuma linha para a função ", funcao_chr, " (", nivel_geo, ").")
    message("  Colunas encontradas: ",
            paste(unique(bruto$coluna), collapse = " | "))
    message("  Exemplos de cod_conta: ",
            paste(head(unique(bruto$cod_conta), 15), collapse = ", "))
  }

  # Grade completa entes x anos (mantém NA onde o ente não declarou)
  base <- entes |>
    filter(nivel == nivel_geo) |>
    transmute(id_ente = cod_ibge, nome)

  wide <- crossing(base, ano = anos_alvo) |>
    left_join(filtrado, by = c("id_ente", "ano")) |>
    mutate(ano_chr = as.character(ano)) |>
    select(id_ente, nome, ano_chr, gasto) |>
    pivot_wider(names_from = ano_chr, values_from = gasto) |>
    select(id_ente, nome, all_of(cols_anos)) |>
    arrange(id_ente)

  # Nome da coluna de código conforme o nível
  if (nivel_geo == "local") {
    wide <- rename(wide, codigo_ibge_7 = id_ente)
  } else {
    wide <- rename(wide, codigo_ibge = id_ente)
  }
  wide
}

# -------------------------------------------------------------------------
# 5. GERAR AS SAÍDAS E EXPORTAR
# -------------------------------------------------------------------------

dir.create("02.metadata", showWarnings = FALSE, recursive = TRUE)

for (f in FUNCAO_ALVO) {
  f2 <- str_pad(as.character(f), 2, pad = "0")

  local_f    <- montar_saida("local",    f)
  regional_f <- montar_saida("regional", f)
  uniao_f    <- montar_saida("uniao",    f)

  assign(paste0("despesa_", f2, "_local_br"),    local_f)
  assign(paste0("despesa_", f2, "_regional_br"), regional_f)
  assign(paste0("despesa_", f2, "_uniao_br"),    uniao_f)

  export(local_f,    paste0("02.metadata/despesa_", f2, "_local_br.rds"))
  export(regional_f, paste0("02.metadata/despesa_", f2, "_regional_br.rds"))
  export(uniao_f,    paste0("02.metadata/despesa_", f2, "_uniao_br.rds"))

  # Conferência rápida
  message("\n=== Função ", f2, " (", COLUNA_VALOR, ") ===")
  glimpse(uniao_f)
  glimpse(regional_f)
  print(head(local_f$nome, 10))
  print(nrow(local_f))
}