# -------------------------------------------------------------------------
# 0. INSTALAÇÃO DE PACOTES PARA INCLUSÃO DE 2023
# -------------------------------------------------------------------------

rm(list = ls())

if (!require(pacman)) {
  install.packages("pacman")
}
pacman::p_load(tidyverse, janitor, rio)

# -------------------------------------------------------------------------
# 1. TRATAMENTO DE BANCO DE DADOS PARA JOIN
# -------------------------------------------------------------------------

pop_2023_uf <- import("01.data/estimativas_pop_ibge_2023_uf.xls")
pop_2023_mun <- import("01.data/estimativas_pop_ibge_2023_mun.xls")
pop_2023_uniao <- import("01.data/estimativas_pop_ibge_2023_uniao.xls")

# Limpar tabelas:

pop_2023_mun <- pop_2023_mun |> 
  select(codigo_ibge_7 = cod_ibge_7, "2023")

pop_2023_uf <- pop_2023_uf |>
  select(codigo_ibge, "2023") |>
  mutate(codigo_ibge = as.character(codigo_ibge))

pop_2023_uniao <- pop_2023_uniao |> 
  select(codigo_ibge, "2023") |> 
  mutate(codigo_ibge = as.character(codigo_ibge))

# -------------------------------------------------------------------------
# 2. IMPORTAR BANCO DE DADOS
# -------------------------------------------------------------------------

# Importar bancos:

pop_local    <- import("02.metadata/pop_local_br.rds", trust = TRUE)
pop_regional <- import("02.metadata/pop_regional_br.rds", trust = TRUE)
pop_uniao    <- import("02.metadata/pop_uniao_br.rds", trust = TRUE)


# Ajuste dos dados populacionais a nível regional:

pop_local <- pop_local |> 
  select(- "2023")

pop_regional <- pop_regional |> 
  rename(codigo_ibge  = codigo_ibge_7) |> 
  select(- codigo_ibge_6, - "2023")

pop_uniao <- pop_uniao |> 
  rename(codigo_ibge  = codigo_ibge_7) |> 
  select(- codigo_ibge_6, - "2023")

# -------------------------------------------------------------------------
# 3. JOIN
# -------------------------------------------------------------------------

pop_local_br <- pop_local |> 
  left_join(pop_2023_mun, by = "codigo_ibge_7") |> 
  select(codigo_ibge_7, codigo_ibge_6, nome, "2010":"2022", "2023", "2024", "2025")

pop_regional_br <- pop_regional |>
  left_join(pop_2023_uf, by = "codigo_ibge") |> 
  select(codigo_ibge, nome, "2010":"2022", "2023", "2024", "2025")

pop_uniao_br <- pop_uniao |>
  left_join(pop_2023_uniao, by = "codigo_ibge") |> 
  select(codigo_ibge, nome, "2010":"2022", "2023", "2024", "2025")

# -------------------------------------------------------------------------
# 3. EXPORTAR
# -------------------------------------------------------------------------
dir.create("02.metadata", showWarnings = FALSE, recursive = TRUE)
export(pop_local_br,    "02.metadata/pop_local_br.rds")
export(pop_regional_br, "02.metadata/pop_regional_br.rds")
export(pop_uniao_br,    "02.metadata/pop_uniao_br.rds")
