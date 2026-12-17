# -------------------------------------------------------------------------
# 0. CONFIGURAÇÃO E PACOTES
# -------------------------------------------------------------------------

rm(list = ls())

if (!require(pacman)) {
  install.packages("pacman")
}
pacman::p_load(tidyverse, janitor, httr2, rio)

# -------------------------------------------------------------------------
# 1. IMPORTAR BANCOS NECESSÁRIOS
# -------------------------------------------------------------------------

# Importar bancos 2013-2025:

despesas_regionais_2013_2025 <- import("federalism_socialassistance/02.metadata/despesa_08_regional_br.rds", trust = TRUE)

# Importar bancos 2010-2012:

despesas_regionais_2010 <- import("federalism_socialassistance/01.data/execucao_2010.xlsx", trust = TRUE) |> 
   mutate(codigo_ibge = as.character(codigo_ibge))

despesas_regionais_2011 <- import("federalism_socialassistance/01.data/execucao_2011.xlsx", trust = TRUE) |> 
   mutate(codigo_ibge = as.character(codigo_ibge))

despesas_regionais_2012 <- import("federalism_socialassistance/01.data/execucao_2012.xlsx", trust = TRUE) |> 
   mutate(codigo_ibge = as.character(codigo_ibge))


# -------------------------------------------------------------------------
# 2. JOIN PARA OBTER BANCO DE DADOS 2010-2025
# -------------------------------------------------------------------------

despesas_regionais_2010_2025 <- despesas_regionais_2013_2025 |>
  left_join(despesas_regionais_2010, by = "codigo_ibge") |>
  left_join(despesas_regionais_2011, by = "codigo_ibge") |>
  left_join(despesas_regionais_2012, by = "codigo_ibge") |>
  select(codigo_ibge, nome, "2010", "2011", "2012", "2013":"2025")

# -------------------------------------------------------------------------
# 3. EXPORTAR
# -------------------------------------------------------------------------

dir.create("federalism_socialassistance/02.metadata", showWarnings = FALSE, recursive = TRUE)
export(despesas_regionais_2010_2025, "federalism_socialassistance/02.metadata/despesas_08_regional_final_br.rds")
