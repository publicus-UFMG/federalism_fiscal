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

# Importar despesas regionais 2010-2025:

despesas_funcao_ss_2010_2025 <- import("federalism_socialassistance/02.metadata/despesas_08_regional_final_br.rds", trust = TRUE)

# Importar população 2010-2025:

populacao_2010_2025 <- import("population/02.metadata/pop_regional_br.rds", trust = TRUE)

# realizar o per capita da despesa por função social:

anos <- as.character(2010:2025)

per_capita_educacao_2010_2025 <- despesas_funcao_ss_2010_2025 |>
  left_join(
    populacao_2010_2025 |>
      select(codigo_ibge, all_of(anos)) |>
      rename_with(\(col) paste0(col, "_pop"), all_of(anos)),
    by = "codigo_ibge"
  ) |>
  mutate(across(all_of(anos), \(despesa) despesa / get(paste0(cur_column(), "_pop")))) |>
  select(codigo_ibge, nome, all_of(anos))

# -------------------------------------------------------------------------
# 3. EXPORTAR
# -------------------------------------------------------------------------

dir.create("federalism_socialassistance/02.metadata", showWarnings = FALSE, recursive = TRUE)
export(per_capita_educacao_2010_2025, "federalism_socialassistance/02.metadata/per_capita_ss_2010_2025.rds")
