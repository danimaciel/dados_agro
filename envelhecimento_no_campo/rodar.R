# Roda o projeto inteiro. No RStudio: abra envelhecimento_no_campo.Rproj e execute source("rodar.R").
# Na primeira vez, a etapa 1 escolhe a tabela do Censo e grava config/censo.csv.

pacotes <- c("httr", "jsonlite", "dplyr", "readr", "purrr", "stringr", "tidyr")
faltam <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltam)) install.packages(faltam)

dir.create("dados/sidra", recursive = TRUE, showWarnings = FALSE)
dir.create("dados/indicadores", recursive = TRUE, showWarnings = FALSE)
dir.create("dados/metadados", recursive = TRUE, showWarnings = FALSE)

# SO_PRODUTOS=1 recoleta só as tabelas de produtos e espécies (etapa 3b) e refaz as contas
so_produtos <- Sys.getenv("SO_PRODUTOS") == "1"
if (!so_produtos) {
  if (!file.exists("config/censo.csv")) source("R/01_descobrir_tabelas.R")
  source("R/02_coletar_censo.R")
  source("R/03_coletar_pam.R")
}
source("R/03b_coletar_produtos.R")
source("R/04_indicadores.R")
source("R/04b_estimativa_produtos.R")
source("R/05_conferir.R")
source("R/06_pagina.R")
