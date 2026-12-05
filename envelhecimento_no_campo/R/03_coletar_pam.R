# Etapa 3: Produção Agrícola Municipal (PAM, tabela 5457), último ano disponível,
# por produto, para municípios, UFs, regiões e Brasil.
# Variáveis: 216 área colhida (ha) e 215 valor da produção (mil reais).
# A PAM também é coletada para o ano do Censo (2017), para comparar com a mesma base.

source("../comum/R/sidra.R")

TAB <- 5457
VARS <- c("216", "215")
periodos <- c("2017", "last 1")

coletar_pam <- function(territorio, v, p) sidra_valores(TAB, territorio, v, p, "c782/all")

pam <- map_dfr(periodos, function(p) {
  message("PAM, período ", p)
  agreg <- map_dfr(c(brasil = "n1/all", regiao = "n2/all", uf = "n3/all"), function(t) {
    Sys.sleep(0.4); coletar_pam(t, paste(VARS, collapse = ","), p)
  }, .id = "nivel")
  # municípios: por UF e por variável (MG: 853 x ~70 produtos = ~60 mil valores)
  mun <- map_dfr(ufs_codigos, function(uf) {
    map_dfr(VARS, function(v) { Sys.sleep(0.4); coletar_pam(paste0("n6/in n3 ", uf), v, p) })
  }) %>% mutate(nivel = "municipio")
  bind_rows(agreg, mun)
}) %>%
  distinct() %>%
  mutate(tabela = as.character(TAB)) %>%
  relocate(tabela, nivel)

arq <- "dados/sidra/pam.csv.gz"
sit <- gravar_seguro(pam, arq, c("nivel", "terr_cod", "produto_cod", "valor_bruto"))
registrar_situacao("PAM - tabela 5457", arq, sit, nrow(pam))
