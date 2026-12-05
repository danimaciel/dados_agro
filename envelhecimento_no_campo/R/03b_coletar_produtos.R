# Etapa 3b: número de estabelecimentos com cada produto, por município (Censo 2017).
#   6955: lavoura permanente  -> grupo "Produção de lavouras permanentes"
#   6957: lavoura temporária  -> grupo "Produção de lavouras temporárias"
# Conta todo estabelecimento que tem o produto, seja ele a atividade principal ou não.
# A classificação de produto e a variável são lidas dos metadados na primeira vez
# e ficam registradas em config/produtos_censo.csv.

source("../comum/R/sidra.R")

TABELAS <- tibble(tabela = c("6955", "6957"), grupo_cod = c("111521", "111519"))
arq_cfg <- "config/produtos_censo.csv"

escolher <- function(tab) {
  m <- fromJSON(ibge_get(paste0("https://servicodados.ibge.gov.br/api/v3/agregados/", tab, "/metadados")),
                simplifyVector = FALSE)
  cls <- keep(m$classificacoes, ~ str_detect(.x$nome, regex("^produtos", TRUE)))
  if (!length(cls)) stop("Tabela ", tab, ": não achei a classificação de produtos.")
  vars <- map_dfr(m$variaveis, ~ tibble(id = as.character(.x$id), nome = .x$nome))
  message("Tabela ", tab, " - variáveis:\n  ", paste(vars$id, vars$nome, sep = ": ", collapse = "\n  "))
  # preferência: estabelecimentos com 50 pés e mais (padrão do IBGE para lavoura
  # permanente), depois estabelecimentos com produção, depois qualquer contagem
  ordem <- c("50 p", "com produ", "estabelecimentos")
  v <- NULL
  for (o in ordem) {
    cand <- vars %>% filter(str_detect(nome, regex("^N.mero de estabelecimentos", TRUE)),
                            str_detect(nome, regex(o, TRUE)))
    if (nrow(cand)) { v <- cand[1, ]; break }
  }
  if (is.null(v)) stop("Tabela ", tab, ": não achei a variável de número de estabelecimentos.")
  tibble(tabela = tab, nome = m$nome, c_produto = as.character(cls[[1]]$id),
         variavel = v$id, variavel_nome = v$nome)
}

if (!file.exists(arq_cfg)) {
  cfg <- map_dfr(TABELAS$tabela, escolher) %>% left_join(TABELAS, by = "tabela")
  write_csv(cfg, arq_cfg)
}
cfg <- ler_config(arq_cfg)

prod <- pmap_dfr(cfg, function(tabela, c_produto, variavel, grupo_cod, ...) {
  message("Produtos, tabela ", tabela)
  cl <- paste0("c", c_produto, "/all")
  agreg <- map_dfr(c(brasil = "n1/all", regiao = "n2/all", uf = "n3/all"), function(t) {
    Sys.sleep(0.4); sidra_valores(tabela, t, variavel, "2017", cl)
  }, .id = "nivel")
  mun <- map_dfr(ufs_codigos, function(uf) {
    Sys.sleep(0.4); sidra_valores(tabela, paste0("n6/in n3 ", uf), variavel, "2017", cl)
  }) %>% mutate(nivel = "municipio")
  bind_rows(agreg, mun) %>% mutate(tabela = tabela, grupo_cod = grupo_cod)
}) %>%
  select(-any_of(c("var_nome", "unidade"))) %>%
  relocate(tabela, nivel)

arq <- "dados/sidra/censo_produtos.csv.gz"
sit <- gravar_seguro(prod, arq, c("nivel", "terr_cod", "produto_cod", "valor_bruto"))
registrar_situacao("Censo Agro 2017 - tabelas 6955 e 6957", arq, sit, nrow(prod))
