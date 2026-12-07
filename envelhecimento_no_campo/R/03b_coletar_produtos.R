# Etapa 3b: número de estabelecimentos com cada produto ou espécie, por município
# (Censo 2017): lavouras, horticultura, floricultura, espécies da pecuária,
# produtos de origem animal, aquicultura, silvicultura e extração vegetal.
# Conta todo estabelecimento que tem o produto, seja ele a atividade principal ou não.
# As tabelas foram escolhidas a partir de config/produtos_candidatas.csv
# (etapa 1b) e estão em config/produtos_censo.csv.

source("../comum/R/sidra.R")

# Cada linha de config/produtos_censo.csv é uma tabela (e variável) do Censo 2017:
#   c_produto preenchido -> a classificação de produto ou espécie é aberta
#   c_produto vazio      -> a variável já é de um produto só (produto_fixo), como
#                           "estabelecimentos que produziram leite de vaca"
# grupo_cod é o grupo de atividade cuja estrutura de idade será usada na estimativa.
cfg <- ler_config("config/produtos_censo.csv") %>% mutate(c_produto = coalesce(c_produto, ""))

coletar_tab <- function(tabela, c_produto, variavel, grupo_cod, produto_fixo, origem) {
  message("Produtos: tabela ", tabela, " (", origem, if (c_produto == "") paste0(", ", produto_fixo), ")")
  cl <- if (c_produto != "") paste0("c", c_produto, "/all") else character()
  pedir <- function(t) sidra_valores(tabela, t, variavel, "2017", cl)
  agreg <- map_dfr(c(brasil = "n1/all", regiao = "n2/all", uf = "n3/all"), function(t) { Sys.sleep(0.4); pedir(t) }, .id = "nivel")
  mun <- map_dfr(ufs_codigos, function(uf) { Sys.sleep(0.4); pedir(paste0("n6/in n3 ", uf)) }) %>% mutate(nivel = "municipio")
  d <- bind_rows(agreg, mun)
  if (c_produto == "") d <- mutate(d, produto_cod = paste0("v", variavel), produto_nome = produto_fixo)
  d %>% mutate(tabela = tabela, grupo_cod = grupo_cod, origem = origem)
}

prod <- pmap_dfr(cfg, coletar_tab) %>%
  select(-any_of(c("var_nome", "unidade"))) %>%
  relocate(tabela, origem, nivel)

arq <- "dados/sidra/censo_produtos.csv.gz"
sit <- gravar_seguro(prod, arq, c("nivel", "terr_cod", "produto_cod", "valor_bruto"))
registrar_situacao("Censo Agro 2017 - tabelas de produtos e espécies", arq, sit, nrow(prod))
