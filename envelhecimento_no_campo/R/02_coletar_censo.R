# Etapa 2: coleta do Censo Agropecuário 2017 (número de estabelecimentos por
# classe de idade do produtor, atividade econômica e sexo do produtor) para
# Brasil, Grandes Regiões, UFs e municípios.
#
# Regiões e UFs vêm direto do SIDRA (n2, n3), nunca da soma de municípios.

source("../comum/R/sidra.R")

cfg <- ler_config("config/censo.csv")
stopifnot(nrow(cfg) == 1)
tab <- cfg$tabela; var <- cfg$variavel; ano <- cfg$ano
tem_sexo <- !is.na(cfg$c_sexo) && cfg$c_sexo != ""
tem_ativ <- !is.na(cfg$c_atividade) && cfg$c_atividade != ""

message("Tabela ", tab, " (", cfg$nome, ")")

# Categorias de sexo: só total, homens e mulheres
cl_sexo <- character()
if (tem_sexo) {
  cats_sexo <- sidra_categorias(tab, cfg$c_sexo, var, ano)
  cods_sexo <- cats_sexo %>% filter(str_detect(nome, regex("^Total$|^Homens?$|^Mulher(es)?$", TRUE))) %>% pull(cod)
  cl_sexo <- paste0("c", cfg$c_sexo, "/", paste(cods_sexo, collapse = ","))
}
cl_idade <- paste0("c", cfg$c_idade, "/all")

cats_ativ <- if (tem_ativ) sidra_categorias(tab, cfg$c_atividade, var, ano) else tibble(cod = character(), nome = character())
write_csv(cats_ativ, "config/atividades_censo.csv")

coletar <- function(territorio, cods_ativ = NULL) {
  cl <- c(cl_idade, cl_sexo)
  if (tem_ativ) cl <- c(cl, paste0("c", cfg$c_atividade, "/", if (is.null(cods_ativ)) "all" else paste(cods_ativ, collapse = ",")))
  sidra_valores(tab, territorio, var, ano, cl)
}

# Brasil, regiões, UFs: um pedido por nível
agregados <- map_dfr(c(brasil = "n1/all", regiao = "n2/all", uf = "n3/all"), function(t) {
  message("  ", t); Sys.sleep(0.5); coletar(t)
}, .id = "nivel")

# Municípios: por UF e em lotes de atividades, para ficar abaixo de 100 mil valores
# (pior caso MG: 853 municípios x ~9 idades x 3 sexos = ~23 mil por atividade)
lote <- 3
lotes_ativ <- if (tem_ativ) split(cats_ativ$cod, ceiling(seq_along(cats_ativ$cod) / lote)) else list(NULL)

municipios <- map_dfr(ufs_codigos, function(uf) {
  message("  municípios da UF ", uf)
  map_dfr(lotes_ativ, function(cods) { Sys.sleep(0.4); coletar(paste0("n6/in n3 ", uf), cods) })
}) %>% mutate(nivel = "municipio")

censo <- bind_rows(agregados, municipios) %>%
  mutate(tabela = tab) %>%
  select(-any_of(c("var_nome", "unidade"))) %>%
  relocate(tabela, nivel)

arq <- "dados/sidra/censo_idade.csv.gz"
sit <- gravar_seguro(censo, arq, c("nivel", "terr_cod", "idade_cod", "valor_bruto"))
registrar_situacao(paste0("Censo Agro 2017 - tabela ", tab), arq, sit, nrow(censo))
