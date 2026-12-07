# Etapa 1b (só quando for preciso): procura no Censo 2017 as tabelas que dão,
# por município, o número de estabelecimentos por produto ou espécie, além das
# lavouras (6955, 6957): efetivos de animais, produtos de origem animal,
# horticultura, floricultura, silvicultura, extração vegetal e aquicultura.
# Saída: config/produtos_candidatas.csv, para escolher as tabelas à mão em
# config/produtos_censo.csv.

source("../comum/R/sidra.R")

meta_url <- "https://servicodados.ibge.gov.br/api/v3/agregados"
pesquisas <- fromJSON(ibge_get(meta_url), simplifyVector = FALSE)
censo <- keep(pesquisas, ~ str_detect(.x$nome, regex("Censo Agropecu", TRUE)))
tabelas <- map_dfr(censo, function(p) map_dfr(p$agregados, ~ tibble(tabela = .x$id, nome = .x$nome))) %>%
  filter(suppressWarnings(as.integer(tabela)) >= 6000,
         str_detect(nome, regex("estabelecimentos", TRUE))) %>%
  distinct(tabela, .keep_all = TRUE)
message(nrow(tabelas), " tabelas do Censo 2017 com estabelecimentos. Lendo metadados...")

ler <- function(tab) {
  m <- tryCatch(fromJSON(ibge_get(paste0(meta_url, "/", tab, "/metadados")), simplifyVector = FALSE),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  cls <- map_dfr(m$classificacoes, ~ tibble(id = as.character(.x$id), nome = .x$nome, n = length(.x$categorias)))
  vars <- map_dfr(m$variaveis, ~ tibble(id = as.character(.x$id), nome = .x$nome))
  ve <- vars %>% filter(str_detect(nome, regex("^N.mero de estabelecimentos", TRUE)))
  tibble(
    tabela = tab, nome = m$nome,
    niveis = paste(unlist(m$nivelTerritorial$Administrativo), collapse = " "),
    classificacoes = paste0("c", cls$id, " ", cls$nome, " (", cls$n, ")", collapse = " | "),
    maior_classificacao = if (nrow(cls)) paste0("c", cls$id[which.max(cls$n)], " ", cls$nome[which.max(cls$n)]) else NA,
    n_categorias_max = if (nrow(cls)) max(cls$n) else 0L,
    variaveis_estab = paste0(ve$id, ": ", ve$nome, collapse = " | ")
  )
}
cand <- map_dfr(tabelas$tabela, function(t) { Sys.sleep(0.3); ler(t) })
write_csv(cand %>% arrange(desc(n_categorias_max)), "config/produtos_candidatas.csv", na = "")
message("Gravado config/produtos_candidatas.csv com ", nrow(cand), " tabelas.")
