# Etapa 1: descobrir quais tabelas do Censo Agropecuário 2017 cruzam a idade do
# produtor com atividade econômica e sexo, e se chegam ao nível municipal.
#
# Saídas:
#   config/candidatas.csv  todas as tabelas com idade do produtor, para conferência
#   config/censo.csv       a tabela escolhida (só é criada se ainda não existir)
#
# Se o serviço de metadados do IBGE não responder, preencha config/censo.csv à mão
# (modelo em config/censo_modelo.csv) e siga para a etapa 2.

source("../comum/R/sidra.R")

meta_url <- "https://servicodados.ibge.gov.br/api/v3/agregados"

message("Listando as tabelas do IBGE...")
pesquisas <- fromJSON(ibge_get(meta_url), simplifyVector = FALSE)

censo <- keep(pesquisas, ~ str_detect(.x$nome, regex("Censo Agropecu", TRUE)))
tabelas <- map_dfr(censo, function(p) {
  map_dfr(p$agregados, ~ tibble(pesquisa = p$nome, tabela = .x$id, nome = .x$nome))
})

# Só o Censo 2017 e só tabelas que mencionam idade
cand <- tabelas %>% filter(str_detect(nome, regex("idade", TRUE)))
message(nrow(cand), " tabelas do Censo Agropecuário mencionam idade. Lendo os metadados...")

ler_meta <- function(tab) {
  m <- tryCatch(fromJSON(ibge_get(paste0(meta_url, "/", tab, "/metadados")), simplifyVector = FALSE),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  cls <- m$classificacoes
  achar <- function(padrao) {
    i <- which(map_lgl(cls, ~ str_detect(.x$nome, regex(padrao, TRUE))))
    if (length(i)) cls[[i[1]]]$id else NA
  }
  vars <- map_dfr(m$variaveis, ~ tibble(id = .x$id, nome = .x$nome))
  var_estab <- vars %>% filter(str_detect(nome, regex("^N[uú]mero de estabelecimentos", TRUE)))
  periodos <- map_chr(m$periodos, ~ as.character(.x$id))
  tibble(
    tabela = tab,
    nome = m$nome,
    anos = paste(periodos, collapse = " "),
    niveis = paste(unlist(m$nivelTerritorial$Administrativo), collapse = " "),
    classificacoes = paste(map_chr(cls, ~ paste0("c", .x$id, " ", .x$nome)), collapse = " | "),
    c_idade = achar("idade do produtor|classe de idade"),
    c_sexo = achar("sexo do produtor|^sexo"),
    c_atividade = achar("classe de atividade|atividade econ"),
    c_grupo_atividade = achar("grupos? de atividade"),
    variavel = if (nrow(var_estab)) as.character(var_estab$id[1]) else NA_character_,
    variavel_nome = if (nrow(var_estab)) var_estab$nome[1] else NA_character_
  )
}

meta <- map_dfr(cand$tabela, function(t) { Sys.sleep(0.3); ler_meta(t) })
if (!nrow(meta)) stop("O serviço de metadados não respondeu. Preencha config/censo.csv à mão.")

meta <- meta %>%
  mutate(
    censo_2017 = str_detect(anos, "2017"),
    tem_municipio = str_detect(niveis, "N6"),
    pontos = 4 * !is.na(c_idade) + 3 * !is.na(c_atividade) + 1 * (!is.na(c_grupo_atividade) & is.na(c_atividade)) +
      2 * !is.na(c_sexo) + 2 * tem_municipio + 1 * !is.na(variavel) + 5 * censo_2017
  ) %>%
  arrange(desc(pontos))

write_csv(meta, "config/candidatas.csv", na = "")
message("\nMelhores candidatas:")
print(meta %>% select(tabela, nome, c_idade, c_atividade, c_sexo, tem_municipio, pontos) %>% head(8), width = 200)

if (!file.exists("config/censo.csv")) {
  melhor <- meta %>% filter(censo_2017, !is.na(c_idade), !is.na(variavel)) %>% slice(1)
  if (!nrow(melhor)) stop("Nenhuma tabela de 2017 com idade e número de estabelecimentos. Confira config/candidatas.csv.")
  cfg <- melhor %>%
    transmute(tabela, nome, variavel, c_idade,
              c_atividade = coalesce(c_atividade, c_grupo_atividade),
              c_sexo, ano = "2017")
  write_csv(cfg, "config/censo.csv", na = "")
  message("\nEscolhida a tabela ", cfg$tabela, ": ", cfg$nome)
  if (is.na(melhor$c_atividade)) message("ATENÇÃO: a tabela não tem classe de atividade; o recorte fica pelo grupo de atividade (mais largo).")
  if (is.na(melhor$c_sexo)) message("ATENÇÃO: a tabela não tem sexo do produtor; o recorte por sexo fica de fora.")
  if (!melhor$tem_municipio) message("ATENÇÃO: a tabela não chega ao município.")
} else {
  message("\nconfig/censo.csv já existe e foi mantido. Apague-o para escolher de novo.")
}
