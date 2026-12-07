# Etapa 6: prepara os dados da página (docs/envelhecimento_no_campo/dados.js).
# A página é estática: lê este arquivo e não depende de servidor.

source("../comum/R/sidra.R")

ind <- read_csv("dados/indicadores/envelhecimento.csv.gz", show_col_types = FALSE,
                col_types = cols(.default = "c", n_65mais = "d", n_jovens_destaque = "d",
                                 razao_destaque = "d", pct_65mais = "d", n_idade_declarada = "d"))
esp <- read_csv("dados/indicadores/municipios_especializados.csv.gz", show_col_types = FALSE,
                col_types = cols(.default = "c", n_municipios = "d", razao_destaque = "d", pct_65mais = "d"))
perfil <- read_csv("dados/indicadores/perfil_municipal.csv.gz", show_col_types = FALSE,
                   col_types = cols(.default = "c", part_valor = "d", pct_65mais_na_atividade = "d",
                                    razao_65_por_menos35_na_atividade = "d"))
cfg <- ler_config("config/censo.csv")

r1 <- function(x) round(x, 1)
sx <- function(s) case_when(str_detect(s, regex("^total", TRUE)) ~ "T",
                            str_detect(s, regex("mulher", TRUE)) ~ "M", TRUE ~ "H")
TOTAL <- "113601"

base <- ind %>% mutate(s = sx(sexo), razao = r1(razao_destaque), pct = r1(pct_65mais))

por_sexo <- function(df, chave) {
  df %>% select(all_of(chave), s, razao, pct, n = n_idade_declarada) %>%
    pivot_wider(names_from = s, values_from = c(razao, pct, n), names_sep = "_")
}

brasil <- base %>% filter(nivel == "brasil", atividade_cod == TOTAL) %>% por_sexo("terr_nome")
grupos <- base %>% filter(nivel == "brasil", atividade_cod != TOTAL) %>% por_sexo("atividade_nome") %>%
  rename(nome = atividade_nome)
regioes <- base %>% filter(nivel == "regiao", atividade_cod == TOTAL) %>% por_sexo("terr_nome") %>% rename(nome = terr_nome)
ufs <- base %>% filter(nivel == "uf", atividade_cod == TOTAL) %>% por_sexo(c("terr_cod", "terr_nome")) %>%
  rename(cod = terr_cod, nome = terr_nome)

especializados <- esp %>%
  mutate(s = sx(sexo), razao = r1(razao_destaque), pct = r1(pct_65mais)) %>%
  filter(recorte == "grupo da cultura") %>%
  select(cultura = terr_cod, n_municipios, s, razao, pct) %>%
  pivot_wider(names_from = s, values_from = c(razao, pct), names_sep = "_")

municipios <- base %>% filter(nivel == "municipio", atividade_cod == TOTAL) %>%
  por_sexo(c("terr_cod", "terr_nome")) %>%
  transmute(c = terr_cod, nm = str_remove(terr_nome, " - [A-Z]{2}$"), uf = substr(terr_cod, 1, 2),
            rT = razao_T, pT = pct_T, rM = razao_M, pM = pct_M, rH = razao_H, pH = pct_H, n = n_T)

grupo_nome <- base %>% distinct(atividade_cod, atividade_nome)
culturas_mun <- perfil %>%
  left_join(grupo_nome, by = c("atividade_censo" = "atividade_cod")) %>%
  transmute(c = terr_cod, p = str_remove(produto, "\\s*\\(.*$|\\*$"), v = part_valor,
            g = atividade_nome, gp = pct_65mais_na_atividade, gr = r1(razao_65_por_menos35_na_atividade))

estimativa <- NULL
if (file.exists("dados/indicadores/estimativa_produtos.csv.gz")) {
  estimativa <- read_csv("dados/indicadores/estimativa_produtos.csv.gz", show_col_types = FALSE,
                         col_types = cols(.default = "c", razao_destaque = "d", pct_65mais = "d",
                                          N_oficial = "d", razao_todos_destaque = "d", cobertura = "d")) %>%
    mutate(s = sx(sexo)) %>%
    left_join(ler_config("config/categorias_produtos.csv") %>%
                select(tabela, produto_cod, categoria, subcategoria, nome_curto),
              by = c("tabela", "produto_cod")) %>%
    mutate(produto = coalesce(nome_curto, produto), categoria = coalesce(categoria, "Outros")) %>%
    mutate(produto_cod = paste(tabela, produto_cod, sep = "-")) %>%
    select(nv = nivel, tc = terr_cod, tn = terr_nome, pc = produto_cod, p = produto, cat = categoria, sub = subcategoria, s,
           j = jovem_destaque, r = razao_destaque, pct = pct_65mais, N = N_oficial, rt = razao_todos_destaque, cob = cobertura) %>%
    mutate(j = if_else(j == "menos de 25", 25L, 35L)) %>%
    mutate(across(c(r, pct, rt), r1), cob = round(cob, 3), p = str_remove(p, "\\s*\\*$")) %>%
    pivot_wider(names_from = s, values_from = c(r, pct, rt), names_sep = "_") %>%
    select(-any_of(c("rt_M", "rt_H", "pct_M", "pct_H")))
}

saida <- list(
  meta = list(tabela_censo = cfg$tabela, ano_pam = max(perfil$ano_pam),
              gerado = format(Sys.Date(), "%d/%m/%Y")),
  brasil = brasil, grupos = grupos, regioes = regioes, ufs = ufs,
  especializados = especializados, estimativa = estimativa,
  categorias = if (file.exists("config/categorias.csv")) ler_config("config/categorias.csv") else NULL,
  municipios = municipios, culturas = culturas_mun
)

dir.create("../docs/envelhecimento_no_campo", recursive = TRUE, showWarnings = FALSE)
js <- paste0("window.DADOS = ", toJSON(saida, dataframe = "rows", na = "null", auto_unbox = TRUE, digits = NA), ";\n")
writeLines(js, "../docs/envelhecimento_no_campo/dados.js", useBytes = TRUE)
message("Página: dados.js com ", nrow(municipios), " municípios (", round(nchar(js, "bytes") / 1024), " KB)")
