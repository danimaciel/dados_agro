# Etapa 4b: estimativa do envelhecimento dos produtores de cada produto.
#
# O Censo não cruza a idade do produtor com o produto. A estimativa junta, em cada
# município, duas coisas que o IBGE publica:
#   N = estabelecimentos com o produto (tabelas 6955 e 6957)
#   a estrutura de idade e sexo dos produtores do grupo de atividade do produto
#   (lavoura permanente ou temporária, tabela 6878)
# e supõe que, dentro do município, quem tem o produto tem a mesma estrutura de
# idade e sexo do seu grupo. Em cada município:
#   estimados(sexo s, faixa f) = N x produtores do grupo com sexo s e faixa f / produtores do grupo
# Somando os municípios, chega-se a Brasil, regiões e UFs.
#
# Quando o grupo não tem produtores com idade declarada no município (ou está em
# sigilo), usa-se a estrutura de todos os produtores do município; a parcela de
# estabelecimentos estimada assim fica registrada em `peso_fallback`.
# Municípios com o número de estabelecimentos do produto em sigilo ficam de fora;
# `cobertura` diz quanto do total oficial do IBGE foi coberto pela soma.
#
# Para comparação, `razao_todos_produtores` repete o método do painel Café em
# Números: todos os produtores, de qualquer atividade, dos municípios que têm o produto.

source("../comum/R/sidra.R")

MIN_JOVENS <- 30
TOTAL_ATIV <- "113601"

censo <- read_csv("dados/sidra/censo_idade.csv.gz", show_col_types = FALSE,
                  col_types = cols(.default = "c", valor = "d", sigilo = "l"))
faixas <- ler_config("config/faixas_idade.csv")
prod <- read_csv("dados/sidra/censo_produtos.csv.gz", show_col_types = FALSE,
                 col_types = cols(.default = "c", valor = "d", sigilo = "l"))

sx <- function(s) case_when(str_detect(s, regex("^total", TRUE)) ~ "T",
                            str_detect(s, regex("mulher", TRUE)) ~ "M", TRUE ~ "H")

# estrutura de idade e sexo por município e grupo (e o total do município)
estr <- censo %>%
  filter(nivel == "municipio") %>%
  left_join(faixas, by = c("idade_cod", "idade_nome")) %>%
  filter(!faixa %in% c("total", "nsa")) %>%
  mutate(s = sx(sexo_nome),
         classe = case_when(faixa == "<25" ~ "j25", faixa == "25-34" ~ "j35",
                            faixa %in% c("65-74", "75+") ~ "v65", TRUE ~ "meio")) %>%
  group_by(terr_cod, atividade_cod, s) %>%
  summarise(sig = any(sigilo | is.na(valor)),
            decl = sum(valor, na.rm = TRUE),
            j25 = sum(valor[classe == "j25"], na.rm = TRUE),
            j35 = sum(valor[classe %in% c("j25", "j35")], na.rm = TRUE),
            v65 = sum(valor[classe == "v65"], na.rm = TRUE), .groups = "drop")

# denominador: produtores do grupo com idade declarada (sexo total)
den <- estr %>% filter(s == "T") %>% transmute(terr_cod, atividade_cod, den = decl, den_sig = sig)

frac <- estr %>%
  left_join(den, by = c("terr_cod", "atividade_cod")) %>%
  mutate(ok = !sig & !den_sig & den > 0,
         f_decl = decl / den, f_j25 = j25 / den, f_j35 = j35 / den, f_v65 = v65 / den) %>%
  select(terr_cod, atividade_cod, s, ok, starts_with("f_"))

frac_grupo <- frac %>% filter(atividade_cod != TOTAL_ATIV)
frac_total <- frac %>% filter(atividade_cod == TOTAL_ATIV) %>% select(-atividade_cod) %>%
  rename_with(~ paste0(.x, "_tot"), c(ok, starts_with("f_")))

# estabelecimentos com cada produto, por município
n_mun <- prod %>%
  filter(nivel == "municipio", !str_detect(produto_nome, regex("^total$", TRUE))) %>%
  transmute(tabela, origem, terr_cod, produto_cod, produto_nome, atividade_cod = grupo_cod, N = valor, N_sig = sigilo)

est_mun <- n_mun %>%
  filter(!N_sig, !is.na(N), N > 0) %>%
  tidyr::crossing(s = c("T", "M", "H")) %>%
  left_join(frac_grupo, by = c("terr_cod", "atividade_cod", "s")) %>%
  left_join(frac_total, by = c("terr_cod", "s")) %>%
  mutate(fallback = !coalesce(ok, FALSE),
         usa = if_else(fallback, coalesce(ok_tot, FALSE), TRUE),
         e_decl = if_else(fallback, N * f_decl_tot, N * f_decl),
         e_j25  = if_else(fallback, N * f_j25_tot,  N * f_j25),
         e_j35  = if_else(fallback, N * f_j35_tot,  N * f_j35),
         e_v65  = if_else(fallback, N * f_v65_tot,  N * f_v65)) %>%
  filter(usa)

# método do painel: todos os produtores dos municípios que têm o produto
todos <- censo %>%
  filter(nivel == "municipio", atividade_cod == TOTAL_ATIV) %>%
  left_join(faixas, by = c("idade_cod", "idade_nome")) %>%
  mutate(s = sx(sexo_nome)) %>%
  group_by(terr_cod, s) %>%
  summarise(t_j25 = sum(valor[faixa == "<25"], na.rm = TRUE),
            t_j35 = sum(valor[faixa %in% c("<25", "25-34")], na.rm = TRUE),
            t_v65 = sum(valor[faixa %in% c("65-74", "75+")], na.rm = TRUE), .groups = "drop")

regiao_de <- function(cod) c("1" = "Norte", "2" = "Nordeste", "3" = "Sudeste", "4" = "Sul", "5" = "Centro-Oeste")[substr(cod, 1, 1)]

nomes_uf <- censo %>% filter(nivel == "uf") %>% distinct(terr_cod, terr_nome)
oficial <- prod %>% filter(nivel != "municipio") %>%
  transmute(nivel, terr_cod, tabela, produto_cod, N_oficial = valor)

agregar <- function(df, nivel, chave) {
  df %>%
    mutate(nivel = nivel, terr_cod = chave(terr_cod)) %>%
    group_by(nivel, terr_cod, tabela, origem, produto_cod, produto_nome, atividade_cod, s) %>%
    summarise(N_usado = sum(N), peso_fallback = sum(N[fallback]) / sum(N),
              est_decl = sum(e_decl), est_menos25 = sum(e_j25), est_menos35 = sum(e_j35),
              est_65mais = sum(e_v65), n_municipios = n_distinct(terr_cod_orig), .groups = "drop")
}
base <- est_mun %>% mutate(terr_cod_orig = terr_cod)
est <- bind_rows(
  agregar(base, "brasil", function(x) rep("1", length(x))),
  agregar(base, "regiao", function(x) substr(x, 1, 1)),
  agregar(base, "uf", function(x) substr(x, 1, 2))
)

comp <- n_mun %>% filter(!N_sig, !is.na(N), N > 0) %>% distinct(terr_cod, tabela, produto_cod) %>%
  inner_join(todos, by = "terr_cod", relationship = "many-to-many")
comp_ag <- bind_rows(
  comp %>% mutate(nivel = "brasil", terr_cod = "1"),
  comp %>% mutate(nivel = "regiao", terr_cod = substr(terr_cod, 1, 1)),
  comp %>% mutate(nivel = "uf", terr_cod = substr(terr_cod, 1, 2))
) %>% group_by(nivel, terr_cod, tabela, produto_cod, s) %>%
  summarise(razao_todos_produtores = if_else(sum(t_j25) >= MIN_JOVENS, sum(t_v65) / sum(t_j25), NA_real_),
            razao_todos_produtores_35 = if_else(sum(t_j35) >= MIN_JOVENS, sum(t_v65) / sum(t_j35), NA_real_), .groups = "drop")

num <- function(x, d = 1) format(round(x, d), decimal.mark = ",", nsmall = d, trim = TRUE)

resultado <- est %>%
  left_join(oficial, by = c("nivel", "terr_cod", "tabela", "produto_cod")) %>%
  left_join(comp_ag, by = c("nivel", "terr_cod", "tabela", "produto_cod", "s")) %>%
  mutate(
    terr_nome = case_when(nivel == "brasil" ~ "Brasil",
                          nivel == "regiao" ~ regiao_de(terr_cod),
                          TRUE ~ nomes_uf$terr_nome[match(terr_cod, nomes_uf$terr_cod)]),
    sexo = c(T = "Total", M = "Mulheres", H = "Homens")[s],
    cobertura = N_usado / N_oficial,
    razao_65_por_menos25 = if_else(est_menos25 >= MIN_JOVENS, est_65mais / est_menos25, NA_real_),
    razao_65_por_menos35 = if_else(est_menos35 >= MIN_JOVENS, est_65mais / est_menos35, NA_real_),
    pct_65mais = if_else(est_decl > 0, 100 * est_65mais / est_decl, NA_real_)
  ) %>%
  # Corte de "jovem" na razão de destaque: menos de 25 anos quando a razão total
  # do produto no território é calculável com esse corte; senão, menos de 35
  # (o mesmo corte para total, mulheres e homens, para que sejam comparáveis).
  group_by(nivel, terr_cod, tabela, produto_cod) %>%
  mutate(jovem_destaque = if_else(any(s == "T" & !is.na(razao_65_por_menos25)), "menos de 25", "menos de 35")) %>%
  ungroup() %>%
  mutate(
    razao_destaque = if_else(jovem_destaque == "menos de 25", razao_65_por_menos25, razao_65_por_menos35),
    razao_todos_destaque = if_else(jovem_destaque == "menos de 25", razao_todos_produtores, razao_todos_produtores_35),
    frase = if_else(!is.na(razao_destaque), sprintf(
      "Estimativa: para cada %s de %s com %s anos, há %s com 65 anos ou mais.",
      if_else(s == "M", "produtora", "produtor"), str_remove(produto_nome, "\\s*(em gr.o|em casca|em am.ndoa|\\().*$"),
      jovem_destaque, num(razao_destaque)), "")
  ) %>%
  select(nivel, terr_cod, terr_nome, tabela, origem, produto_cod, produto = produto_nome, grupo_cod = atividade_cod, sexo,
         n_municipios, N_oficial, N_usado, cobertura, peso_fallback,
         est_decl, est_menos25, est_menos35, est_65mais,
         razao_65_por_menos25, razao_65_por_menos35, jovem_destaque, razao_destaque, pct_65mais,
         razao_todos_produtores, razao_todos_produtores_35, razao_todos_destaque, frase) %>%
  arrange(factor(nivel, c("brasil", "regiao", "uf")), terr_cod, desc(N_oficial), sexo)

write_csv(resultado, "dados/indicadores/estimativa_produtos.csv.gz", na = "")
message("Estimativa por produto: ", n_distinct(resultado$produto_cod), " produtos, ", nrow(resultado), " linhas")
