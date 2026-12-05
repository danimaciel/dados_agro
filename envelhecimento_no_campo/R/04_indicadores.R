# Etapa 4: indicadores de envelhecimento dos produtores e perfil produtivo municipal.
#
# Para cada território (Brasil, região, UF, município), atividade e sexo:
#   razao_65_por_menos25 = produtores com 65 anos ou mais / produtores com menos de 25
#   razao_65_por_menos35 = produtores com 65 anos ou mais / produtores com menos de 35 (conferência)
#   pct_65mais           = produtores com 65 anos ou mais / produtores com idade declarada x 100
#
# "Produtor" é quem dirige o estabelecimento: o Censo registra um por estabelecimento.
# Valores em sigilo nunca viram zero: o indicador fica vazio e o motivo é registrado.

source("../comum/R/sidra.R")

MIN_JOVENS <- 30   # razão só aparece com pelo menos 30 produtores no denominador
MIN_TOTAL  <- 10   # percentual só aparece com pelo menos 10 produtores com idade declarada

censo <- read_csv("dados/sidra/censo_idade.csv.gz", show_col_types = FALSE,
                  col_types = cols(.default = "c", valor = "d", sigilo = "l"))

faixa_idade <- function(nome) {
  n <- suppressWarnings(as.integer(str_extract(nome, "\\d+")))
  case_when(
    str_detect(nome, regex("^total", TRUE)) ~ "total",
    str_detect(nome, regex("^n.{1,2}o se aplica|sem declara", TRUE)) ~ "nsa",
    str_detect(nome, regex("menor|menos de 25|at.{1,2} 24", TRUE)) & n <= 25 ~ "<25",
    n == 25 ~ "25-34",
    n == 35 ~ "35-44",
    n == 45 ~ "45-54",
    n == 55 ~ "55-64",
    n == 65 ~ "65-74",
    n == 75 ~ "75+",
    TRUE ~ NA_character_
  )
}

faixas <- censo %>% distinct(idade_cod, idade_nome) %>% mutate(faixa = faixa_idade(idade_nome))
write_csv(faixas, "config/faixas_idade.csv")
if (any(is.na(faixas$faixa))) {
  print(filter(faixas, is.na(faixa)))
  stop("Há classes de idade que não reconheci. Ajuste faixa_idade() em R/04_indicadores.R.")
}
if (!all(c("<25", "25-34", "65-74", "75+") %in% faixas$faixa)) {
  stop("A tabela não tem as faixas esperadas (<25, 25-34, 65-74, 75+). Confira config/faixas_idade.csv.")
}

if (!"sexo_nome" %in% names(censo)) censo$sexo_nome <- "Total"
if (!"atividade_nome" %in% names(censo)) { censo$atividade_cod <- "total"; censo$atividade_nome <- "Total" }

# soma que respeita o sigilo: se alguma parcela está em sigilo ou vazia, a soma fica vazia
soma_seg <- function(v, s) if (any(s | is.na(v))) NA_real_ else sum(v)

contagens <- censo %>%
  left_join(faixas, by = c("idade_cod", "idade_nome")) %>%
  filter(!faixa %in% c("total", "nsa")) %>%
  group_by(nivel, terr_cod, terr_nome, atividade_cod, atividade_nome, sexo = sexo_nome) %>%
  summarise(
    n_idade_declarada = soma_seg(valor, sigilo),
    n_menos25 = soma_seg(valor[faixa == "<25"], sigilo[faixa == "<25"]),
    n_menos35 = soma_seg(valor[faixa %in% c("<25", "25-34")], sigilo[faixa %in% c("<25", "25-34")]),
    n_65mais  = soma_seg(valor[faixa %in% c("65-74", "75+")], sigilo[faixa %in% c("65-74", "75+")]),
    tem_sigilo = any(sigilo),
    .groups = "drop"
  )

num <- function(x, d = 1) format(round(x, d), decimal.mark = ",", nsmall = d, trim = TRUE)

# Calcula os indicadores. "jovem" é o corte usado na razão de destaque:
# menos de 25 para Brasil, regiões, UFs e recortes agregados; menos de 35 nos
# municípios, onde os menores de 25 costumam ser poucos demais.
indicadores <- function(cont, jovem) {
  cont %>%
    mutate(
      razao_65_por_menos25 = if_else(n_menos25 >= MIN_JOVENS, n_65mais / n_menos25, NA_real_),
      razao_65_por_menos35 = if_else(n_menos35 >= MIN_JOVENS, n_65mais / n_menos35, NA_real_),
      pct_65mais = if_else(n_idade_declarada >= MIN_TOTAL, 100 * n_65mais / n_idade_declarada, NA_real_),
      jovem_destaque = jovem,
      n_jovens_destaque = if (jovem == "menos de 35") n_menos35 else n_menos25,
      razao_destaque = if (jovem == "menos de 35") razao_65_por_menos35 else razao_65_por_menos25,
      motivo_vazio = case_when(
        is.na(n_65mais) | is.na(n_jovens_destaque) ~ "sigilo do IBGE em alguma faixa",
        n_idade_declarada == 0 ~ "sem produtores nesta atividade",
        n_jovens_destaque < MIN_JOVENS ~ paste0("menos de ", MIN_JOVENS, " produtores com ", jovem, " anos"),
        TRUE ~ ""
      ),
      sujeito = if_else(str_detect(sexo, regex("mulher", TRUE)), "produtora", "produtor"),
      frase = case_when(
        !is.na(razao_destaque) & !is.na(pct_65mais) ~ sprintf(
          "Para cada %s com %s anos, há %s com 65 anos ou mais. Quem tem 65 anos ou mais dirige %s%% dos estabelecimentos.",
          sujeito, jovem, num(razao_destaque), num(pct_65mais)),
        !is.na(pct_65mais) ~ sprintf("Quem tem 65 anos ou mais dirige %s%% dos estabelecimentos.", num(pct_65mais)),
        TRUE ~ ""
      )
    ) %>%
    select(-sujeito)
}

ind <- contagens %>%
  mutate(jovem = if_else(nivel == "municipio", "menos de 35", "menos de 25")) %>%
  group_split(jovem) %>%
  map_dfr(~ indicadores(select(.x, -jovem), unique(.x$jovem))) %>%
  mutate(uf_cod = if_else(nivel == "municipio", substr(terr_cod, 1, 2), NA_character_)) %>%
  relocate(uf_cod, .after = terr_nome) %>%
  arrange(factor(nivel, c("brasil", "regiao", "uf", "municipio")), terr_cod, atividade_cod, sexo)

write_csv(ind, "dados/indicadores/envelhecimento.csv.gz", na = "")
message("Indicadores: ", nrow(ind), " linhas")

# ---- Perfil produtivo municipal (PAM) ligado aos indicadores ----------------
if (file.exists("dados/sidra/pam.csv.gz")) {
  pam <- read_csv("dados/sidra/pam.csv.gz", show_col_types = FALSE,
                  col_types = cols(.default = "c", valor = "d", sigilo = "l"))
  ano_pam <- max(pam$ano)

  # ponte produto da PAM -> classe de atividade do Censo
  ponte <- ler_config("config/ponte_pam_censo.csv")
  ativ <- if (file.exists("config/atividades_censo.csv")) ler_config("config/atividades_censo.csv") else tibble(cod = character(), nome = character())
  produtos <- pam %>% distinct(produto_cod, produto_nome) %>% filter(!str_detect(produto_nome, regex("^total", TRUE)))
  resolver <- function(prod) {
    i <- which(map_lgl(ponte$produto_regex, ~ str_detect(prod, regex(.x, TRUE))))[1]
    if (is.na(i)) return(tibble(atividade_cod = NA, atividade_nome = NA, confianca = NA))
    a <- ativ %>% filter(str_detect(nome, regex(ponte$atividade_regex[i], TRUE))) %>% slice(1)
    tibble(atividade_cod = if (nrow(a)) a$cod else NA, atividade_nome = if (nrow(a)) a$nome else NA,
           confianca = ponte$confianca[i])
  }
  ponte_res <- bind_cols(produtos, map_dfr(produtos$produto_nome, resolver))
  write_csv(ponte_res, "config/ponte_resolvida.csv", na = "")

  # Valor da produção por município e ano. Café Arábica e Canephora já estão
  # dentro de "Café (em grão) Total", então ficam fora para não contar duas vezes.
  valor_mun <- pam %>%
    filter(nivel == "municipio", var_cod == "215",
           !str_detect(produto_nome, regex("^total$|Café \\(em grão\\) (Arábica|Canephora)", TRUE)),
           !is.na(valor), valor > 0) %>%
    group_by(terr_cod, ano) %>%
    mutate(part_valor = 100 * valor / sum(valor), posicao = rank(-valor, ties.method = "first")) %>%
    ungroup() %>%
    left_join(select(ponte_res, produto_cod, atividade_cod), by = "produto_cod")

  ind_mun <- ind %>% filter(nivel == "municipio", str_detect(sexo, regex("^total", TRUE))) %>%
    select(terr_cod, atividade_cod, pct_65mais, razao_destaque)

  perfil <- valor_mun %>%
    filter(ano == ano_pam, posicao <= 3) %>%
    left_join(ind_mun, by = c("terr_cod", "atividade_cod")) %>%
    transmute(terr_cod, terr_nome, uf_cod = substr(terr_cod, 1, 2), ano_pam = ano, posicao,
              produto = produto_nome, valor_mil_reais = valor, part_valor = round(part_valor, 1),
              atividade_censo = atividade_cod, pct_65mais_na_atividade = round(pct_65mais, 1),
              razao_65_por_menos35_na_atividade = round(razao_destaque, 2)) %>%
    arrange(terr_cod, posicao)

  write_csv(perfil, "dados/indicadores/perfil_municipal.csv.gz", na = "")
  message("Perfil municipal: ", n_distinct(perfil$terr_cod), " municípios, PAM ", ano_pam)

  # ---- Municípios especializados ---------------------------------------------
  # Município especializado numa cultura: ela responde por pelo menos LIMIAR_ESPEC%
  # do valor da produção agrícola do município, na PAM de 2017 (mesmo ano do Censo).
  # Para cada cultura com pelo menos MIN_MUN municípios especializados, somamos as
  # contagens do Censo desses municípios, no grupo de atividade da cultura e no total.
  # Não é "o produtor de café", e sim o conjunto dos municípios onde o café domina.
  LIMIAR_ESPEC <- 50
  MIN_MUN <- 10

  espec <- valor_mun %>%
    filter(ano == "2017", posicao == 1, part_valor >= LIMIAR_ESPEC) %>%
    mutate(cultura = str_trim(str_remove(produto_nome, "\\s*\\(.*$|\\*$"))) %>%
    select(terr_cod, terr_nome, cultura, produto_nome, part_valor, atividade_cod)
  write_csv(mutate(espec, part_valor = round(part_valor, 1)),
            "dados/indicadores/municipios_especializados_lista.csv.gz", na = "")

  culturas <- espec %>% count(cultura, atividade_cod, name = "n_municipios") %>% filter(n_municipios >= MIN_MUN)

  cont_mun <- contagens %>% filter(nivel == "municipio")
  agreg <- culturas %>%
    pmap_dfr(function(cultura, atividade_cod, n_municipios) {
      muns <- espec$terr_cod[espec$cultura == cultura]
      cont_mun %>%
        filter(terr_cod %in% muns, .data$atividade_cod %in% c(!!atividade_cod, "113601")) %>%
        group_by(atividade_cod, atividade_nome, sexo) %>%
        summarise(across(c(n_idade_declarada, n_menos25, n_menos35, n_65mais), ~ if (any(is.na(.x))) NA_real_ else sum(.x)),
                  tem_sigilo = any(tem_sigilo), .groups = "drop") %>%
        mutate(nivel = "municipios especializados", terr_cod = cultura,
               terr_nome = paste0("Municípios especializados em ", tolower(cultura)),
               n_municipios = n_municipios,
               recorte = if_else(atividade_cod == "113601", "todas as atividades", "grupo da cultura"))
    })
  esp_ind <- indicadores(agreg, "menos de 25") %>%
    relocate(nivel, terr_cod, terr_nome, n_municipios, recorte) %>%
    arrange(desc(n_municipios), terr_cod, recorte, sexo)
  write_csv(esp_ind, "dados/indicadores/municipios_especializados.csv.gz", na = "")
  message("Municípios especializados: ", nrow(culturas), " culturas com ", MIN_MUN, " municípios ou mais")
}
