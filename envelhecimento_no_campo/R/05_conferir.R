# Etapa 5: conferência. Refaz as contas a partir dos dados brutos e para com erro
# se algo não bater. Rode sempre antes de publicar.

source("../comum/R/sidra.R")

censo <- read_csv("dados/sidra/censo_idade.csv.gz", show_col_types = FALSE,
                  col_types = cols(.default = "c", valor = "d", sigilo = "l"))
ind <- read_csv("dados/indicadores/envelhecimento.csv.gz", show_col_types = FALSE,
                col_types = cols(.default = "c", n_idade_declarada = "d", n_menos25 = "d",
                                 n_menos35 = "d", n_65mais = "d", razao_65_por_menos25 = "d",
                                 razao_65_por_menos35 = "d", pct_65mais = "d", razao_destaque = "d"))
faixas <- ler_config("config/faixas_idade.csv")
erros <- character()
checar <- function(ok, msg) if (!isTRUE(ok)) erros <<- c(erros, msg)

# 1. As faixas somam o total do IBGE (descontado "não se aplica") no Brasil
b <- censo %>% filter(nivel == "brasil") %>% left_join(faixas, by = c("idade_cod", "idade_nome"))
grupos <- intersect(c("atividade_cod", "sexo_cod"), names(b))
soma <- b %>% group_by(across(all_of(grupos))) %>%
  summarise(total = sum(valor[faixa == "total"]), nsa = sum(valor[faixa == "nsa"]),
            faixas = sum(valor[!faixa %in% c("total", "nsa")]), sig = any(sigilo), .groups = "drop") %>%
  filter(!sig, total > 0)
if (nrow(soma) && any(b$faixa == "total")) {
  checar(all(abs(soma$total - soma$nsa - soma$faixas) < 1), "Brasil: faixas de idade não somam o total do IBGE")
}

# 2. Recalcula os indicadores do Brasil a partir do bruto
rb <- b %>%
  group_by(across(all_of(grupos))) %>%
  summarise(n65 = sum(valor[faixa %in% c("65-74", "75+")]), n25 = sum(valor[faixa == "<25"]),
            decl = sum(valor[!faixa %in% c("total", "nsa")]), .groups = "drop")
ib <- ind %>% filter(nivel == "brasil")
checar(isTRUE(all.equal(sort(rb$n65), sort(ib$n_65mais))), "Brasil: contagem de 65+ não bate com o bruto")
checar(isTRUE(all.equal(sort(rb$n25), sort(ib$n_menos25))), "Brasil: contagem de menores de 25 não bate com o bruto")

# 3. Limites e coerência
checar(all(ind$pct_65mais >= 0 & ind$pct_65mais <= 100, na.rm = TRUE), "Percentual fora de 0 a 100")
checar(all(ind$razao_65_por_menos25 >= 0, na.rm = TRUE), "Razão negativa")
checar(all(ind$n_menos25 <= ind$n_menos35, na.rm = TRUE), "Menores de 25 maiores que menores de 35")

# 4. Nenhum indicador calculado sobre valor em sigilo
sig <- ind %>% filter((is.na(n_65mais) | is.na(n_menos25)) & !is.na(razao_65_por_menos25))
checar(nrow(sig) == 0, "Indicador calculado com parcela em sigilo")

# 5. Todo vazio tem motivo, e o corte de jovens é 25 nos agregados e 35 nos municípios
checar(all(ind$jovem_destaque[ind$nivel == "municipio"] == "menos de 35") &&
         all(ind$jovem_destaque[ind$nivel != "municipio"] == "menos de 25"), "Corte de jovens trocado")
semmotivo <- ind %>% filter(is.na(razao_destaque), is.na(motivo_vazio) | motivo_vazio == "")
checar(nrow(semmotivo) == 0, "Razão vazia sem motivo registrado")

# 6. Municípios especializados: as contagens somadas batem com os municípios da lista
if (file.exists("dados/indicadores/municipios_especializados.csv.gz")) {
  esp <- read_csv("dados/indicadores/municipios_especializados.csv.gz", show_col_types = FALSE,
                  col_types = cols(.default = "c", n_65mais = "d", n_municipios = "d"))
  lista <- read_csv("dados/indicadores/municipios_especializados_lista.csv.gz", show_col_types = FALSE,
                    col_types = cols(.default = "c"))
  cult <- esp$terr_cod[1]
  muns <- lista$terr_cod[lista$cultura == cult]
  checar(length(muns) == esp$n_municipios[1], "Especializados: número de municípios não bate com a lista")
  bruto <- censo %>% left_join(faixas, by = c("idade_cod", "idade_nome")) %>%
    filter(nivel == "municipio", terr_cod %in% muns, atividade_cod == "113601",
           str_detect(sexo_nome, regex("^total", TRUE)), faixa %in% c("65-74", "75+"))
  alvo <- esp %>% filter(terr_cod == cult, recorte == "todas as atividades", str_detect(sexo, regex("^total", TRUE)))
  checar(abs(sum(bruto$valor) - alvo$n_65mais) < 1, "Especializados: soma de 65+ não bate com o bruto")
}

# 7. Estimativa por produto: mulheres + homens = total, cobertura até 100%, percentuais válidos
if (file.exists("dados/indicadores/estimativa_produtos.csv.gz")) {
  ep <- read_csv("dados/indicadores/estimativa_produtos.csv.gz", show_col_types = FALSE,
                 col_types = cols(.default = "c", est_65mais = "d", est_menos25 = "d", cobertura = "d", pct_65mais = "d"))
  soma <- ep %>% group_by(nivel, terr_cod, tabela, produto_cod) %>%
    summarise(d65 = est_65mais[sexo == "Total"] - sum(est_65mais[sexo != "Total"]),
              d25 = est_menos25[sexo == "Total"] - sum(est_menos25[sexo != "Total"]), .groups = "drop")
  checar(all(abs(soma$d65) < 0.01 & abs(soma$d25) < 0.01), "Estimativa: mulheres + homens não somam o total")
  checar(all(ep$cobertura <= 1.01, na.rm = TRUE), "Estimativa: soma municipal maior que o total oficial")
  checar(all(ep$pct_65mais >= 0 & ep$pct_65mais <= 100, na.rm = TRUE), "Estimativa: percentual fora de 0 a 100")
  corte <- ep %>% group_by(nivel, terr_cod, tabela, produto_cod) %>% summarise(n = n_distinct(jovem_destaque), .groups = "drop")
  checar(all(corte$n == 1), "Estimativa: corte de jovens diferente entre total, mulheres e homens")
}

if (length(erros)) {
  stop("A conferência falhou:\n- ", paste(erros, collapse = "\n- "))
}
message("Conferência ok: ", nrow(ind), " linhas de indicadores.")
