# Funções comuns de acesso à API SIDRA do IBGE, usadas por todos os projetos do repositório.
# Os scripts rodam a partir da pasta do projeto e carregam este arquivo com
# source("../comum/R/sidra.R"). Caminhos como "dados/..." são relativos à pasta do projeto.

suppressPackageStartupMessages({
  library(httr)
  library(jsonlite)
  library(dplyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(tidyr)
})

invisible(suppressWarnings(tryCatch(Sys.setlocale("LC_CTYPE", "C.UTF-8"), error = function(e) NULL)))

UA <- "envelhecimento-no-campo (github.com/danimaciel)"
LIMITE_FALHAS_CONEXAO <- 2
.falhas_conexao <- 0

# GET com novas tentativas para 5xx, 429 e queda de conexão.
# Erro 4xx (exceto 429) para na hora: o pedido está errado.
ibge_get <- function(url, tentativas = 4) {
  if (.falhas_conexao >= LIMITE_FALHAS_CONEXAO) {
    stop("IBGE fora do ar nesta execução (duas falhas de conexão seguidas).")
  }
  for (i in seq_len(tentativas)) {
    resp <- tryCatch(
      GET(url, user_agent(UA), timeout(180)),
      error = function(e) e
    )
    if (inherits(resp, "error")) {
      message("  conexão falhou (", i, "/", tentativas, "): ", conditionMessage(resp))
      if (i == tentativas) {
        .falhas_conexao <<- .falhas_conexao + 1
        stop("Sem conexão com o IBGE: ", url)
      }
      Sys.sleep(5 * 2^(i - 1))
      next
    }
    .falhas_conexao <<- 0
    st <- status_code(resp)
    if (st == 200) return(content(resp, as = "text", encoding = "UTF-8"))
    if (st >= 400 && st < 500 && st != 429) {
      stop("Pedido recusado pela API (HTTP ", st, "): ", url, "\n",
           substr(content(resp, as = "text", encoding = "UTF-8"), 1, 300))
    }
    message("  HTTP ", st, ", nova tentativa (", i, "/", tentativas, ")")
    Sys.sleep(5 * 2^(i - 1))
  }
  stop("Falhou depois de ", tentativas, " tentativas: ", url)
}

# Converte a resposta JSON da API de valores numa tabela com nomes estáveis.
# A primeira linha da resposta são os rótulos das colunas.
sidra_parse <- function(txt) {
  lst <- fromJSON(txt, simplifyVector = FALSE)
  if (length(lst) < 2) return(tibble())
  cab <- unlist(lst[[1]])
  df <- bind_rows(map(lst[-1], ~ as_tibble(map(.x, ~ if (is.null(.x)) NA_character_ else as.character(.x)))))
  # nome estável para cada coluna, a partir do rótulo
  novo <- names(df)
  for (k in names(cab)) {
    rot <- cab[[k]]
    sufixo <- if (str_detect(k, "C$")) "_cod" else "_nome"
    base <- case_when(
      k %in% c("D1C", "D1N") ~ "terr",
      str_detect(rot, regex("^Vari", TRUE)) ~ "var",
      str_detect(rot, regex("^Ano", TRUE)) ~ "ano",
      str_detect(rot, regex("\\bidade\\b", TRUE)) ~ "idade",
      str_detect(rot, regex("sexo", TRUE)) ~ "sexo",
      str_detect(rot, regex("atividade", TRUE)) ~ "atividade",
      str_detect(rot, regex("^produto|^esp.cie", TRUE)) ~ "produto",
      TRUE ~ NA_character_
    )
    if (k == "V") novo[names(df) == k] <- "valor_bruto"
    else if (k == "MN") novo[names(df) == k] <- "unidade"
    else if (!is.na(base) && str_detect(k, "^D\\d[CN]$") && !paste0(base, sufixo) %in% novo) {
      novo[names(df) == k] <- paste0(base, sufixo)
    }
  }
  names(df) <- novo
  manter <- intersect(
    c("terr_cod", "terr_nome", "var_cod", "var_nome", "ano_cod",
      "idade_cod", "idade_nome", "sexo_cod", "sexo_nome",
      "atividade_cod", "atividade_nome", "produto_cod", "produto_nome",
      "unidade", "valor_bruto"),
    names(df))
  df <- df[, manter]
  if ("ano_cod" %in% names(df)) df <- rename(df, ano = ano_cod)
  tratar_simbolos(df)
}

# Símbolos do IBGE: X = sigilo (nunca vira zero), - = zero, .. e ... = vazio.
tratar_simbolos <- function(df) {
  df %>%
    mutate(
      sigilo = valor_bruto == "X",
      valor = case_when(
        valor_bruto == "-" ~ 0,
        valor_bruto %in% c("X", "..", "...", "") | is.na(valor_bruto) ~ NA_real_,
        TRUE ~ suppressWarnings(as.numeric(valor_bruto))
      )
    )
}

sidra_valores <- function(tabela, territorio, variaveis, periodo, classes = character()) {
  url <- paste0("https://apisidra.ibge.gov.br/values/t/", tabela, "/", territorio,
                "/v/", variaveis, "/p/", periodo,
                if (length(classes)) paste0("/", paste(classes, collapse = "/")) else "",
                "?formato=json")
  url <- gsub(" ", "%20", url)
  sidra_parse(ibge_get(url))
}

# Lista as categorias de uma classificação com uma consulta pequena (Brasil, 1 período).
sidra_categorias <- function(tabela, classe, variavel = "allxp", periodo = "last 1") {
  url <- gsub(" ", "%20", paste0("https://apisidra.ibge.gov.br/values/t/", tabela, "/n1/all/v/", variavel,
                                 "/p/", periodo, "/c", classe, "/all?formato=json"))
  lst <- fromJSON(ibge_get(url), simplifyVector = FALSE)
  cab <- unlist(lst[[1]])
  linhas <- lst[-1]
  # a classificação pedida é a única dimensão com mais de uma categoria;
  # as outras classificações vêm só no total
  dims <- setdiff(grep("^D\\d+C$", names(cab), value = TRUE), "D1C")
  n_cat <- map_int(dims, function(d) n_distinct(map_chr(linhas, ~ .x[[d]] %||% "")))
  d <- dims[which.max(n_cat)]
  dn <- sub("C$", "N", d)
  distinct(tibble(cod = map_chr(linhas, ~ .x[[d]]), nome = map_chr(linhas, ~ .x[[dn]])))
}

ufs_codigos <- c(11:17, 21:29, 31:33, 35, 41:43, 50:53)

ler_config <- function(arq) read_csv(arq, show_col_types = FALSE, col_types = cols(.default = "c"))

# Grava só se a base nova for boa: tem linhas e não encolheu mais de 20%.
gravar_seguro <- function(df, arq, colunas_obrig, encolhe_max = 0.2) {
  if (!nrow(df)) return("mantida versão anterior: base nova vazia")
  falta <- setdiff(colunas_obrig, names(df))
  if (length(falta)) return(paste("mantida versão anterior: faltam colunas", paste(falta, collapse = ", ")))
  if (file.exists(arq)) {
    n_ant <- nrow(read_csv(arq, show_col_types = FALSE, col_types = cols(.default = "c")))
    if (nrow(df) < (1 - encolhe_max) * n_ant) {
      return(sprintf("mantida versão anterior: base nova tem %d linhas, anterior %d", nrow(df), n_ant))
    }
  }
  tmp <- paste0(arq, ".tmp.csv.gz")
  write_csv(df, tmp, na = "")
  file.rename(tmp, arq)
  "atualizada"
}

registrar_situacao <- function(fonte, arquivo, situacao, linhas = NA) {
  arq <- "dados/metadados/situacao_coleta.csv"
  nova <- tibble(
    fonte = fonte, arquivo = arquivo, situacao = situacao, linhas = linhas,
    data_hora = format(Sys.time(), tz = "America/Sao_Paulo", "%Y-%m-%d %H:%M")
  )
  nova <- mutate(nova, across(everything(), as.character))
  if (file.exists(arq)) {
    ant <- read_csv(arq, show_col_types = FALSE, col_types = cols(.default = "c"))
    nova <- bind_rows(filter(ant, .data$fonte != !!fonte), nova)
  }
  write_csv(nova, arq)
  message(fonte, ": ", situacao)
}
