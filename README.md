# dados_agro

Página: https://danimaciel.github.io/dados_agro/

Projetos de dados abertos sobre a agropecuária brasileira, feitos com fontes públicas (IBGE e outras). Cada projeto fica na sua pasta, com scripts, configuração, dados e documentação próprios, e atualiza sozinho pelo GitHub Actions.

## Projetos

| Projeto | Pergunta | Fontes |
|---|---|---|
| [Envelhecimento no campo](envelhecimento_no_campo/) | Quantos produtores de 65 anos ou mais existem para cada produtor jovem, por atividade, sexo e município? | Censo Agropecuário 2017, PAM |

## Organização

```
comum/R/            funções compartilhadas (acesso à API SIDRA do IBGE, tratamento de sigilo)
<projeto>/          scripts, config, dados e README de cada projeto
.github/workflows/  um agendamento por projeto
```

Para rodar um projeto no RStudio, abra o arquivo `.Rproj` da pasta dele e execute `source("rodar.R")`.

## Uso dos dados

Os dados de origem são públicos e pertencem às instituições que os produzem. Os valores omitidos por sigilo nas fontes nunca são tratados como zero. Cada projeto explica no seu README o recorte, as escolhas de método e os limites.
