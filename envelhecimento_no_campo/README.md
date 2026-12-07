# Envelhecimento no campo

Quantos produtores mais velhos existem para cada produtor jovem, em cada atividade agrícola, em cada município do Brasil? E como isso muda entre mulheres e homens?

Este projeto calcula, a partir do Censo Agropecuário 2017 do IBGE:

- **Razão de envelhecimento**: para cada produtor jovem, quantos têm 65 anos ou mais. "Jovem" é quem tem menos de 25 anos no Brasil, nas regiões, nas UFs e nos municípios especializados, e quem tem menos de 35 anos nos municípios (veja Escolhas de método).
- **Percentual de 65 anos ou mais**: parcela dos estabelecimentos dirigidos por quem tem 65 anos ou mais.

Os dois aparecem por grupo de atividade econômica do estabelecimento, por sexo do produtor (total, mulheres e homens) e por território (Brasil, Grandes Regiões, UFs e municípios). Junto, o perfil produtivo de cada município, pela Produção Agrícola Municipal (PAM), mostra as principais culturas e o envelhecimento no grupo de atividade de cada uma. E, para chegar mais perto das culturas, o projeto calcula os indicadores para os **municípios especializados**: aqueles em que uma cultura responde por pelo menos metade do valor da produção agrícola.

Exemplo de leitura: *"Para cada produtora com menos de 25 anos, há 4,2 com 65 anos ou mais. Quem tem 65 anos ou mais dirige 31,5% dos estabelecimentos."* (número ilustrativo)

Página: https://danimaciel.github.io/dados_agro/envelhecimento_no_campo/

## Como rodar

No RStudio, abra `envelhecimento_no_campo.Rproj` e execute:

```r
source("rodar.R")
```

O script instala os pacotes que faltarem e roda as cinco etapas:

| Etapa | Script | O que faz |
|---|---|---|
| 1 | `R/01_descobrir_tabelas.R` | Procura no IBGE as tabelas do Censo 2017 que cruzam idade do produtor com atividade e sexo, e escolhe a melhor (`config/censo.csv`). Só roda na primeira vez. |
| 2 | `R/02_coletar_censo.R` | Coleta o número de estabelecimentos por idade, atividade e sexo, para Brasil, regiões, UFs e municípios. |
| 3 | `R/03_coletar_pam.R` | Coleta a PAM (área colhida e valor da produção) de 2017 e do último ano. |
| 3b | `R/03b_coletar_produtos.R` | Coleta o número de estabelecimentos com cada produto ou espécie, por município, nas tabelas listadas em `config/produtos_censo.csv`: lavouras (6955, 6957), horticultura (6953), floricultura (6951), espécies da pecuária (6907), leite, ovos, lã e apicultura (6912, 6918, 6928, 6930, 6940, 6935), aquicultura (6938), silvicultura (6945) e extração vegetal (6949). |
| 4 | `R/04_indicadores.R` | Calcula os indicadores e o perfil produtivo municipal. |
| 4b | `R/04b_estimativa_produtos.R` | Estima o envelhecimento dos produtores de cada produto. |
| 5 | `R/05_conferir.R` | Refaz as contas a partir dos dados brutos e para se algo não bater. |
| 6 | `R/06_pagina.R` | Prepara os dados da página (`docs/envelhecimento_no_campo/dados.js`). |

A coleta municipal faz algumas centenas de pedidos ao IBGE e pode levar de 30 minutos a uma hora.

Também dá para rodar pelo GitHub: na aba **Actions**, escolha "Envelhecimento no campo - atualizar dados" e clique em **Run workflow**. A atualização automática roda a cada três meses. Para recoletar só as tabelas de produtos e espécies, marque a opção "Recoletar só as tabelas de produtos e espécies" ao disparar.

## Saídas

- `dados/indicadores/envelhecimento.csv.gz`: um indicador por território, atividade e sexo, com as contagens, a frase pronta e, quando vazio, o motivo.
- `dados/indicadores/perfil_municipal.csv.gz`: as três culturas de maior valor de produção em cada município (PAM do último ano) e o envelhecimento no grupo de atividade correspondente do Censo.
- `dados/indicadores/municipios_especializados.csv.gz`: indicadores do conjunto de municípios especializados em cada cultura, no grupo de atividade da cultura e em todas as atividades.
- `dados/indicadores/estimativa_produtos.csv.gz`: estimativa do envelhecimento dos produtores de cada produto, para Brasil, regiões e UFs, com a comparação com o método mais largo (todos os produtores dos municípios que têm o produto).
- `dados/indicadores/municipios_especializados_lista.csv.gz`: quais municípios entram em cada cultura, com a participação dela no valor da produção.
- `dados/sidra/`: os dados brutos do IBGE, como vieram.
- `dados/metadados/situacao_coleta.csv`: quando cada fonte foi atualizada e se houve problema.

## Escolhas de método

- **Quem é o "produtor"**: a pessoa que dirige o estabelecimento. O Censo registra um produtor por estabelecimento, então o indicador mede o envelhecimento de quem dirige, não de todas as pessoas que trabalham.
- **Faixas de idade**: o Censo 2017 divulga a idade em classes (menos de 25, 25 a 34, 35 a 44, 45 a 54, 55 a 64, 65 a 74, 75 ou mais). Por isso o corte dos mais velhos é 65.
- **Quem é "jovem"**: no município típico há só 6 produtores com menos de 25 anos, e a razão com esse corte só seria calculável em 942 dos 5.563 municípios. Por isso, nos municípios, a razão de destaque (`razao_destaque`) usa os menores de 35 (calculável em 3.462 municípios). Nos demais níveis, usa os menores de 25. As duas razões estão sempre no arquivo (`razao_65_por_menos25` e `razao_65_por_menos35`), e a coluna `jovem_destaque` diz qual corte foi usado.
- **Denominador pequeno**: a razão só aparece quando há pelo menos 30 jovens no denominador; o percentual, quando há pelo menos 10 produtores com idade declarada. Os limites ficam no início de `R/04_indicadores.R`.
- **Municípios especializados**: a cultura precisa responder por pelo menos 50% do valor da produção agrícola do município na PAM de 2017 (mesmo ano do Censo), e só entram culturas com pelo menos 10 municípios. Café Arábica e Canephora são contados dentro do café total. O resultado descreve o conjunto dos municípios onde a cultura domina, não os produtores daquela cultura.
- **Sigilo**: valores omitidos pelo IBGE (X) nunca viram zero. O indicador fica vazio e o motivo é registrado.
- **Regiões e UFs** vêm direto do IBGE, nunca da soma de municípios.
- **"Não se aplica"** (estabelecimentos sem produtor com idade, como os de governos e instituições) fica fora do denominador.

- **Estimativa por produto**: em cada município, os estabelecimentos com o produto ou a espécie (contando como atividade principal ou não) recebem a estrutura de idade e sexo dos produtores do grupo de atividade correspondente: lavoura permanente ou temporária, horticultura e floricultura, pecuária (espécies e produtos de origem animal), aquicultura, florestas plantadas (silvicultura) ou florestas nativas (extração vegetal). A soma dos municípios dá UF, região e Brasil. A suposição é que, dentro do município, quem tem o produto tem a mesma estrutura de idade e sexo dos demais produtores do seu grupo. Onde o grupo não tem produtores com idade declarada, usa-se a estrutura de todos os produtores do município (`peso_fallback` mostra quanto). Municípios com o número de estabelecimentos em sigilo ficam de fora (`cobertura` mostra quanto do total oficial entrou). A razão de destaque (`razao_destaque`) usa os menores de 25 anos quando a razão total do produto no território é calculável com esse corte, e os menores de 35 quando não é; `jovem_destaque` diz qual corte foi usado, sempre o mesmo para total, mulheres e homens. A coluna `razao_todos_produtores` repete o método mais largo, usado no painel Café em Números: todos os produtores, de qualquer atividade, dos municípios que têm o produto.

- **Categorias de produto**: `config/categorias_produtos.csv` liga cada produto do Censo a uma categoria, subcategoria, nome curto e produto correspondente da PAM; `config/categorias.csv` traz a definição de cada categoria e o grupo correspondente na Classificação Central de Produtos (CPC 2.1) da ONU, usada pela FAO, da qual as categorias foram adaptadas. São usadas nos filtros da página.

## Limites

- **Grupo de atividade, não cultura.** Nas tabelas públicas do Censo 2017, a idade do produtor só cruza com o **grupo** de atividade econômica principal (lavoura temporária, lavoura permanente, horticultura e floricultura, pecuária, florestas, aquicultura, pesca, sementes e mudas). Nenhuma tabela com idade abre a classe de atividade (café, soja, laranja...). O recorte por cultura da PAM não tem idade do produtor; a ligação entre os dois é feita por `config/ponte_pam_censo.csv` e é aproximada. A lista de tabelas avaliadas está em `config/candidatas.csv`.
- **Anos diferentes.** O Censo é de 2017; a PAM do perfil municipal é do último ano disponível. A PAM de 2017 também é coletada, para quem quiser comparar na mesma base.
- **Direção pelo casal.** Quando o casal dirige junto, o Censo costuma registrar o homem. A participação das mulheres na direção fica subestimada.
- O Censo Agropecuário 2027 deve trazer dados novos e um tema de sucessão rural; o projeto foi montado para receber a nova tabela trocando só `config/censo.csv`.

## Fontes

- IBGE, Censo Agropecuário 2017, via API SIDRA (tabela registrada em `config/censo.csv`).
- IBGE, Produção Agrícola Municipal, tabela 5457.
