# Desmatamento nos municípios da Amazônia Legal

Exploração pessoal, por curiosidade, de três perguntas: **que tipos de município existem na Amazônia
quando se olha para o desmatamento e a economia, dá para antecipar quais vão estar entre os que mais
desmatam no ano seguinte, e entrar na lista de municípios prioritários do Ministério do Meio Ambiente
fez alguma diferença?**

Tudo em R, com dados públicos, do download aos gráficos. São 772 municípios da Amazônia Legal, de 2008 a 2026.

## Roteiro

| Script | Pergunta | Método |
|---|---|---|
| [`R/01_base.R`](R/01_base.R) | — | painel município × ano montado a partir das fontes abaixo |
| [`R/02_perfis.R`](R/02_perfis.R) | Que tipos de município existem? | agrupamento: k-means, conferido com o hierárquico (Ward) |
| [`R/03_previsao.R`](R/03_previsao.R) | Quem vai estar entre os 10% que mais desmatam no ano seguinte? | classificação: regressão logística e random forest, com validação espacial e no tempo |
| [`R/04_impacto.R`](R/04_impacto.R) | Entrar na lista de prioritários reduziu o desmatamento? | diferenças em diferenças com entrada escalonada (Sun e Abraham) e com pares de mesma trajetória |
| `app/` | — | painel em Shiny com Plotly (a fazer) |

## O que encontrei

### Perfis

Três grupos, com 84% de concordância entre o k-means e o agrupamento hierárquico:

- **fronteira ativa** (240 municípios): muito desmatamento recente e em alta, mais gado por km² e PIB per capita maior. É o arco do desmatamento, do Pará e Mato Grosso ao Acre e sul do Amazonas;
- **fronteira antiga** (274): muito desmatada até 2007, pouco desmatamento agora, mais gente por km² e PIB per capita menor. Maranhão e leste do Pará;
- **pouco desmatamento registrado** (258): oeste do Amazonas, Amapá, Roraima e também Tocantins.

![Mapa dos perfis](figuras/perfis_mapa.png)

Duas ressalvas. A silhueta é baixa (0,26): os grupos são faixas de um gradiente, não tipos bem
separados. E o PRODES Amazônia mede só o corte de floresta, então o terceiro grupo mistura floresta
conservada com cerrado, onde o desmatamento não aparece nestes dados.

### Previsão

| Modelo | AUC, municípios novos (validação espacial) | AUC, anos futuros (treino até 2020) |
|---|---|---|
| referência: só o desmatamento deste ano | 0,978 | 0,981 |
| regressão logística | 0,982 | 0,983 |
| random forest | 0,981 | 0,981 |

O desmatamento é muito persistente: quem desmatou muito este ano quase sempre desmata muito no
próximo, e essa regra sozinha já acerta quase tudo. Os modelos ganham pouco sobre ela, mesmo entre os
municípios que ainda não estavam no topo (AUC de 0,945 para 0,955). Na previsão para 2027, 14 dos 15
municípios de maior risco já estão na lista do MMA; a exceção é Caracaraí (RR).

### Impacto da lista de prioritários

![Gráfico de evento](figuras/impacto_evento.png)

A comparação direta com os municípios que nunca entraram na lista (painel A) sugere queda de 37% no
desmatamento depois da entrada. Mas o próprio gráfico mostra o problema: o desmatamento dos que
entraram vinha subindo forte nos anos anteriores. É o critério de entrada, que escolhe quem acabou de
ter um pico, e depois de um pico o desmatamento tende a cair de qualquer jeito.

Comparando cada município que entrou com outro que teve a mesma trajetória nos três anos anteriores e
não entrou (painel B), a queda some: **+6%, com intervalo de 95% de −16% a +32%**. Com estes dados,
não encontro efeito da entrada na lista para as turmas de 2009 a 2024.

Três limites:

- a turma de 2008, a maior e a mais estudada, fica de fora: a série municipal do painel do INPE começa
  em 2008, e não há "antes" para ela. É dessa turma que vêm os efeitos encontrados em outros estudos;
- os pares não ficam perfeitos: quem entrou na lista desmatava mais que qualquer município de fora dela;
- são 49 municípios tratados, e o intervalo é largo.

## Fontes

| Dado | Fonte |
|---|---|
| Desmatamento anual por município | PRODES/INPE, painel do [TerraBrasilis](https://terrabrasilis.dpi.inpe.br/app/dashboard/deforestation/biomes/legal_amazon/rates) |
| Municípios prioritários | Seixas, H. T. (2026). *Lista de municípios prioritários no combate ao desmatamento na Amazônia e Cerrado*, v2.0.0. Zenodo. [doi:10.5281/zenodo.24092794](https://doi.org/10.5281/zenodo.24092794) (MIT) |
| População, PIB e rebanho bovino | IBGE, [SIDRA](https://sidra.ibge.gov.br) (tabelas 6579, 5938 e 3939) |
| Limites municipais | IBGE, [API de malhas](https://servicodados.ibge.gov.br/api/docs/malhas) |

## Como rodar

Instale os pacotes listados em [`DESCRIPTION`](DESCRIPTION) e rode os scripts em ordem, a partir da
raiz do projeto:

```r
source("R/01_base.R")     # baixa os dados (em data-raw/) e monta data/painel.csv
source("R/02_perfis.R")
source("R/03_previsao.R")
source("R/04_impacto.R")
```

As figuras saem em `figuras/` e as tabelas em `data/`.

## Próximos passos

- painel em Shiny com Plotly;
- uso e cobertura da terra do MapBiomas, para enxergar o cerrado;
- dados de saúde do DATASUS nos perfis.

## Licença

Código sob MIT. Os dados seguem as licenças das fontes.
