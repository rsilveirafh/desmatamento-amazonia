# -----------------------------------------------------------------------------
# 03_previsao.R
# Classificação: dá para antecipar quais municípios vão estar entre os que
# mais desmatam no ano seguinte?
#
# A pergunta, em termos de modelo: com o que se sabe de um município no ano t,
# prever se ele vai estar entre os 10% que mais desmataram no ano t + 1.
#
# Entrada: data/painel.csv (do 01_base.R)
# Saídas:
#   - data/previsao_metricas.csv        (desempenho de cada modelo)
#   - data/previsao_2027.csv            (risco previsto para o ano seguinte ao último dado)
#   - figuras/previsao_importancia.png  (quais variáveis mais pesam)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)         # manipulação de dados
library(ggplot2)       # gráficos
library(here)          # caminhos a partir da raiz do projeto
library(purrr)         # repetir uma função para vários itens (map)
library(ranger)        # random forest
library(readr)         # leitura e escrita de .csv
library(sf)            # pontos dos municípios, para a validação espacial
library(spatialsample) # validação cruzada em blocos espaciais
library(tidyr)         # completar e pivotar tabelas
library(yardstick)     # métricas de classificação (AUC)

set.seed(42) # random forest e sorteio dos blocos: resultado repetível


# 1. Banco de dados ----

painel <- read_csv(here("data/painel.csv"), show_col_types = FALSE) |>
	arrange(cod_ibge, ano)


# 2. Variáveis do modelo ----

# 2.1. O que se sabe no ano t (as variáveis explicativas)
#
#   desmat_t, desmat_t1, desmat_t2 : desmatamento no ano t e nos dois anteriores
#                                    (log, porque poucos municípios desmatam muito)
#   desmat_acumulado_pct           : % do município já desmatada até o ano t
#   area                           : tamanho do município (log)
#   dens_pop                       : habitantes por km² (log)
#   bovinos_km2                    : cabeças de gado por km² (log)
#   pib_per_capita                 : PIB por pessoa (log); o IBGE só publicou até
#                                    2023, então nos anos seguintes repito o de 2023
#   prioritario                    : se o município estava na lista do MMA no ano t
#
# A latitude e a longitude ficam de fora das variáveis: elas só servem para
# montar os blocos da validação espacial (seção 3).

base_modelo <- painel |>
	group_by(cod_ibge) |>
	fill(pib_mil_reais, bovinos, .direction = "down") |>
	mutate(
		desmat_t = log1p(desmat_km2),
		desmat_t1 = lag(desmat_t, 1),
		desmat_t2 = lag(desmat_t, 2),
		desmat_acumulado_pct = 100 * (desmat_ate_2007_km2 + cumsum(desmat_km2)) / area_mun_km2,
		area = log(area_mun_km2),
		dens_pop = log1p(populacao / area_mun_km2),
		bovinos_km2 = log1p(bovinos / area_mun_km2),
		pib_per_capita = log(1000 * pib_mil_reais / populacao),
		# o que se quer prever: o desmatamento do ano seguinte
		desmat_proximo = lead(desmat_km2, 1),
		ano_proximo = ano + 1
	) |>
	ungroup()

# 2.2. O alvo: estar entre os 10% que mais desmataram no ano seguinte
# (o corte é feito dentro de cada ano, porque o total varia muito de ano a ano)
base_modelo <- base_modelo |>
	mutate(
		corte_10pct = quantile(desmat_proximo, 0.9, na.rm = TRUE),
		alto_proximo = factor(desmat_proximo >= corte_10pct, levels = c(TRUE, FALSE),
							  labels = c("sim", "nao")),
		.by = ano_proximo
	) |>
	# e se ele já estava entre os 10% no próprio ano t (para separar os "novos")
	mutate(
		alto_atual = desmat_km2 >= quantile(desmat_km2, 0.9, na.rm = TRUE),
		.by = ano
	)

explicativas <- c("desmat_t", "desmat_t1", "desmat_t2", "desmat_acumulado_pct",
				  "area", "dens_pop", "bovinos_km2", "pib_per_capita", "prioritario")

# linhas completas: precisa de dois anos de histórico (começa em 2010) e do
# ano seguinte conhecido (vai até 2025, que prevê 2026)
completa <- base_modelo |>
	filter(if_all(all_of(c(explicativas, "desmat_proximo")), \(x) !is.na(x) & is.finite(x)))


# 3. Como medir se o modelo é bom ----

# Duas validações, porque cada uma responde a uma pergunta diferente:
#
# 3.1. Validação espacial (municípios novos): separo os municípios em blocos
#      geográficos e, a cada rodada, treino sem um bloco e testo nele. Mede se o
#      modelo funciona numa região que ele nunca viu. Se eu sorteasse municípios
#      soltos, vizinhos (que se parecem) cairiam no treino e no teste ao mesmo
#      tempo, e o desempenho pareceria melhor do que é.
#
# 3.2. Validação no tempo (anos futuros): treino com os anos até 2020 e testo
#      de 2021 a 2025 (prevendo 2022 a 2026). É o uso real: prever o ano que vem
#      com o que aconteceu até agora.
#
# Em cada uma comparo três modelos:
#   - referência: só o desmatamento do ano t (quem desmatou muito este ano
#     desmata muito no próximo). Um modelo só vale a pena se bater esta regra.
#   - regressão logística com todas as variáveis
#   - random forest com todas as variáveis

formula_modelo <- reformulate(explicativas, response = "alto_proximo")

# função acessória: treina os modelos num pedaço e devolve as probabilidades
# previstas no outro pedaço
treina_e_preve <- function(treino, teste) {
	logistica <- glm(formula_modelo, data = treino, family = binomial)
	floresta <- ranger(formula_modelo, data = treino, probability = TRUE,
					   num.trees = 500, min.node.size = 20)

	teste |>
		mutate(
			# o glm modela a chance do segundo nível ("nao"), por isso o 1 -
			prob_logistica = 1 - predict(logistica, newdata = teste, type = "response"),
			prob_floresta = predict(floresta, data = teste)$predictions[, "sim"],
			prob_referencia = desmat_t # só ordena; não precisa ser probabilidade
		)
}

# função acessória: calcula a AUC de cada modelo.
# AUC = chance de o modelo dar risco maior a um município que de fato ficou nos
# 10% do que a um que não ficou (0,5 = sorteio; 1 = perfeito).
# Também calculo a "precisão nos 10% de maior risco": dos municípios que o
# modelo põe no topo, quantos de fato ficaram entre os que mais desmataram.
#
# A pergunta difícil fica numa coluna à parte (auc_novos): entre os municípios
# que NÃO estavam nos 10% no ano t, o modelo acha os que vão entrar no ano
# seguinte? Aqui a regra "quem desmatou muito vai continuar" ajuda menos.
avalia <- function(previsoes, validacao) {
	previsoes |>
		pivot_longer(starts_with("prob_"), names_to = "modelo", values_to = "prob",
					 names_prefix = "prob_") |>
		group_by(modelo) |>
		summarise(
			auc = roc_auc_vec(alto_proximo, prob),
			auc_pr = pr_auc_vec(alto_proximo, prob),
			precisao_top10 = mean(alto_proximo[prob >= quantile(prob, 0.9)] == "sim"),
			auc_novos = roc_auc_vec(alto_proximo[!alto_atual], prob[!alto_atual]),
			n_novos = sum(alto_proximo[!alto_atual] == "sim")
		) |>
		mutate(validacao = validacao)
}


# 4. Validação espacial ----

# 4.1. Blocos: um ponto por município (o centroide), divididos em 5 blocos
pontos <- completa |>
	distinct(cod_ibge, lon, lat) |>
	st_as_sf(coords = c("lon", "lat"), crs = 4674)

blocos <- spatial_block_cv(pontos, v = 5)

# 4.2. Para cada bloco: treina sem ele, testa nele
previsoes_espaciais <- map(blocos$splits, \(divisao) {
	municipios_teste <- assessment(divisao)$cod_ibge
	treina_e_preve(
		treino = filter(completa, !cod_ibge %in% municipios_teste),
		teste = filter(completa, cod_ibge %in% municipios_teste)
	)
}) |>
	list_rbind()

metricas_espaciais <- avalia(previsoes_espaciais, "espacial (5 blocos)")


# 5. Validação no tempo ----

previsoes_tempo <- treina_e_preve(
	treino = filter(completa, ano <= 2020),
	teste = filter(completa, ano >= 2021)
)

metricas_tempo <- avalia(previsoes_tempo, "tempo (treino até 2020, teste 2021-2025)")

metricas <- bind_rows(metricas_espaciais, metricas_tempo) |>
	mutate(across(where(is.numeric), \(x) round(x, 3)))

print(metricas)
write_csv(metricas, here("data/previsao_metricas.csv"))


# 6. Quais variáveis mais pesam ----

# Importância por permutação na random forest treinada com tudo: embaralho uma
# variável de cada vez e vejo quanto o modelo piora. Quanto mais piora, mais
# aquela variável importa.
floresta_completa <- ranger(formula_modelo, data = completa, probability = TRUE,
							num.trees = 500, min.node.size = 20, importance = "permutation")

importancia <- tibble(
	variavel = names(floresta_completa$variable.importance),
	importancia = floresta_completa$variable.importance
) |>
	mutate(variavel = reorder(variavel, importancia))

grafico_importancia <- ggplot(importancia, aes(x = importancia, y = variavel)) +
	geom_col(fill = "#1b7837") +
	labs(x = "Importância (perda de acerto ao embaralhar)", y = NULL,
		 title = "O que mais ajuda a prever o desmatamento do ano seguinte") +
	theme_minimal()

ggsave(here("figuras/previsao_importancia.png"), grafico_importancia, width = 7, height = 4, dpi = 150)


# 7. Risco para o ano seguinte ao último dado ----

# Com o modelo treinado em tudo, aplico nos dados do último ano disponível
# (2026) para ter um risco previsto para 2027.
ultimo_ano <- max(base_modelo$ano)

risco <- base_modelo |>
	filter(ano == ultimo_ano, if_all(all_of(explicativas), \(x) !is.na(x) & is.finite(x))) |>
	mutate(risco_proximo_ano = predict(floresta_completa, data = pick(everything()))$predictions[, "sim"]) |>
	select(cod_ibge, municipio, uf, desmat_km2, prioritario, risco_proximo_ano) |>
	arrange(desc(risco_proximo_ano))

print(head(risco, 15))
write_csv(risco, here(sprintf("data/previsao_%d.csv", ultimo_ano + 1)))
