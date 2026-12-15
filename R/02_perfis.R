# -----------------------------------------------------------------------------
# 02_perfis.R
# Agrupamento: que tipos de município existem na Amazônia Legal, olhando para
# o desmatamento, a pecuária, a economia e a população?
#
# Entrada: data/painel.csv e data/municipios.gpkg (do 01_base.R)
# Saídas:
#   - data/perfis.csv                 (o grupo de cada município)
#   - figuras/perfis_silhueta.png     (como escolhi o número de grupos)
#   - figuras/perfis_variaveis.png    (o que caracteriza cada grupo)
#   - figuras/perfis_mapa.png         (onde ficam os grupos)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(cluster) # silhueta e agrupamento
library(dplyr)   # manipulação de dados
library(ggplot2) # gráficos
library(here)    # caminhos a partir da raiz do projeto
library(readr)   # leitura e escrita de .csv
library(sf)      # dados espaciais (mapa)
library(tidyr)   # pivotar tabelas

dir.create(here("figuras"), showWarnings = FALSE)

set.seed(42) # o k-means começa de pontos sorteados; isto deixa o resultado repetível


# 1. Banco de dados ----

painel <- read_csv(here("data/painel.csv"), show_col_types = FALSE)
malha <- st_read(here("data/municipios.gpkg"), quiet = TRUE)


# 2. Variáveis que descrevem cada município ----

# Resumo cada município num conjunto de números comparáveis, todos relativos
# ao tamanho do município (por km²) ou da população. Uso dois períodos de
# cinco anos: o "antigo" (2009 a 2013) e o "recente" (2019 a 2023).
#
#   desmat_ate_2007_pct : % da área do município desmatada até 2007 (o passado)
#   desmat_recente_pct  : % da área desmatada de 2019 a 2023 (o presente)
#   tendencia           : quanto o desmatamento recente cresceu ou caiu em relação
#                         ao antigo (log da razão: 0 = igual, > 0 = cresceu)
#   bovinos_km2         : cabeças de gado por km², média de 2019 a 2023
#   pib_per_capita      : PIB por pessoa (reais), média de 2019 a 2021
#   dens_pop            : habitantes por km² em 2020

perfil_municipios <- painel |>
	summarise(
		area = first(area_mun_km2),
		desmat_ate_2007_pct = 100 * first(desmat_ate_2007_km2) / area,
		desmat_antigo = sum(desmat_km2[ano %in% 2009:2013]),
		desmat_recente = sum(desmat_km2[ano %in% 2019:2023]),
		bovinos_km2 = mean(bovinos[ano %in% 2019:2023], na.rm = TRUE) / area,
		pib_per_capita = mean(1000 * pib_mil_reais[ano %in% 2019:2021] /
							  	populacao[ano %in% 2019:2021], na.rm = TRUE),
		dens_pop = populacao[ano == 2020] / area,
		.by = c(cod_ibge, municipio, uf)
	) |>
	mutate(
		desmat_recente_pct = 100 * desmat_recente / area,
		# o 0,1 km² evita divisão por zero em município sem desmatamento
		tendencia = log((desmat_recente + 0.1) / (desmat_antigo + 0.1))
	) |>
	filter(if_all(c(bovinos_km2, pib_per_capita, dens_pop), is.finite))

# As variáveis têm distribuições muito assimétricas (poucos municípios com
# valores enormes). O log suaviza isso, e a padronização (média 0, desvio 1)
# deixa todas com o mesmo peso no agrupamento.
variaveis <- c("desmat_ate_2007_pct", "desmat_recente_pct", "tendencia",
			   "bovinos_km2", "pib_per_capita", "dens_pop")

matriz <- perfil_municipios |>
	mutate(across(c(desmat_ate_2007_pct, desmat_recente_pct, bovinos_km2,
					pib_per_capita, dens_pop), log1p)) |>
	select(all_of(variaveis)) |>
	scale()


# 3. Quantos grupos? ----

# Testo de 2 a 8 grupos com o k-means e meço a silhueta média de cada solução:
# quanto mais perto de 1, mais cada município está perto do seu grupo e longe
# dos outros.

distancias <- dist(matriz)

silhuetas <- tibble(k = 2:8) |>
	mutate(silhueta = sapply(k, \(k) {
		agrupamento <- kmeans(matriz, centers = k, nstart = 50)
		mean(silhouette(agrupamento$cluster, distancias)[, "sil_width"])
	}))

print(silhuetas)

# Fico com o k de maior silhueta entre 3 e 6: menos que 3 não diz muito, e mais
# que 6 fica difícil de interpretar.
k_escolhido <- silhuetas |>
	filter(k %in% 3:6) |>
	slice_max(silhueta, n = 1) |>
	pull(k)

grafico_silhueta <- ggplot(silhuetas, aes(x = k, y = silhueta)) +
	geom_line(color = "grey50") +
	geom_point(aes(color = k == k_escolhido), size = 3, show.legend = FALSE) +
	scale_color_manual(values = c("grey50", "#1b7837")) +
	scale_x_continuous(breaks = 2:8) +
	labs(x = "Número de grupos (k)", y = "Silhueta média",
		 title = "Escolha do número de grupos") +
	theme_minimal()

ggsave(here("figuras/perfis_silhueta.png"), grafico_silhueta, width = 6, height = 4, dpi = 150)


# 4. Agrupamento final ----

# 4.1. k-means com o k escolhido
kmeans_final <- kmeans(matriz, centers = k_escolhido, nstart = 50)

# 4.2. Conferência com outro método: agrupamento hierárquico (Ward).
# Se os dois métodos concordam na maior parte dos municípios, os grupos não
# são um artefato do k-means.
hierarquico <- cutree(hclust(distancias, method = "ward.D2"), k = k_escolhido)

concordancia <- table(kmeans = kmeans_final$cluster, hierarquico = hierarquico)
print(concordancia)

# proporção de municípios que caem "no mesmo grupo" nos dois métodos
# (cada grupo do k-means casado com o grupo hierárquico mais parecido)
acordo <- sum(apply(concordancia, 1, max)) / sum(concordancia)
message(sprintf("concordância entre k-means e hierárquico: %.0f%%", 100 * acordo))

perfis <- perfil_municipios |>
	mutate(grupo = factor(kmeans_final$cluster))


# 5. O que caracteriza cada grupo ----

# Mediana de cada variável (já padronizada) em cada grupo: valores positivos
# estão acima da média da Amazônia Legal, negativos abaixo.
caracteristicas <- as_tibble(matriz) |>
	mutate(grupo = perfis$grupo) |>
	pivot_longer(-grupo, names_to = "variavel", values_to = "valor") |>
	summarise(mediana = median(valor), .by = c(grupo, variavel)) |>
	mutate(variavel = factor(variavel, levels = variaveis, labels = c(
		"Desmatado até 2007 (%)", "Desmatado 2019-2023 (%)", "Tendência",
		"Bovinos por km²", "PIB per capita", "Habitantes por km²"
	)))

tamanho_grupos <- count(perfis, grupo)
print(tamanho_grupos)

grafico_variaveis <- ggplot(caracteristicas, aes(x = variavel, y = grupo, fill = mediana)) +
	geom_tile(color = "white") +
	geom_text(aes(label = sprintf("%.1f", mediana)), size = 3) +
	scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0) +
	labs(x = NULL, y = "Grupo", fill = "Mediana\n(padronizada)",
		 title = "O que caracteriza cada grupo de municípios") +
	theme_minimal() +
	theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave(here("figuras/perfis_variaveis.png"), grafico_variaveis, width = 8, height = 4, dpi = 150)


# 6. Mapa ----

mapa <- malha |>
	left_join(select(perfis, cod_ibge, grupo), by = join_by(cod_ibge))

grafico_mapa <- ggplot(mapa) +
	geom_sf(aes(fill = grupo), color = NA) +
	scale_fill_brewer(palette = "Set2", na.value = "grey90") +
	labs(fill = "Grupo", title = "Perfis de município na Amazônia Legal") +
	theme_void()

ggsave(here("figuras/perfis_mapa.png"), grafico_mapa, width = 7, height = 6, dpi = 150)


# 7. Salvando ----

perfis |>
	select(cod_ibge, municipio, uf, grupo, all_of(variaveis)) |>
	write_csv(here("data/perfis.csv"))
