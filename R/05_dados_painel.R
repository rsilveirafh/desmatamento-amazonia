# -----------------------------------------------------------------------------
# 05_dados_painel.R
# Prepara os arquivos que o painel (app/) lê.
#
# O painel é publicado sozinho no Posit Connect Cloud, que só enxerga a pasta
# app/. Por isso os dados que ele usa são copiados para app/dados/, já
# enxutos: só as colunas que aparecem no painel e os limites dos municípios
# simplificados (com menos vértices, o mapa carrega mais rápido).
#
# Entrada: data/ (do 01 ao 04)
# Saídas:
#   - app/dados/: painel.csv, perfis.csv, risco.csv, impacto_evento.csv
#   - app/www/municipios.geojson (o navegador baixa direto, sem passar pelo R)
#   - app/www/dados.json: resumo para os gráficos e os textos do painel
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)    # manipulação de dados
library(here)     # caminhos a partir da raiz do projeto
library(jsonlite) # escrita do resumo em .json
library(readr)    # leitura e escrita de .csv
library(sf)       # dados espaciais

dir.create(here("app/dados"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("app/www"), recursive = TRUE, showWarnings = FALSE)


# 1. Painel município × ano ----

# Cada indicador do mapa já sai pronto, por área ou por habitante, para o
# painel só escolher a coluna.
painel <- read_csv(here("data/painel.csv"), show_col_types = FALSE) |>
	transmute(
		cod_ibge, municipio, uf, ano, prioritario,
		desmat_km2,
		perda_veg_nativa_km2,
		veg_nativa_pct = 100 * veg_nativa_km2 / area_mun_km2,
		pastagem_pct = 100 * pastagem_km2 / area_mun_km2,
		agricultura_pct = 100 * agricultura_km2 / area_mun_km2,
		internacoes_mil_hab = 1000 * internacoes_resp / populacao,
		populacao
	) |>
	mutate(across(where(is.double), \(x) round(x, 3)))

write_csv(painel, here("app/dados/painel.csv"))


# 2. Perfis, risco e impacto ----

read_csv(here("data/perfis.csv"), show_col_types = FALSE) |>
	select(cod_ibge, perfil, veg_nativa_pct, pastagem_pct, agricultura_pct,
		   perda_recente_pct, pib_per_capita, internacoes_resp) |>
	mutate(across(where(is.double), \(x) round(x, 3))) |>
	write_csv(here("app/dados/perfis.csv"))

# o arquivo de risco tem o ano no nome (previsao_2027.csv); pego o mais recente
arquivo_risco <- max(list.files(here("data"), pattern = "^previsao_[0-9]{4}\\.csv$",
								full.names = TRUE))
read_csv(arquivo_risco, show_col_types = FALSE) |>
	mutate(ano_previsto = as.integer(gsub("\\D", "", basename(arquivo_risco))),
		   risco_proximo_ano = round(risco_proximo_ano, 4)) |>
	write_csv(here("app/dados/risco.csv"))

file.copy(here("data/impacto_evento.csv"), here("app/dados/impacto_evento.csv"),
		  overwrite = TRUE)


# 3. Limites dos municípios, simplificados ----

# A simplificação é feita em metros (projeção policônica do Brasil): cada
# limite perde os vértices que mudam o desenho em menos de 1,5 km. Na escala
# do mapa da Amazônia, não se nota.
st_read(here("data/municipios.gpkg"), quiet = TRUE) |>
	st_transform(5880) |>
	st_simplify(preserveTopology = TRUE, dTolerance = 1500) |>
	st_transform(4326) |>
	# o d3, que desenha o mapa no navegador, pinta o lado de dentro só quando o
	# contorno externo vai no sentido horário; o GeoJSON padrão usa o anti-horário
	# e o mapa sai "ao avesso" (pinta o mundo todo menos o município)
	st_reverse() |>
	st_write(here("app/www/municipios.geojson"), delete_dsn = TRUE, quiet = TRUE,
			 layer_options = "COORDINATE_PRECISION=4")

# 4. Resumo para o navegador ----

# Os gráficos do painel são desenhados no navegador (com a biblioteca d3), e
# os textos da reportagem usam os mesmos números. Em vez de mandar as tabelas
# inteiras, junto num só arquivo o que o painel mostra: a série anual de cada
# município, os totais por ano e os resultados das análises.

siglas_uf <- c("11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA",
			   "16" = "AP", "17" = "TO", "21" = "MA", "51" = "MT")

# 4.1. Totais por ano, na Amazônia Legal inteira
totais <- painel |>
	group_by(ano) |>
	summarise(desmat = round(sum(desmat_km2)))

# 4.2. Um registro por município: a série de desmatamento (um valor por ano,
# na ordem dos anos), o total do período e o retrato do último ano do MapBiomas
ultimo_mapbiomas <- max(painel$ano[!is.na(painel$veg_nativa_pct)])

perfis_app <- read_csv(here("app/dados/perfis.csv"), show_col_types = FALSE)

# no risco, a posição no ranking (1 = maior chance de estar entre os 10% que
# mais desmatam no ano seguinte)
risco_app <- read_csv(here("app/dados/risco.csv"), show_col_types = FALSE) |>
	mutate(posicao_risco = row_number(desc(risco_proximo_ano))) |>
	select(cod_ibge, risco = risco_proximo_ano, posicao_risco)

municipios <- painel |>
	arrange(ano) |>
	group_by(cod_ibge, municipio, uf) |>
	summarise(
		serie = list(round(desmat_km2, 2)),
		acum = round(sum(desmat_km2), 1),
		prior = as.integer(any(prioritario == 1)),
		veg = round(veg_nativa_pct[ano == ultimo_mapbiomas], 1),
		past = round(pastagem_pct[ano == ultimo_mapbiomas], 1),
		.groups = "drop"
	) |>
	left_join(select(perfis_app, cod_ibge, perfil), by = "cod_ibge") |>
	left_join(risco_app, by = "cod_ibge") |>
	mutate(uf = siglas_uf[as.character(uf)]) |>
	# do que mais desmatou no período para o que menos desmatou
	arrange(desc(acum))

# 4.3. Números que aparecem nos textos
n_10pct <- round(nrow(municipios) * 0.1)
metricas <- read_csv(here("data/previsao_metricas.csv"), show_col_types = FALSE)
top15 <- filter(municipios, posicao_risco <= 15)

resumo <- list(
	n_municipios = nrow(municipios),
	total_km2 = sum(totais$desmat),
	n_10pct = n_10pct,
	pct_10pct = round(100 * sum(head(municipios$acum, n_10pct)) / sum(municipios$acum), 1),
	n_perfis = as.list(table(municipios$perfil)),
	ultimo_mapbiomas = ultimo_mapbiomas,
	ano_previsto = read_csv(here("app/dados/risco.csv"), show_col_types = FALSE)$ano_previsto[1],
	auc_modelo = metricas$auc[metricas$modelo == "floresta" & grepl("espacial", metricas$validacao)],
	auc_referencia = metricas$auc[metricas$modelo == "referencia" & grepl("espacial", metricas$validacao)],
	top15_na_lista = sum(top15$prior),
	top15_fora = paste0(top15$municipio[top15$prior == 0], " (", top15$uf[top15$prior == 0], ")")
)

# 4.4. Grava tudo em www/dados.json
list(
	anos = sort(unique(painel$ano)),
	totais = totais,
	municipios = municipios,
	impacto = read_csv(here("data/impacto_evento.csv"), show_col_types = FALSE),
	impacto_resultados = read_csv(here("data/impacto_resultados.csv"), show_col_types = FALSE),
	resumo = resumo
) |>
	write_json(here("app/www/dados.json"), auto_unbox = TRUE,
						 dataframe = "rows", digits = NA, na = "null")

message("arquivos do painel: ",
		paste(list.files(here("app"), recursive = TRUE), collapse = ", "))
