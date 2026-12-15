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
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr) # manipulação de dados
library(here)  # caminhos a partir da raiz do projeto
library(readr) # leitura e escrita de .csv
library(sf)    # dados espaciais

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
	# o mapa do plotly (d3) desenha o polígono do lado de dentro só quando o
	# contorno externo vai no sentido horário; o GeoJSON padrão usa o anti-horário
	# e o mapa sai "ao avesso" (pinta o mundo todo menos o município)
	st_reverse() |>
	st_write(here("app/www/municipios.geojson"), delete_dsn = TRUE, quiet = TRUE,
			 layer_options = "COORDINATE_PRECISION=4")

message("arquivos do painel: ",
		paste(list.files(here("app"), recursive = TRUE), collapse = ", "))
