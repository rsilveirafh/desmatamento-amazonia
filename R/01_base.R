# -----------------------------------------------------------------------------
# 01_base.R
# Montagem do banco de dados: um painel com uma linha por município e por ano
# da Amazônia Legal, de 2008 a 2026.
#
# O que entra no painel:
#   - desmatamento anual (PRODES/INPE)
#   - lista de municípios prioritários do MMA (Seixas 2026, Zenodo)
#   - população, PIB e rebanho bovino (IBGE)
#   - área e posição (centroide) de cada município (malha do IBGE)
#
# Saídas:
#   - data/painel.csv        (o painel)
#   - data/municipios.gpkg   (os polígonos dos municípios, para os mapas)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)    # manipulação de dados
library(here)     # caminhos a partir da raiz do projeto
library(httr2)    # downloads
library(jsonlite) # leitura de JSON
library(purrr)    # repetir uma função para vários itens (map)
library(readr)    # leitura e escrita de .csv
library(sf)       # dados espaciais
library(tidyr)    # completar e pivotar tabelas

# pastas do projeto: os arquivos baixados ficam em data-raw/ (fora do git)
# e o que sai daqui vai para data/
dir.create(here("data-raw"), showWarnings = FALSE)
dir.create(here("data"), showWarnings = FALSE)

# função acessória: baixa um arquivo só se ele ainda não estiver no computador.
# Assim, rodar o script de novo não refaz todos os downloads.
baixa <- function(url, destino) {
	if (!file.exists(destino)) {
		request(url) |>
			req_retry(max_tries = 3) |>
			req_perform(path = destino)
	}
	destino
}

# estados da Amazônia Legal (código IBGE da UF):
# RO, AC, AM, RR, PA, AP, TO, MA e MT.
# O painel do INPE também traz alguns municípios de borda do PI, BA, MS e GO,
# que ficam de fora.
ufs_amazonia_legal <- c("11", "12", "13", "14", "15", "16", "17", "21", "51")


# 1. Desmatamento (PRODES/INPE) ----

# O INPE publica no painel do TerraBrasilis o desmatamento de cada ano já
# somado por município. São dois arquivos:
#   - os nomes: liga o número interno do painel ao código IBGE do município;
#   - os dados: a área desmatada (km²) de cada município em cada período.
# Cada período vai de 1º de agosto a 31 de julho, e uso como "ano" o do fim
# do período (ex.: ago/2019 a jul/2020 = 2020). O período "1500-2007" é tudo o
# que foi desmatado até 2007.

prodes_url <- "https://terrabrasilis.dpi.inpe.br/app/prodes/dashboard/deforestation/files"

# 1.1. Nomes e códigos dos municípios

prodes_nomes <- fromJSON(
	baixa(paste0(prodes_url, "/config/loinames/prodes_legal_amazon.json"),
		  here("data-raw/prodes_nomes.json")),
	simplifyVector = FALSE
)

# o arquivo traz várias camadas (UF, unidades de conservação, terras indígenas
# e municípios); fico só com a de municípios ("mun")
municipios <- prodes_nomes$lois |>
	keep(\(camada) camada$name == "mun") |>
	pluck(1, "loinames") |>
	map(\(m) tibble(gid = m$gid, municipio = m$loiname, cod_ibge = m$codibge)) |>
	list_rbind() |>
	filter(substr(cod_ibge, 1, 2) %in% ufs_amazonia_legal)

# 1.2. Área desmatada por município e período

prodes_dados <- fromJSON(
	baixa(paste0(prodes_url, "/data/prodes_legal_amazon.json"),
		  here("data-raw/prodes_dados.json")),
	simplifyVector = FALSE
)

# para cada período, pego as linhas de municípios (loi == 2) e somo as áreas
prodes <- prodes_dados$periods |>
	map(\(periodo) {
		periodo$features |>
			keep(\(f) f$loi == 2) |>
			map(\(f) tibble(
				gid = f$loiname,
				area_km2 = sum(map_dbl(f$areas, "area"))
			)) |>
			list_rbind() |>
			mutate(
				inicio = periodo$startDate$year,
				ano = periodo$endDate$year
			)
	}) |>
	list_rbind() |>
	inner_join(municipios, by = join_by(gid))

# 1.3. Separando o acumulado até 2007 do desmatamento de cada ano

desmat_ate_2007 <- prodes |>
	filter(inicio == 1500) |>
	select(cod_ibge, desmat_ate_2007_km2 = area_km2)

# município que não aparece num ano não teve desmatamento mapeado: vira 0 km²
desmatamento <- prodes |>
	filter(inicio != 1500) |>
	select(cod_ibge, ano, desmat_km2 = area_km2) |>
	complete(cod_ibge = municipios$cod_ibge, ano, fill = list(desmat_km2 = 0))


# 2. Lista de municípios prioritários (MMA) ----

# Compilação das portarias do MMA de 2008 a 2026, feita por Seixas (2026) e
# publicada no Zenodo (doi:10.5281/zenodo.24092794, licença MIT).
#   prioritario = 1: o município estava na lista naquele ano
#   monitorado  = 1: saiu da lista e passou a "desmatamento monitorado e sob controle"

prioritarios <- read_csv(
	baixa("https://zenodo.org/api/records/24092794/files/priority_list.csv/content",
		  here("data-raw/lista_prioritarios.csv")),
	show_col_types = FALSE
) |>
	filter(biome == "Amazônia") |>
	select(cod_ibge = code_muni, ano = year, prioritario = priority, monitorado = monitored)


# 3. IBGE: população, PIB e rebanho bovino ----

# Os três vêm do SIDRA, a API de tabelas do IBGE:
#   - tabela 6579: população residente estimada
#   - tabela 5938: PIB dos municípios (mil reais, preços correntes)
#   - tabela 3939: efetivo dos rebanhos (bovinos, cabeças)
# Peço um estado por vez para não passar do limite de valores por consulta.

ufs <- unique(substr(municipios$cod_ibge, 1, 2))

# função acessória: baixa uma variável de uma tabela do SIDRA para todos os
# municípios das UFs da lista e devolve código, ano e valor
sidra <- function(tabela, variavel, periodos, categoria = "") {
	map(ufs, \(uf) {
		url <- sprintf(
			"https://apisidra.ibge.gov.br/values/t/%s/n6/in%%20n3%%20%s/v/%s/p/%s%s",
			tabela, uf, variavel, periodos, categoria
		)
		arquivo <- here(sprintf("data-raw/sidra_%s_%s.json", tabela, uf))

		# a primeira linha da resposta é o cabeçalho, por isso o [-1, ]
		fromJSON(baixa(url, arquivo))[-1, ] |>
			as_tibble() |>
			transmute(
				cod_ibge = as.integer(D1C),
				ano = as.integer(D3C),
				valor = suppressWarnings(as.numeric(V)) # "-" e "..." viram NA
			)
	}) |>
		list_rbind()
}

populacao <- sidra(6579, 9324, "2007-2026") |>
	rename(populacao = valor)

pib <- sidra(5938, 37, "2007-2023") |>
	rename(pib_mil_reais = valor)

bovinos <- sidra(3939, 105, "2007-2025", categoria = "/c79/2670") |>
	rename(bovinos = valor)

# A estimativa de população não é feita nos anos de censo (2007, 2010 e 2022).
# Preencho esses anos por interpolação linear entre os anos vizinhos, dentro
# de cada município.
populacao <- populacao |>
	complete(cod_ibge, ano = 2007:2026) |>
	arrange(cod_ibge, ano) |>
	mutate(
		populacao = approx(ano, populacao, xout = ano, rule = 2)$y,
		.by = cod_ibge
	)


# 4. Malha municipal: área e posição de cada município ----

# Os polígonos dos municípios vêm da API de malhas do IBGE, um estado por vez.
# Deles saem a área de cada município (para comparar municípios de tamanhos
# diferentes) e o centroide (para a validação espacial e os mapas).

malha <- map(ufs, \(uf) {
	url <- sprintf(paste0(
		"https://servicodados.ibge.gov.br/api/v3/malhas/estados/%s",
		"?formato=application/vnd.geo+json&qualidade=intermediaria&intrarregiao=municipio"
	), uf)
	st_read(baixa(url, here(sprintf("data-raw/malha_%s.geojson", uf))), quiet = TRUE)
}) |>
	bind_rows() |>
	transmute(cod_ibge = as.integer(codarea)) |>
	filter(cod_ibge %in% municipios$cod_ibge) |>
	# alguns polígonos vêm com pequenos defeitos (bordas que se cruzam), que
	# impedem o cálculo da área; o st_make_valid() conserta
	st_make_valid()

# A área e o centroide são calculados na projeção policônica do Brasil
# (SIRGAS 2000, EPSG 5880), que é plana e própria para medir área no país.
# O centroide volta depois para latitude e longitude.
malha_projetada <- st_transform(malha, 5880)

area_centro <- malha |>
	mutate(
		area_mun_km2 = as.numeric(st_area(malha_projetada)) / 1e6, # m² para km²
		centro = st_transform(st_centroid(st_geometry(malha_projetada)), st_crs(malha)),
		lon = st_coordinates(centro)[, 1],
		lat = st_coordinates(centro)[, 2]
	) |>
	st_drop_geometry() |>
	select(cod_ibge, area_mun_km2, lon, lat)

st_write(malha, here("data/municipios.gpkg"), delete_dsn = TRUE, quiet = TRUE)


# 5. Juntando tudo no painel ----

painel <- desmatamento |>
	left_join(select(municipios, cod_ibge, municipio), by = join_by(cod_ibge)) |>
	left_join(desmat_ate_2007, by = join_by(cod_ibge)) |>
	left_join(prioritarios, by = join_by(cod_ibge, ano)) |>
	left_join(populacao, by = join_by(cod_ibge, ano)) |>
	left_join(pib, by = join_by(cod_ibge, ano)) |>
	left_join(bovinos, by = join_by(cod_ibge, ano)) |>
	left_join(area_centro, by = join_by(cod_ibge)) |>
	mutate(
		uf = substr(cod_ibge, 1, 2),
		# município que não aparece na lista do MMA naquele ano não estava nela
		across(c(prioritario, monitorado), \(x) coalesce(x, 0L)),
		desmat_ate_2007_km2 = coalesce(desmat_ate_2007_km2, 0)
	) |>
	relocate(cod_ibge, municipio, uf, ano) |>
	arrange(cod_ibge, ano)

write_csv(painel, here("data/painel.csv"))


# 6. Conferência rápida ----

# quantos municípios e anos entraram, e o desmatamento total de cada ano
# (para comparar com as taxas oficiais do INPE)
message(sprintf(
	"painel: %d municípios × %d anos (%d a %d); %d já estiveram na lista de prioritários",
	n_distinct(painel$cod_ibge), n_distinct(painel$ano),
	min(painel$ano), max(painel$ano),
	n_distinct(painel$cod_ibge[painel$prioritario == 1])
))

painel |>
	summarise(desmat_total_km2 = round(sum(desmat_km2)), .by = ano) |>
	print(n = Inf)
