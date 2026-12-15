# -----------------------------------------------------------------------------
# 01_base.R
# Montagem do banco de dados: um painel com uma linha por município e por ano
# da Amazônia Legal, de 2008 a 2026.
#
# O que entra no painel:
#   - desmatamento anual (PRODES/INPE)
#   - lista de municípios prioritários do MMA (Seixas 2026, Zenodo)
#   - população, PIB e rebanho bovino (IBGE)
#   - uso e cobertura da terra (MapBiomas, coleção 11)
#   - internações por doenças respiratórias (DATASUS)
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
library(readxl)   # leitura de planilhas do Excel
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


# 4. Uso e cobertura da terra (MapBiomas) ----

# O PRODES mede só o corte de floresta na Amazônia. O MapBiomas mapeia todo o
# território, ano a ano, e separa vegetação nativa (floresta, cerrado, campos),
# pastagem, agricultura e o resto. Com ele dá para ver também o cerrado do
# Tocantins, do Maranhão e do Mato Grosso.
#
# A tabela da coleção 11 traz a área (em hectares) de cada classe, em cada
# município, de 1985 a 2025. Ela vem dentro de um .zip no Google Drive do
# MapBiomas (link da página https://brasil.mapbiomas.org/estatisticas/).

mapbiomas_zip <- baixa(
	"https://drive.usercontent.google.com/download?id=1otOqymHuixvkRGVl65zTTNyfaHo46Gqk&export=download&confirm=t",
	here("data-raw/mapbiomas_cobertura_col11.zip")
)
mapbiomas_xlsx <- unzip(mapbiomas_zip, exdir = here("data-raw"))

# a aba COVERAGE_11 tem uma linha por bioma, município e classe, e uma coluna
# por ano (y1985, y1986, ...); fico só com os municípios do painel e de 2007 em diante
cobertura_bruta <- read_excel(mapbiomas_xlsx, sheet = "COVERAGE_11") |>
	mutate(cod_ibge = as.integer(geocode)) |>
	filter(cod_ibge %in% municipios$cod_ibge) |>
	select(cod_ibge, biome, class_level_0, class_level_1, class_level_2,
		   num_range("y", 2007:2025)) |>
	pivot_longer(starts_with("y"), names_to = "ano", names_prefix = "y",
				 names_transform = as.integer, values_to = "ha") |>
	mutate(ha = coalesce(ha, 0))

# 4.1. Áreas por ano, em km² (1 km² = 100 ha)
#   veg_nativa_km2 : vegetação nativa (floresta, savana, campos, áreas alagadas)
#   floresta_km2   : só as formações florestais
#   pastagem_km2   : pastagem
#   agricultura_km2: lavouras temporárias e perenes
cobertura <- cobertura_bruta |>
	summarise(
		veg_nativa_km2 = sum(ha[class_level_1 %in% c("1. Forest", "2. Herbaceous and Shrubby Vegetation")]) / 100,
		floresta_km2 = sum(ha[class_level_1 == "1. Forest"]) / 100,
		pastagem_km2 = sum(ha[class_level_2 == "3.1. Pasture"]) / 100,
		agricultura_km2 = sum(ha[class_level_2 == "3.2. Agriculture"]) / 100,
		.by = c(cod_ibge, ano)
	) |>
	arrange(cod_ibge, ano) |>
	# perda de vegetação nativa no ano: quanto a área nativa diminuiu em relação
	# ao ano anterior (se aumentou, por regeneração, conto zero). É o
	# "desmatamento" visto pelo MapBiomas, que inclui o cerrado.
	mutate(perda_veg_nativa_km2 = pmax(lag(veg_nativa_km2) - veg_nativa_km2, 0),
		   .by = cod_ibge) |>
	filter(ano >= 2008)

# 4.2. Quanto de cada município fica no bioma Cerrado (fixo no tempo)
bioma <- cobertura_bruta |>
	filter(ano == 2025) |>
	summarise(ha = sum(ha), .by = c(cod_ibge, biome)) |>
	mutate(pct_cerrado = 100 * sum(ha[biome == "Cerrado"]) / sum(ha), .by = cod_ibge) |>
	distinct(cod_ibge, pct_cerrado)


# 5. Saúde: internações por doenças respiratórias (DATASUS) ----

# A fumaça das queimadas que acompanham o desmatamento piora a saúde
# respiratória. Como indicador, uso as internações no SUS por doenças do
# aparelho respiratório (capítulo X da CID-10), por município de residência e
# ano de atendimento, do Sistema de Informações Hospitalares (SIH/SUS).
#
# Os números vêm do TabNet, o tabulador on-line do DATASUS. Ele não tem API:
# a consulta é o mesmo formulário que se preenche no site, enviado por POST.
# Cada arquivo "nrbrAAMM.dbf" é um mês de processamento, de jan/2008 a out/2026.

arquivo_internacoes <- here("data-raw/datasus_internacoes_respiratorias.csv")

if (!file.exists(arquivo_internacoes)) {
	meses <- expand_grid(ano = 8:26, mes = 1:12) |>
		filter(ano < 26 | mes <= 10) |>
		mutate(arquivo = sprintf("nrbr%02d%02d.dbf", ano, mes)) |>
		pull(arquivo)

	# campos do formulário: linhas = municípios, colunas = ano de atendimento,
	# filtros = capítulo X da CID-10 e municípios da Amazônia Legal
	campos <- c(
		Linha = "Município",
		Coluna = "Ano_atendimento",
		Incremento = "Internações",
		setNames(meses, rep("Arquivos", length(meses))),
		"SCapítulo_CID-10" = "10",
		"SAmazônia_Legal" = "1",
		formato = "prn",
		mostre = "Mostra"
	)

	# o TabNet espera o texto em latin1 (o padrão antigo do Windows), não em
	# UTF-8. As funções prontas do R codificam em UTF-8, então faço à mão: cada
	# byte que não é letra, número ou - _ . ~ vira %XX
	codifica <- \(x) {
		vapply(iconv(x, "UTF-8", "latin1", toRaw = TRUE), \(bytes) {
			paste(vapply(as.integer(bytes), \(b) {
				letra <- rawToChar(as.raw(b))
				if (grepl("^[A-Za-z0-9._~-]$", letra)) letra else sprintf("%%%02X", b)
			}, ""), collapse = "")
		}, "")
	}
	corpo <- paste(codifica(names(campos)), codifica(campos), sep = "=", collapse = "&")

	resposta <- request("http://tabnet.datasus.gov.br/cgi/tabcgi.exe?sih/cnv/nrbr.def") |>
		req_body_raw(corpo, type = "application/x-www-form-urlencoded") |>
		req_timeout(600) |>
		req_perform() |>
		resp_body_string(encoding = "latin1")

	# a tabela vem dentro de <PRE>, em linhas separadas por ponto e vírgula
	tabela <- regmatches(resposta, regexpr("(?si)<pre>.*</pre>", resposta, perl = TRUE))
	stopifnot("o TabNet não devolveu a tabela" = length(tabela) == 1)
	tabela <- gsub("(?i)</?pre>", "", tabela, perl = TRUE)
	writeLines(tabela, arquivo_internacoes)
}

# o código do município no DATASUS tem 6 dígitos (o do IBGE sem o último, que
# é só um dígito verificador); "-" quer dizer zero. Fico com os anos completos.
internacoes <- read_delim(arquivo_internacoes, delim = ";", na = "-",
						  locale = locale(encoding = "UTF-8"), show_col_types = FALSE,
						  col_types = cols(.default = "c")) |>
	rename(municipio_sus = 1) |>
	select(-Total) |>
	filter(grepl("^[0-9]{6} ", municipio_sus)) |>
	pivot_longer(-municipio_sus, names_to = "ano", values_to = "internacoes_resp",
				 names_transform = as.integer) |>
	mutate(
		cod6 = substr(municipio_sus, 1, 6),
		internacoes_resp = coalesce(as.integer(internacoes_resp), 0L)
	) |>
	filter(between(ano, 2008, 2025)) |>
	inner_join(transmute(municipios, cod_ibge, cod6 = substr(cod_ibge, 1, 6)),
			   by = join_by(cod6)) |>
	select(cod_ibge, ano, internacoes_resp)


# 6. Malha municipal: área e posição de cada município ----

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


# 7. Juntando tudo no painel ----

painel <- desmatamento |>
	left_join(select(municipios, cod_ibge, municipio), by = join_by(cod_ibge)) |>
	left_join(desmat_ate_2007, by = join_by(cod_ibge)) |>
	left_join(prioritarios, by = join_by(cod_ibge, ano)) |>
	left_join(populacao, by = join_by(cod_ibge, ano)) |>
	left_join(pib, by = join_by(cod_ibge, ano)) |>
	left_join(bovinos, by = join_by(cod_ibge, ano)) |>
	left_join(cobertura, by = join_by(cod_ibge, ano)) |>
	left_join(bioma, by = join_by(cod_ibge)) |>
	left_join(internacoes, by = join_by(cod_ibge, ano)) |>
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


# 8. Conferência rápida ----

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
