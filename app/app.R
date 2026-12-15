# -----------------------------------------------------------------------------
# app.R
# Painel interativo do desmatamento nos municípios da Amazônia Legal.
#
# Abas:
#   - Mapa: um indicador por município, ano a ano (clicar leva ao município)
#   - Município: a história de um município (desmatamento, uso da terra, saúde)
#   - Perfis: os três tipos de município do agrupamento
#   - Risco: a previsão de quem vai estar entre os que mais desmatam
#   - Impacto: a lista de prioritários do MMA, antes e depois da entrada
#   - Sobre: fontes e métodos
#
# Os dados vêm de app/dados/, preparados pelo R/05_dados_painel.R.
# Para rodar no computador: shiny::runApp("app")
# -----------------------------------------------------------------------------


# 0. Setup ----

library(bslib)    # layout e tema (Bootstrap 5)
library(dplyr)    # manipulação de dados
library(DT)       # tabela interativa
library(plotly)   # gráficos e mapa interativos
library(readr)    # leitura de .csv
library(shiny)    # o aplicativo

verde <- "#1b7837"

# siglas das UFs da Amazônia Legal, pelo código do IBGE
siglas_uf <- c("11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA",
			   "16" = "AP", "17" = "TO", "21" = "MA", "51" = "MT")

cores_perfil <- c("Agricultura" = "#e6ab02", "Floresta conservada" = "#1b7837",
				  "Pecuária" = "#d95f02")


# 1. Banco de dados ----

painel <- read_csv("dados/painel.csv", show_col_types = FALSE) |>
	mutate(uf = siglas_uf[as.character(uf)],
		   nome = paste0(municipio, " (", uf, ")"))

perfis <- read_csv("dados/perfis.csv", show_col_types = FALSE)
risco <- read_csv("dados/risco.csv", show_col_types = FALSE)
impacto <- read_csv("dados/impacto_evento.csv", show_col_types = FALSE)

ano_previsto <- risco$ano_previsto[1]

# Os limites dos municípios ficam em www/municipios.geojson. O mapa recebe só
# o endereço do arquivo, e o navegador baixa o arquivo direto: se o R tivesse
# de converter os polígonos em texto a cada mapa, o painel ficaria lento.
municipios_geo <- "municipios.geojson"

# lista de municípios para a caixa de busca: "Altamira (PA)" -> código
lista_municipios <- painel |>
	distinct(cod_ibge, nome) |>
	arrange(nome)
lista_municipios <- setNames(lista_municipios$cod_ibge, lista_municipios$nome)

# indicadores do mapa: nome que aparece -> coluna da tabela
indicadores <- c(
	"Desmatamento de floresta, PRODES (km²)" = "desmat_km2",
	"Perda de vegetação nativa, MapBiomas (km²)" = "perda_veg_nativa_km2",
	"Vegetação nativa (% do município)" = "veg_nativa_pct",
	"Pastagem (% do município)" = "pastagem_pct",
	"Agricultura (% do município)" = "agricultura_pct",
	"Internações respiratórias (por mil hab.)" = "internacoes_mil_hab",
	"Na lista de prioritários do MMA" = "prioritario",
	"Perfil do município" = "perfil",
	"Risco previsto para o ano seguinte" = "risco"
)

# indicadores que não mudam com o ano (o seletor de ano fica de lado)
indicadores_fixos <- c("perfil", "risco")


# 2. Funções acessórias ----

# 2.1. Escalas de cor do mapa: do valor mais baixo (claro) ao mais alto (escuro)
escalas <- list(
	vermelho = list(list(0, "#fff5f0"), list(0.5, "#fb6a4a"), list(1, "#67000d")),
	vermelho_forte = list(list(0, "#fff5f0"), list(0.05, "#fcbba1"), list(0.2, "#fb6a4a"),
						  list(0.5, "#cb181d"), list(1, "#67000d")),
	verde = list(list(0, "#f7fcf5"), list(0.5, "#74c476"), list(1, "#00441b")),
	laranja = list(list(0, "#fff7ec"), list(0.5, "#fdae6b"), list(1, "#a63603")),
	amarelo = list(list(0, "#ffffe5"), list(0.5, "#fec44f"), list(1, "#993404")),
	azul = list(list(0, "#f7fbff"), list(0.5, "#6baed6"), list(1, "#08306b")),
	lista = list(list(0, "#f0f0f0"), list(1, "#b2182b"))
)

# 2.2. Mapa coroplético de uma coluna numérica
mapa_numerico <- function(dados, titulo, escala = escalas$vermelho, zmax = NULL) {
	plot_ly(
		dados, type = "choropleth", source = "mapa",
		geojson = municipios_geo, featureidkey = "properties.cod_ibge",
		locations = ~cod_ibge, z = ~valor, customdata = ~cod_ibge,
		zmin = 0, zmax = zmax %||% max(dados$valor, na.rm = TRUE),
		colorscale = escala,
		text = ~paste0(nome, "<br>", format(round(valor, 2), big.mark = ".", decimal.mark = ",")),
		hoverinfo = "text",
		marker = list(line = list(width = 0.2, color = "white")),
		colorbar = list(title = list(text = titulo, side = "right"), thickness = 12)
	) |>
		layout(geo = list(fitbounds = "locations", visible = FALSE),
			   margin = list(l = 0, r = 0, t = 0, b = 0)) |>
		config(displaylogo = FALSE)
}

# 2.3. Faixas cinzas nos anos em que o município estava na lista do MMA
faixas_lista <- function(anos_na_lista) {
	lapply(anos_na_lista, \(a) list(
		type = "rect", xref = "x", yref = "paper",
		x0 = a - 0.5, x1 = a + 0.5, y0 = 0, y1 = 1,
		fillcolor = "grey", opacity = 0.12, line = list(width = 0)
	))
}

# 2.4. Formatação de números no padrão brasileiro
num_br <- function(x, digitos = 1) {
	format(round(x, digitos), big.mark = ".", decimal.mark = ",", nsmall = digitos)
}


# 3. Interface ----

ui <- page_navbar(
	title = "Desmatamento na Amazônia Legal",
	theme = bs_theme(version = 5, primary = verde),
	id = "abas",

	# 3.1. Mapa
	nav_panel(
		"Mapa",
		layout_sidebar(
			sidebar = sidebar(
				width = 300,
				selectInput("indicador", "Indicador", choices = indicadores),
				conditionalPanel(
					"!['perfil', 'risco'].includes(input.indicador)",
					sliderInput("ano", "Ano", min = 2008, max = 2026, value = 2022,
								step = 1, sep = "", animate = animationOptions(interval = 1200))
				),
				helpText("O ano do PRODES vai de agosto a julho e leva o nome do ano em que termina.",
						 "MapBiomas e DATASUS vão até 2025."),
				helpText("Clique num município para ver a história dele.")
			),
			card(full_screen = TRUE, plotlyOutput("mapa", height = "650px"))
		)
	),

	# 3.2. Município
	nav_panel(
		"Município",
		layout_columns(
			col_widths = c(4, 8),
			selectizeInput("municipio", "Município", choices = lista_municipios,
						   selected = lista_municipios[["Altamira (PA)"]]),
			uiOutput("resumo_municipio")
		),
		layout_columns(
			col_widths = c(6, 6, 6, 6),
			card(card_header("Desmatamento por ano (km²)"), plotlyOutput("graf_desmat", height = "300px")),
			card(card_header("Uso da terra (% do município)"), plotlyOutput("graf_uso", height = "300px")),
			card(card_header("Internações por doenças respiratórias (por mil hab.)"),
				 plotlyOutput("graf_saude", height = "300px")),
			card(card_header("Como ler"),
				 p("As faixas cinzas marcam os anos em que o município estava na lista de",
				   "prioritários do MMA."),
				 p("O PRODES mede só o corte raso de floresta. O MapBiomas mede a perda de toda",
				   "a vegetação nativa (floresta, cerrado e campos) e por isso costuma dar mais."),
				 p("As internações caíram em 2020 e 2021 por causa da pandemia, não do ar."))
		)
	),

	# 3.3. Perfis
	nav_panel(
		"Perfis",
		layout_columns(
			col_widths = c(8, 4),
			card(full_screen = TRUE, plotlyOutput("graf_perfis", height = "600px")),
			card(
				card_header("Três tipos de município"),
				p(strong("Pecuária:"), "muita pastagem, mais perda recente de vegetação e mais",
				  "gente por km². Pará, Rondônia, Acre e Maranhão."),
				p(strong("Agricultura:"), "lavouras de grãos, PIB per capita alto e pouca gente.",
				  "Mato Grosso e Tocantins."),
				p(strong("Floresta conservada:"), "quase toda a área ainda com vegetação nativa e",
				  "pouca perda. Amazonas, Amapá, Roraima e oeste do Pará."),
				p("Os grupos saíram de um k-means sobre oito variáveis padronizadas (uso da terra,",
				  "perda de vegetação, PIB, população e internações). São faixas de um gradiente,",
				  "não tipos estanques: a silhueta média é baixa (0,23)."),
				p("As internações respiratórias quase não diferem entre os grupos.")
			)
		)
	),

	# 3.4. Risco
	nav_panel(
		"Risco",
		layout_columns(
			col_widths = c(6, 6),
			card(
				card_header(paste("Os 20 municípios de maior risco em", ano_previsto)),
				plotlyOutput("graf_risco", height = "550px")
			),
			card(
				card_header("Todos os municípios"),
				p("Risco: probabilidade, segundo uma random forest, de o município estar entre",
				  "os 10% que mais desmatam no ano seguinte. O modelo acerta muito (AUC de 0,98),",
				  "mas quase todo o acerto vem de uma regra simples: quem desmatou muito este ano",
				  "desmata muito no próximo."),
				DTOutput("tabela_risco")
			)
		)
	),

	# 3.5. Impacto
	nav_panel(
		"Impacto",
		layout_columns(
			col_widths = c(7, 5),
			card(full_screen = TRUE, plotlyOutput("graf_impacto", height = "600px")),
			card(
				card_header("Entrar na lista de prioritários reduziu o desmatamento?"),
				p("Comparando com todos os municípios que nunca entraram na lista (em cinza), a",
				  "entrada parece reduzir o desmatamento em 37%. Mas o desmatamento de quem entrou",
				  "vinha subindo forte nos anos anteriores: o critério de entrada escolhe quem",
				  "acabou de ter um pico, e depois de um pico ele tende a cair de qualquer jeito."),
				p("Comparando cada município que entrou com outro que teve a mesma trajetória nos",
				  "três anos anteriores e não entrou (em verde), a queda some: +6%, com intervalo",
				  "de 95% de −16% a +32%."),
				p("Limites: a turma de 2008, a mais estudada, fica de fora (a série municipal",
				  "começa em 2008); os pares não ficam perfeitos; são 49 municípios.")
			)
		)
	),

	# 3.6. Sobre
	nav_panel(
		"Sobre",
		card(
			card_header("Sobre este painel"),
			p("Exploração pessoal, por curiosidade, com dados públicos de 772 municípios da",
			  "Amazônia Legal, de 2008 a 2026. Código, métodos e ressalvas em",
			  a("github.com/rsilveirafh/desmatamento-amazonia",
				href = "https://github.com/rsilveirafh/desmatamento-amazonia", target = "_blank"), "."),
			tags$ul(
				tags$li("Desmatamento de floresta: PRODES/INPE (TerraBrasilis)."),
				tags$li("Uso e cobertura da terra: MapBiomas, coleção 11."),
				tags$li("Internações por doenças do aparelho respiratório: SIH/SUS, DATASUS (TabNet)."),
				tags$li("População, PIB e rebanho: IBGE (SIDRA); limites municipais: IBGE."),
				tags$li("Lista de municípios prioritários: Seixas (2026), Zenodo, doi:10.5281/zenodo.24092794.")
			),
			p("Ricardo Rodrigues da Silveira Filho")
		)
	)
)


# 4. Servidor ----

server <- function(input, output, session) {

	# 4.1. Mapa ----

	output$mapa <- renderPlotly({
		nome_indicador <- names(indicadores)[indicadores == input$indicador]

		if (input$indicador == "perfil") {
			# perfil é uma categoria: cada perfil vira um número (1, 2, 3) e uma cor
			dados <- painel |>
				distinct(cod_ibge, nome) |>
				inner_join(perfis, by = "cod_ibge") |>
				mutate(valor = match(perfil, names(cores_perfil)))

			n <- length(cores_perfil)
			escala <- lapply(seq(0, 2 * n - 1), \(i) {
				list(floor(i / 2 + 0.5) / n, unname(cores_perfil)[min(floor(i / 2) + 1, n)])
			})

			return(
				plot_ly(dados, type = "choropleth", source = "mapa",
						geojson = municipios_geo, featureidkey = "properties.cod_ibge",
						locations = ~cod_ibge, z = ~valor, customdata = ~cod_ibge,
						zmin = 0.5, zmax = n + 0.5, colorscale = escala,
						text = ~paste0(nome, "<br>", perfil), hoverinfo = "text",
						marker = list(line = list(width = 0.2, color = "white")),
						colorbar = list(tickvals = 1:n, ticktext = names(cores_perfil),
										thickness = 12, title = list(text = ""))) |>
					layout(geo = list(fitbounds = "locations", visible = FALSE),
						   margin = list(l = 0, r = 0, t = 0, b = 0)) |>
					config(displaylogo = FALSE)
			)
		}

		if (input$indicador == "risco") {
			dados <- painel |>
				distinct(cod_ibge, nome) |>
				inner_join(select(risco, cod_ibge, valor = risco_proximo_ano), by = "cod_ibge")
			return(mapa_numerico(dados, paste("Risco em", ano_previsto), escalas$vermelho, zmax = 1))
		}

		dados <- painel |>
			filter(ano == input$ano) |>
			mutate(valor = .data[[input$indicador]])

		# no desmatamento, poucos municípios têm valores enormes: o teto da escala
		# fica no percentil 99,5 (de todos os anos, para comparar anos entre si) e
		# a escala gasta mais cores nos valores baixos, para as diferenças entre a
		# maioria dos municípios aparecerem
		assimetricos <- c("desmat_km2", "perda_veg_nativa_km2")
		teto <- if (input$indicador %in% c(assimetricos, "internacoes_mil_hab")) {
			quantile(painel[[input$indicador]], 0.995, na.rm = TRUE)
		} else {
			NULL
		}
		if (input$indicador %in% assimetricos) {
			return(mapa_numerico(dados, "km²", escalas$vermelho_forte, teto))
		}
		escala <- switch(input$indicador,
						 veg_nativa_pct = escalas$verde,
						 pastagem_pct = escalas$laranja,
						 agricultura_pct = escalas$amarelo,
						 internacoes_mil_hab = escalas$azul,
						 prioritario = escalas$lista,
						 escalas$vermelho)

		mapa_numerico(dados, "", escala, teto)
	})

	# clicar num município do mapa abre a aba do município
	observeEvent(event_data("plotly_click", source = "mapa"), {
		clique <- event_data("plotly_click", source = "mapa")
		if (!is.null(clique$customdata)) {
			updateSelectizeInput(session, "municipio", selected = clique$customdata)
			nav_select("abas", "Município")
		}
	})

	# 4.2. Município ----

	dados_municipio <- reactive({
		req(input$municipio)
		filter(painel, cod_ibge == as.numeric(input$municipio))
	})

	output$resumo_municipio <- renderUI({
		d <- dados_municipio()
		codigo <- as.numeric(input$municipio)
		perfil <- perfis$perfil[perfis$cod_ibge == codigo]
		risco_mun <- risco$risco_proximo_ano[risco$cod_ibge == codigo]
		anos_lista <- d$ano[d$prioritario == 1]

		layout_columns(
			value_box("Perfil", if (length(perfil)) perfil else "—", theme = "light"),
			value_box(paste("Risco em", ano_previsto),
					  if (length(risco_mun)) paste0(num_br(100 * risco_mun, 0), "%") else "—",
					  theme = "light"),
			value_box("Na lista do MMA",
					  if (length(anos_lista)) paste(min(anos_lista), "a", max(anos_lista)) else "nunca",
					  theme = "light")
		)
	})

	output$graf_desmat <- renderPlotly({
		d <- dados_municipio()
		plot_ly(d, x = ~ano) |>
			add_lines(y = ~desmat_km2, name = "Floresta (PRODES)", line = list(color = "#b2182b")) |>
			add_lines(y = ~perda_veg_nativa_km2, name = "Vegetação nativa (MapBiomas)",
					  line = list(color = "#e6ab02", dash = "dot")) |>
			layout(shapes = faixas_lista(d$ano[d$prioritario == 1]),
				   xaxis = list(title = ""), yaxis = list(title = "km²"),
				   legend = list(orientation = "h", y = -0.15)) |>
			config(displaylogo = FALSE)
	})

	output$graf_uso <- renderPlotly({
		d <- filter(dados_municipio(), !is.na(veg_nativa_pct))
		plot_ly(d, x = ~ano) |>
			add_lines(y = ~veg_nativa_pct, name = "Vegetação nativa", line = list(color = verde)) |>
			add_lines(y = ~pastagem_pct, name = "Pastagem", line = list(color = "#d95f02")) |>
			add_lines(y = ~agricultura_pct, name = "Agricultura", line = list(color = "#e6ab02")) |>
			layout(xaxis = list(title = ""), yaxis = list(title = "%", rangemode = "tozero"),
				   legend = list(orientation = "h", y = -0.15)) |>
			config(displaylogo = FALSE)
	})

	output$graf_saude <- renderPlotly({
		d <- filter(dados_municipio(), !is.na(internacoes_mil_hab))
		plot_ly(d, x = ~ano, y = ~internacoes_mil_hab, type = "bar",
				marker = list(color = "#4393c3"), name = "Internações") |>
			layout(xaxis = list(title = ""), yaxis = list(title = "por mil hab.")) |>
			config(displaylogo = FALSE)
	})

	# 4.3. Perfis ----

	output$graf_perfis <- renderPlotly({
		dados <- painel |>
			distinct(cod_ibge, nome) |>
			inner_join(perfis, by = "cod_ibge")

		plot_ly(dados, x = ~pastagem_pct, y = ~veg_nativa_pct, color = ~perfil,
				colors = cores_perfil, type = "scatter", mode = "markers",
				marker = list(size = 7, opacity = 0.7),
				text = ~paste0(nome, "<br>", perfil,
							   "<br>Agricultura: ", num_br(agricultura_pct), "%"),
				hoverinfo = "text") |>
			layout(xaxis = list(title = "Pastagem em 2023 (% do município)"),
				   yaxis = list(title = "Vegetação nativa em 2023 (% do município)"),
				   legend = list(orientation = "h", y = -0.12)) |>
			config(displaylogo = FALSE)
	})

	# 4.4. Risco ----

	output$graf_risco <- renderPlotly({
		top <- risco |>
			slice_max(risco_proximo_ano, n = 20) |>
			mutate(nome = paste0(municipio, " (", siglas_uf[as.character(uf)], ")"),
				   nome = reorder(nome, risco_proximo_ano),
				   lista = if_else(prioritario == 1, "Já na lista do MMA", "Fora da lista"))

		plot_ly(top, x = ~risco_proximo_ano, y = ~nome, color = ~lista,
				colors = c("Já na lista do MMA" = "grey60", "Fora da lista" = "#b2182b"),
				type = "bar", orientation = "h",
				text = ~paste0(nome, "<br>Risco: ", num_br(100 * risco_proximo_ano, 0), "%",
							   "<br>Desmatamento no último ano: ", num_br(desmat_km2), " km²"),
				hoverinfo = "text", textposition = "none") |>
			layout(xaxis = list(title = "Risco", tickformat = ".0%", range = c(0, 1)),
				   yaxis = list(title = ""), legend = list(orientation = "h", y = -0.1)) |>
			config(displaylogo = FALSE)
	})

	output$tabela_risco <- renderDT({
		risco |>
			transmute(Município = municipio, UF = siglas_uf[as.character(uf)],
					  `Desmatamento no último ano (km²)` = round(desmat_km2, 1),
					  `Na lista do MMA` = if_else(prioritario == 1, "sim", "não"),
					  Risco = round(risco_proximo_ano, 3)) |>
			datatable(rownames = FALSE, options = list(pageLength = 10, language = list(
				search = "Buscar:", lengthMenu = "Mostrar _MENU_",
				info = "_START_ a _END_ de _TOTAL_",
				paginate = list(previous = "Anterior", `next` = "Próxima")
			))) |>
			formatPercentage("Risco", 0)
	})

	# 4.5. Impacto ----

	output$graf_impacto <- renderPlotly({
		# uma série por comparação, cada uma com sua cor e suas barras de erro;
		# as duas ficam um pouco deslocadas para os intervalos não se sobreporem
		series <- list(
			list(letra = "A", nome = "Comparação com todos os que nunca entraram",
				 cor = "grey", desloca = -0.12),
			list(letra = "B", nome = "Comparação com quem teve a mesma trajetória",
				 cor = verde, desloca = 0.12)
		)

		grafico <- plot_ly()
		for (s in series) {
			d <- filter(impacto, startsWith(abordagem, s$letra)) |>
				arrange(anos_desde_entrada)
			grafico <- add_trace(
				grafico, data = d, x = d$anos_desde_entrada + s$desloca, y = d$estimativa,
				type = "scatter", mode = "markers", name = s$nome,
				marker = list(color = s$cor, size = 8),
				error_y = list(type = "data", array = 1.96 * d$erro, color = s$cor),
				text = paste0(d$anos_desde_entrada, " anos da entrada<br>Diferença: ",
							  num_br(100 * (exp(d$estimativa) - 1), 0), "%"),
				hoverinfo = "text"
			)
		}

		grafico |>
			layout(
				shapes = list(
					list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0,
						 line = list(color = "grey", width = 1)),
					list(type = "line", x0 = -0.5, x1 = -0.5, yref = "paper", y0 = 0, y1 = 1,
						 line = list(color = "grey", dash = "dash", width = 1))
				),
				xaxis = list(title = "Anos desde a entrada na lista (0 = ano de entrada)",
							 dtick = 1, zeroline = FALSE),
				yaxis = list(title = "Diferença no log(1 + desmatamento)", zeroline = FALSE),
				legend = list(orientation = "h", y = -0.15)
			) |>
			config(displaylogo = FALSE)
	})
}


# 5. Rodando ----

shinyApp(ui, server)
