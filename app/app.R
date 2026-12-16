# -----------------------------------------------------------------------------
# app.R
# Painel interativo do desmatamento nos municípios da Amazônia Legal.
#
# Três páginas:
#   - Reportagem (início): a história em capítulos, com os números das
#     análises (quando, onde, quem, o que vem, a lista funciona?)
#   - Sala de monitoramento: mapa escuro ano a ano, linha do tempo, filtro por
#     perfil e a ficha de cada município numa gaveta lateral
#   - Sobre: fontes, métodos e ressalvas
#
# Os textos e a ficha do município são escritos aqui, em R. Os gráficos são
# desenhados no navegador, com a biblioteca d3 (arquivos em www/).
# Os dados vêm de dados/ e de www/dados.json, preparados pelo R/05_dados_painel.R.
#
# Para rodar no computador: shiny::runApp("app")
# -----------------------------------------------------------------------------


# 0. Setup ----

library(bslib)     # layout e tema (Bootstrap 5)
library(dplyr)     # manipulação de dados
library(htmltools) # pedaços de HTML (textos com destaques)
library(jsonlite)  # leitura do resumo em .json
library(readr)     # leitura de .csv
library(shiny)     # o aplicativo

# área de Pernambuco (IBGE), para dar escala ao total derrubado
area_pernambuco_km2 <- 98068

# cores dos perfis (as mesmas do www/graficos.js)
cores_perfil <- c("Floresta conservada" = "#0F7A4C", "Pecuária" = "#C27A26",
				  "Agricultura" = "#6A55A8")

# textos curtos que descrevem cada perfil (conferidos com as medianas do 02_perfis.R)
descricao_perfis <- c(
	"Floresta conservada" = "Muita mata em pé, em municípios enormes do Amazonas e do Pará. Por serem grandes, alguns ainda estão entre os que mais derrubam.",
	"Pecuária" = "Do Maranhão a Rondônia, passando pelo sul do Pará: pasto em boa parte do território e a maior perda recente de vegetação.",
	"Agricultura" = "Lavoura no Mato Grosso e no Tocantins: perda recente menor que na pecuária e PIB por pessoa bem mais alto."
)


# 1. Banco de dados ----

# 1.1. Resumo: o mesmo arquivo que o navegador usa para desenhar os gráficos
resumo_geral <- read_json("www/dados.json", simplifyVector = TRUE)
resumo <- resumo_geral$resumo
totais <- resumo_geral$totais
anos <- resumo_geral$anos
impacto <- resumo_geral$impacto_resultados

# municípios do que mais desmatou para o que menos desmatou (2008 a 2026)
municipios <- resumo_geral$municipios |>
	mutate(nome = paste0(municipio, " (", uf, ")"),
		   desmat_ultimo_ano = vapply(serie, \(x) x[length(x)], numeric(1)),
		   posicao_acum = row_number())

# 1.2. Painel município × ano, para a ficha (uso da terra e saúde)
perfis <- read_csv("dados/perfis.csv", show_col_types = FALSE)

painel <- read_csv("dados/painel.csv", show_col_types = FALSE) |>
	left_join(select(perfis, cod_ibge, perfil), by = "cod_ibge")

# mediana de cada perfil, ano a ano: a régua da ficha
mediana_perfil <- painel |>
	group_by(perfil, ano) |>
	summarise(mediana = median(desmat_km2), .groups = "drop")

# 1.3. Números que aparecem nos textos
ultimo_ano <- max(anos)
total_ano <- function(ano) totais$desmat[totais$ano == ano]
queda_pct <- round(100 * (1 - total_ano(ultimo_ano) / total_ano(min(anos))))

# o pico depois da queda de 2008 a 2012
pior_ano <- totais |>
	filter(ano > 2012) |>
	slice_max(desmat) |>
	pull(ano)

ingenua <- impacto[1, ]
pareada <- impacto[2, ]


# 2. Funções acessórias ----

# 2.1. Números no padrão brasileiro (1.234,5)
# (arredonda o 5 para cima, como o navegador; o round() do R arredonda o 5
# para o par, e 74,5 viraria 74 no texto e 75 no gráfico)
num_br <- function(x, digitos = 0) {
	arredondado <- floor(x * 10^digitos + 0.5) / 10^digitos
	formatC(arredondado, format = "f", digits = digitos, big.mark = ".",
			decimal.mark = ",")
}

# 2.2. Texto com destaques colados, sem espaço sobrando: o htmltools põe uma
# quebra de linha entre cada pedaço de um parágrafo, e ela vira espaço na tela
# ("1º ." em vez de "1º.")
colado <- function(...) {
	partes <- lapply(list(...), \(x) {
		if (inherits(x, c("shiny.tag", "shiny.tag.list", "html"))) as.character(x)
		else htmlEscape(as.character(x))
	})
	HTML(paste0(unlist(partes), collapse = ""))
}

# 2.3. Um passo da rolagem: o texto de um período, que acende a curva
passo <- function(inicio, fim, ...) {
	div(class = "passo", `data-inicio` = inicio, `data-fim` = fim,
		div(span(class = "anos", paste0(inicio, "–", fim)), ...))
}

# 2.4. Link que abre a ficha do município na sala
link_municipio <- function(cod, nome) a(href = paste0("#municipio-", cod), nome)

# 2.5. Bolinha com a cor do perfil + nome
chip_perfil <- function(perfil) {
	span(class = "chip", style = paste0("--c:", cores_perfil[[perfil]]), perfil)
}

# 2.6. Cartão de um perfil: mapinha (desenhado no navegador) e as medianas
cartao_perfil <- function(p) {
	medianas <- perfis |>
		filter(perfil == p) |>
		summarise(veg = median(veg_nativa_pct), past = median(pastagem_pct),
				  pib = median(pib_per_capita), n = n())
	div(
		div(class = "perfil-mapa", `data-perfil` = p),
		h3(chip_perfil(p)),
		p(colado(span(class = "n", paste(medianas$n, "municípios.")), " Na mediana: ",
				 num_br(medianas$veg), "% de vegetação nativa, ", num_br(medianas$past),
				 "% de pasto e PIB de R$ ", num_br(medianas$pib / 1000), " mil por pessoa. ",
				 descricao_perfis[[p]]))
	)
}


# 3. Interface ----

# 3.1. Reportagem ----

# tabela dos 15 com mais risco de estar entre os 10% que mais desmatam no ano seguinte
maior_risco <- municipios |>
	filter(posicao_risco <= 15) |>
	arrange(posicao_risco)

tabela_risco <- tags$table(
	class = "risco",
	tags$thead(tags$tr(tags$th(class = "num", "#"), tags$th("Município"),
					   tags$th(class = "num", paste("Derrubado em", ultimo_ano)),
					   tags$th("Lista do MMA"))),
	tags$tbody(lapply(seq_len(nrow(maior_risco)), \(i) {
		m <- maior_risco[i, ]
		tags$tr(class = if (m$prior == 0) "fora",
				tags$td(class = "num", m$posicao_risco),
				tags$td(link_municipio(m$cod_ibge, m$nome)),
				tags$td(class = "num", paste(num_br(m$desmat_ultimo_ano), "km²")),
				tags$td(class = "selo", if (m$prior == 1) "já esteve" else "nunca esteve"))
	}))
)

pagina_historia <- div(
	class = "historia",
	a(class = "ir-sala", href = "#sala", "Entrar na sala de monitoramento"),

	# capa
	tags$header(
		class = "capa",
		div(
			h1("Dezenove anos de floresta no chão"),
			p(class = "linha-fina",
			  paste0("De 2008 a ", ultimo_ano, ", os satélites do INPE registraram ",
			  	   num_br(resumo$total_km2), " km² de floresta derrubada na Amazônia Legal: ",
			  	   "cerca de ", num_br(resumo$total_km2 / area_pernambuco_km2, 1),
			  	   " vezes a área de Pernambuco.")),
			p(class = "assinatura", "Ricardo Silveira-Filho, dezembro de 2026", br(),
			  "Exploração pessoal com dados públicos"),
			a(class = "rolar", href = "#quando", onclick = "document.getElementById('quando').scrollIntoView({behavior:'smooth'}); return false;",
			  "Role para ler ↓")
		),
		div(div(class = "mapa-capa", id = "capa-mapa"),
			div(class = "legenda-rampa", id = "capa-legenda"))
	),

	# quando
	tags$section(
		class = "capitulo", id = "quando",
		div(class = "largo",
			div(class = "pergunta", "Quando"),
			h2("A queda, a volta e a nova queda"),
			div(class = "guiada",
				div(
					passo(2008, 2012,
						  paste0("Em quatro anos, a taxa cai de ", num_br(total_ano(2008)), " para ",
						  	   num_br(total_ano(2012)), " km². São os anos do plano federal contra o ",
						  	   "desmatamento, da lista de municípios prioritários e do crédito rural condicionado.")),
					passo(2013, 2018,
						  paste0("A queda para e o desmatamento volta a subir devagar, até passar de ",
						  	   num_br(total_ano(2018)), " km² em 2018.")),
					passo(2019, pior_ano,
						  paste0("Em 2019 dá um salto, e em ", pior_ano, " chega a ", num_br(total_ano(pior_ano)),
						  	   " km², quase o mesmo nível de 2008.")),
					passo(pior_ano + 1, ultimo_ano,
						  paste0("Nova queda, forte: ", num_br(total_ano(ultimo_ano)), " km² em ", ultimo_ano,
						  	   ", ", queda_pct, "% abaixo de 2008 e o menor valor da série."),
						  br(), a(class = "para-sala", href = paste0("#sala-", pior_ano),
						  		"Ver o mapa ano a ano na sala"))
				),
				div(class = "grafico", div(id = "quando-curva"))
			)
		)
	),

	# onde
	tags$section(
		class = "capitulo",
		div(class = "texto",
			div(class = "pergunta", "Onde"),
			h2(paste0(num_br(resumo$pct_10pct, 1), "% do desmatamento ficou em ",
					  resumo$n_10pct, " municípios")),
			p(paste0("Cada traço abaixo é um município, do que mais derrubou ao que menos derrubou de 2008 a ",
					 ultimo_ano, ". Os primeiros 10% somam quase três quartos de tudo; a maioria dos outros mal aparece."))),
		div(class = "largo", div(class = "fila", id = "onde-fila")),
		div(class = "texto",
			tags$ol(class = "lista-nomes",
					lapply(1:10, \(i) tags$li(colado(paste0(i, ". "),
													 link_municipio(municipios$cod_ibge[i], municipios$nome[i]), " ",
													 span(paste(num_br(municipios$acum[i]), "km²")))))))
	),

	# quem
	tags$section(
		class = "capitulo",
		div(class = "texto",
			div(class = "pergunta", "Quem"),
			h2("Três tipos de município"),
			p(paste("Agrupei os municípios por oito características: quanto de vegetação nativa resta,",
					"quanto perdeu nos últimos anos, quanto é pasto ou lavoura, PIB por pessoa, densidade",
					"de gente e internações por doença respiratória. Saíram três perfis."))),
		div(class = "largo",
			div(class = "tres", lapply(names(cores_perfil), cartao_perfil)),
			a(class = "para-sala", href = "#sala", "Filtrar por perfil na sala"))
	),

	# o que vem
	tags$section(
		class = "capitulo",
		div(class = "texto",
			div(class = "pergunta", "O que vem"),
			h2(paste("Quem deve liderar em", resumo$ano_previsto)),
			p(paste0("Treinei um modelo para prever quais municípios vão estar entre os 10% que mais ",
					 "desmatam no ano seguinte. Ele acerta muito (AUC de ", num_br(resumo$auc_modelo, 3),
					 "), mas quase só repete o óbvio: apostar em quem desmatou muito este ano ",
					 "já chega a ", num_br(resumo$auc_referencia, 3), ". Dos 15 de maior risco, ",
					 resumo$top15_na_lista, " já estiveram na lista de prioritários do governo.",
					 if (length(resumo$top15_fora)) paste0(" A exceção é ", paste(resumo$top15_fora, collapse = ", "), "."))),
			tabela_risco,
			p(class = "nota", "Clique num município para abrir a ficha dele."))
	),

	# a lista funciona?
	tags$section(
		class = "capitulo",
		div(class = "texto",
			div(class = "pergunta", "A lista funciona?"),
			h2("Um efeito que some quando a comparação é justa"),
			p(paste0("Comparando quem entrou na lista de prioritários com todos os que nunca entraram, ",
					 "o desmatamento cai ", num_br(abs(ingenua$efeito_pct)), "% depois da entrada. ",
					 "Mas quem entra já vinha em queda antes. Quando comparo cada município com outro que ",
					 "tinha a mesma trajetória, o efeito fica em +", num_br(pareada$efeito_pct),
					 "%, com intervalo de −", num_br(abs(pareada$ic95_inf_pct)), "% a +",
					 num_br(pareada$ic95_sup_pct), "%: não dá para dizer que a lista, sozinha, mudou alguma coisa."))),
		div(class = "texto", style = "max-width:820px", div(id = "impacto-grafico"))
	),

	# fim
	tags$footer(
		class = "fim",
		div(class = "texto",
			h2(paste("Explore os", resumo$n_municipios, "municípios")),
			p(paste0("Na sala de monitoramento, o mapa anda ano a ano, de 2008 a ", ultimo_ano,
					 ". Dá para filtrar por perfil e abrir a ficha de cada município.")),
			a(class = "botao-sala", href = "#sala", "Entrar na sala"),
			p(class = "fontes",
			  colado("Fontes: PRODES/INPE (TerraBrasilis), MapBiomas coleção 11, IBGE (SIDRA e malhas), ",
			  	   "SIH/SUS (TabNet) e lista de municípios prioritários do MMA. ",
			  	   a(href = "#sobre", "Métodos e ressalvas"), ". Código em R: ",
			  	   a(href = "https://github.com/rsilveirafh/desmatamento-amazonia", target = "_blank",
			  	     "github.com/rsilveirafh/desmatamento-amazonia"), ".")))
	)
)

# 3.2. Sala de monitoramento ----

pagina_sala <- div(
	class = "sala",
	div(
		class = "grade-sala",
		tags$header(
			class = "topo",
			h1("Desmatamento na Amazônia Legal"),
			span(class = "sub", paste0(resumo$n_municipios, " municípios, ano a ano, de 2008 a ", ultimo_ano)),
			tags$nav(
				tags$input(class = "busca", id = "sala-busca", list = "sala-nomes", type = "search",
						   placeholder = "Procure um município", `aria-label` = "Procure um município"),
				tags$datalist(id = "sala-nomes"),
				a(href = "#historia", "Reportagem"),
				a(href = "#sobre", "Sobre os dados")
			)
		),
		div(class = "palco",
			div(id = "sala-mapa"),
			div(class = "legenda-rampa", id = "sala-legenda")),
		tags$aside(
			class = "trilho",
			div(div(class = "ano-grande", id = "sala-ano"),
				div(class = "total", id = "sala-total"),
				div(class = "variacao", id = "sala-variacao")),
			div(h2("Perfil dos municípios"),
				div(class = "filtros", id = "sala-filtros")),
			div(h2(id = "sala-titulo-top"),
				tags$ol(class = "top", id = "sala-top")),
			p(class = "dica-clique", "Clique num município, no mapa ou na lista, para abrir a ficha.")
		),
		div(class = "tempo",
			tags$button(class = "tocar", id = "sala-tocar", type = "button",
						`aria-label` = "Tocar a linha do tempo", "▶"),
			div(class = "barras", id = "sala-barras", role = "group", `aria-label` = "Escolha o ano"))
	),

	# a ficha do município, que desliza da direita
	tags$aside(
		class = "gaveta", id = "ficha", `aria-hidden` = "true", `aria-label` = "Ficha do município",
		tags$button(class = "fechar", type = "button", `aria-label` = "Fechar a ficha", "×"),
		div(class = "cabeca", uiOutput("ficha_cabeca"), div(id = "ficha-mapa")),
		uiOutput("ficha_frases"),
		div(class = "graficos",
			h3("Desmatamento por ano (PRODES)"),
			div(class = "legenda-ficha",
				span(tags$i(style = "background:#C2381F"), "derrubado no município (km²)"),
				span(tags$i(class = "tracejado"), "mediana do perfil")),
			div(id = "ficha-desmat"),
			h3("Vegetação nativa, pasto e lavoura (% da área, MapBiomas)"),
			div(id = "ficha-uso"),
			h3("Internações por doença respiratória (por mil habitantes, SUS)"),
			div(id = "ficha-saude"),
			p(class = "nota", "Em 2020 e 2021 as internações caem em todo o país por causa da pandemia de covid-19."))
	)
)

# 3.3. Sobre ----

pagina_sobre <- div(
	class = "sobre",
	a(class = "voltar", href = "#historia", "← Voltar à reportagem"),
	h1("Sobre este painel"),
	p(colado("Exploração pessoal, por curiosidade, com dados públicos de ", resumo$n_municipios,
			 " municípios da Amazônia Legal, de 2008 a ", ultimo_ano, ". Todo o código está no GitHub, em ",
			 a(href = "https://github.com/rsilveirafh/desmatamento-amazonia", target = "_blank",
			   "rsilveirafh/desmatamento-amazonia"), ".")),
	h2("Fontes"),
	tags$ul(
		tags$li("Desmatamento de floresta: PRODES/INPE (TerraBrasilis)."),
		tags$li("Uso e cobertura da terra: MapBiomas, coleção 11."),
		tags$li("Internações por doenças do aparelho respiratório: SIH/SUS, DATASUS (TabNet)."),
		tags$li("População, PIB e rebanho: IBGE (SIDRA); limites municipais: IBGE."),
		tags$li("Lista de municípios prioritários: Seixas (2026), Zenodo, doi:10.5281/zenodo.24092794.")
	),
	h2("Como foi feito"),
	tags$ul(
		tags$li(paste("Perfis: agrupamento k-means com oito características padronizadas; o número de grupos",
					  "saiu da silhueta, e um agrupamento hierárquico concordou em 75% dos municípios.")),
		tags$li(paste("Risco: floresta aleatória e regressão logística para prever quem fica entre os 10% que",
					  "mais desmatam no ano seguinte, com validação espacial (blocos de municípios) e no tempo.")),
		tags$li(paste("Impacto da lista: estudo de evento. A comparação ingênua usa todos os municípios que nunca",
					  "entraram; a pareada compara cada município com outro de trajetória parecida antes da entrada."))
	),
	h2("Ressalvas"),
	tags$ul(
		tags$li("O PRODES mede corte raso de floresta; não pega degradação nem a perda de cerrado."),
		tags$li(paste0("O ano de ", ultimo_ano, " ainda não tem MapBiomas nem dados do SUS.")),
		tags$li("Associação não é causa: os perfis e o risco descrevem padrões, não explicam por que eles existem.")
	),
	p("Ricardo Silveira-Filho")
)

# 3.4. Página com as três partes ----

ui <- page(
	title = "Desmatamento na Amazônia Legal",
	lang = "pt-BR",
	theme = bs_theme(
		version = 5,
		bg = "#F3F5F1", fg = "#1A2420", primary = "#C2381F",
		base_font = font_collection("Literata", "Georgia", "serif"),
		heading_font = font_collection("Archivo", "system-ui", "sans-serif")
	),
	tags$head(
		tags$meta(name = "description",
				  content = "Desmatamento nos 772 municípios da Amazônia Legal, de 2008 a 2026: reportagem e sala de monitoramento."),
		tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
		tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
		tags$link(rel = "stylesheet",
				  href = "https://fonts.googleapis.com/css2?family=Archivo:wdth,wght@62..125,400..900&family=Literata:ital,opsz,wght@0,7..72,400;0,7..72,600;1,7..72,400&display=swap"),
		tags$link(rel = "stylesheet", href = "estilo.css"),
		tags$script(src = "https://cdn.jsdelivr.net/npm/d3@7/dist/d3.min.js"),
		tags$script(src = "graficos.js", defer = NA),
		tags$script(src = "historia.js", defer = NA),
		tags$script(src = "sala.js", defer = NA),
		tags$script(src = "ficha.js", defer = NA)
	),
	navset_hidden(
		id = "pagina",
		nav_panel_hidden("historia", pagina_historia),
		nav_panel_hidden("sala", pagina_sala),
		nav_panel_hidden("sobre", pagina_sobre)
	)
)


# 4. Servidor ----

server <- function(input, output, session) {

	# 4.1. Navegação ----
	# O navegador lê o endereço (#sala, #sobre, #municipio-...) e avisa qual
	# página foi pedida; aqui ela é mostrada, e o navegador ajusta a rolagem.
	observeEvent(input$pagina_pedida, {
		nav_select("pagina", input$pagina_pedida)
		session$sendCustomMessage("pagina_mostrada", input$pagina_pedida)
	})

	# 4.2. Ficha do município ----

	# o município escolhido (clique no mapa, na lista ou na busca)
	ficha <- reactive({
		req(input$municipio)
		codigo <- as.numeric(input$municipio)
		list(
			resumo = filter(municipios, cod_ibge == codigo),
			anos = filter(painel, cod_ibge == codigo) |> arrange(ano)
		)
	})

	output$ficha_cabeca <- renderUI({
		m <- ficha()$resumo
		req(nrow(m) == 1)
		div(h2(class = "nome", m$municipio),
			p(class = "uf", span(m$uf), chip_perfil(m$perfil)))
	})

	output$ficha_frases <- renderUI({
		m <- ficha()$resumo
		d <- ficha()$anos
		req(nrow(m) == 1)

		# o último ano comparado com os municípios do mesmo perfil
		mesmo_perfil <- filter(municipios, perfil == m$perfil)
		posicao_perfil <- sum(mesmo_perfil$desmat_ultimo_ano > m$desmat_ultimo_ano) + 1
		mediana_ultimo <- median(mesmo_perfil$desmat_ultimo_ano)
		comparacao <- if (posicao_perfil <= 10) {
			colado("o ", tags$b(paste0(posicao_perfil, "º maior")), " entre os ",
				   nrow(mesmo_perfil), " municípios do perfil")
		} else if (m$desmat_ultimo_ano > 1.5 * mediana_ultimo) {
			paste0("acima da mediana do perfil (", num_br(mediana_ultimo, 1), " km²)")
		} else if (m$desmat_ultimo_ano < mediana_ultimo / 1.5) {
			paste0("abaixo da mediana do perfil (", num_br(mediana_ultimo, 1), " km²)")
		} else {
			paste0("perto da mediana do perfil (", num_br(mediana_ultimo, 1), " km²)")
		}

		# anos em que esteve na lista de prioritários
		anos_lista <- d$ano[d$prioritario == 1]
		lista <- if (length(anos_lista)) {
			paste0("Esteve na lista de prioritários de ", min(anos_lista), " a ", max(anos_lista), ".")
		} else {
			"Nunca esteve na lista de prioritários."
		}
		risco <- if (!is.na(m$posicao_risco)) {
			colado(" No ranking de risco para ", resumo$ano_previsto, ", está em ",
				   tags$b(paste0(m$posicao_risco, "º")), ".")
		}

		div(class = "frases",
			p(colado("Derrubou ", tags$b(paste(num_br(m$acum), "km²")), " de 2008 a ", ultimo_ano, ", o ",
					 tags$b(paste0(m$posicao_acum, "º")), " entre os ", nrow(municipios), " municípios.")),
			p(colado("Em ", ultimo_ano, " foram ", tags$b(paste(num_br(m$desmat_ultimo_ano, 1), "km²")),
					 ", ", comparacao, ".")),
			p(colado("Resta ", tags$b(paste0(num_br(m$veg), "%")), " de vegetação nativa; o pasto ocupa ",
					 tags$b(paste0(num_br(m$past), "%")), " (MapBiomas, ", resumo$ultimo_mapbiomas, ").")),
			p(colado(lista, risco)))
	})

	# os números dos gráficos vão para o navegador, que desenha (www/ficha.js)
	observeEvent(ficha(), {
		d <- ficha()$anos
		m <- ficha()$resumo
		req(nrow(d) > 0)
		regua <- mediana_perfil |>
			filter(perfil == m$perfil) |>
			arrange(ano)
		session$sendCustomMessage("ficha", list(
			anos = d$ano,
			desmat = d$desmat_km2,
			mediana_perfil = regua$mediana,
			veg = d$veg_nativa_pct,
			past = d$pastagem_pct,
			agri = d$agricultura_pct,
			internacoes = d$internacoes_mil_hab
		))
	})
}


# 5. Rodando ----

shinyApp(ui, server)
