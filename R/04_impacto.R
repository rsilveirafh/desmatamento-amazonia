# -----------------------------------------------------------------------------
# 04_impacto.R
# Avaliação de impacto: entrar na lista de municípios prioritários do MMA
# reduziu o desmatamento?
#
# Desde 2008, o MMA publica uma lista dos municípios que mais desmatam. Quem
# entra passa a ter mais fiscalização, restrição de crédito rural e embargo de
# áreas. Os municípios entraram em anos diferentes (2008, 2009, 2011, 2012,
# 2017 e assim por diante), o que permite comparar quem entrou com quem não
# entrou, antes e depois da entrada (diferenças em diferenças).
#
# O problema: o critério de entrada é ter desmatamento alto E em alta nos anos
# anteriores. Ou seja, o município entra na lista logo depois de um pico. Depois
# de um pico, o desmatamento tende a cair de qualquer jeito (volta à média), e
# essa queda pode ser confundida com o efeito da lista.
#
# Por isso o script tem duas partes:
#   A. a estimativa "ingênua" (todos os municípios que nunca entraram servem de
#      comparação), que mostra o problema no gráfico de evento;
#   B. a correção: cada município que entrou é comparado com municípios que
#      tiveram a MESMA trajetória de desmatamento nos anos antes da entrada e
#      não entraram na lista. Se os dois tiveram o mesmo pico, a volta à média
#      acontece nos dois, e o que sobra de diferença é o efeito da lista.
#
# Entrada: data/painel.csv (do 01_base.R)
# Saídas:
#   - data/impacto_resultados.csv     (efeito médio nas duas abordagens)
#   - data/impacto_pares.csv          (quem foi comparado com quem)
#   - data/impacto_evento.csv         (efeito ano a ano, para o painel)
#   - figuras/impacto_evento.png      (efeito ano a ano, antes e depois da entrada)
# -----------------------------------------------------------------------------


# 0. Setup ----

library(dplyr)   # manipulação de dados
library(fixest)  # regressões com efeitos fixos e o estimador de Sun e Abraham
library(ggplot2) # gráficos
library(here)    # caminhos a partir da raiz do projeto
library(purrr)   # repetir uma função para vários itens (map)
library(readr)   # leitura e escrita de .csv
library(tidyr)   # pivotar tabelas


# 1. Banco de dados ----

painel <- read_csv(here("data/painel.csv"), show_col_types = FALSE)


# 2. Quem foi tratado, e quando ----

# A "turma" de cada município é o primeiro ano em que ele apareceu na lista.
# Quem nunca entrou fica com turma 10000, o código que o fixest usa para
# "nunca tratado".
turmas <- painel |>
	filter(prioritario == 1) |>
	summarise(turma = min(ano), .by = cod_ibge)

base_impacto <- painel |>
	left_join(turmas, by = join_by(cod_ibge)) |>
	mutate(
		turma = coalesce(turma, 10000),
		# log(1 + km²): o efeito vira, aproximadamente, uma variação percentual
		log_desmat = log1p(desmat_km2)
	)

# A turma de 2008 entrou no primeiro ano do painel: não há nenhum ano "antes"
# para comparar, então ela fica de fora das duas abordagens.
base_impacto <- filter(base_impacto, turma != 2008)

count(distinct(base_impacto, cod_ibge, turma), turma) |> print(n = Inf)

# função acessória: transforma um efeito em log numa variação em %
em_pct <- function(x) 100 * (exp(x) - 1)


# 3. Parte A: a estimativa ingênua ----

# Diferenças em diferenças com entrada escalonada, pelo estimador de Sun e
# Abraham (2021): cada turma é comparada com os municípios que nunca entraram
# na lista. Os erros-padrão são agrupados por município (o mesmo município
# aparece em vários anos, e esses anos não são independentes).

modelo_ingenuo <- feols(log_desmat ~ sunab(turma, ano) | cod_ibge + ano,
						data = base_impacto, cluster = ~cod_ibge)

att_ingenuo <- summary(modelo_ingenuo, agg = "ATT")$coeftable["ATT", ]

# efeito em cada ano em relação à entrada (o ano -1 é a referência, igual a 0)
evento_ingenuo <- coeftable(modelo_ingenuo) |>
	as_tibble(rownames = "termo") |>
	transmute(
		anos_desde_entrada = as.integer(sub("ano::", "", termo)),
		estimativa = Estimate,
		erro = `Std. Error`
	)


# 4. Parte B: a correção, comparando com quem teve a mesma trajetória ----

# 4.1. Como os pares são escolhidos
#
# Para cada turma (ano de entrada g):
#   - tratados: os municípios que entraram na lista em g;
#   - candidatos a comparação: os que não estavam na lista até g + 4 (nunca
#     entraram, ou só entraram bem depois). Assim, nos anos de comparação
#     depois de g, eles continuam sem tratamento;
#   - para cada tratado, escolho o candidato mais parecido no desmatamento
#     de g - 1, g - 2 e g - 3 (a trajetória que levou à entrada) e no
#     desmatamento acumulado até 2007 (o tamanho da fronteira). A distância é a
#     de Mahalanobis, que leva em conta a escala e a correlação das variáveis.
#
# Só entram turmas com pelo menos 3 anos antes da entrada no painel (de 2011
# em diante, porque o painel começa em 2008).

vizinhos <- 1 # testei 3: os pares ficam piores (mais longe dos tratados)
janela_depois <- 4 # anos depois da entrada que entram na comparação
janela_antes <- 5  # anos antes da entrada que entram na comparação

# desmatamento de cada município em cada ano, numa linha por município
# (colunas d2008, d2009, ...), para montar a trajetória de cada turma
largo <- base_impacto |>
	select(cod_ibge, ano, log_desmat) |>
	pivot_wider(names_from = ano, values_from = log_desmat, names_prefix = "d")

info_municipio <- base_impacto |>
	distinct(cod_ibge, municipio, uf, turma, desmat_ate_2007_km2)

# função acessória: monta os pares de uma turma
pareia_turma <- function(g) {
	colunas <- paste0("d", g - 1:3)

	candidatos <- info_municipio |>
		left_join(largo, by = join_by(cod_ibge)) |>
		mutate(acumulado = log1p(desmat_ate_2007_km2)) |>
		select(cod_ibge, turma, all_of(colunas), acumulado)

	tratados <- filter(candidatos, turma == g)
	controles <- filter(candidatos, turma > g + janela_depois)

	# matriz de covariância dos candidatos, usada na distância de Mahalanobis
	variaveis <- c(colunas, "acumulado")
	covariancia <- cov(select(candidatos, all_of(variaveis)))

	map(seq_len(nrow(tratados)), \(i) {
		alvo <- unlist(tratados[i, variaveis])
		distancia <- mahalanobis(select(controles, all_of(variaveis)), alvo, covariancia)
		tibble(
			turma = g,
			tratado = tratados$cod_ibge[i],
			controle = controles$cod_ibge[order(distancia)[1:vizinhos]],
			distancia = sort(distancia)[1:vizinhos]
		)
	}) |>
		list_rbind()
}

turmas_pareadas <- sort(unique(base_impacto$turma[base_impacto$turma >= 2011 &
												  	base_impacto$turma < 10000]))

pares <- map(turmas_pareadas, pareia_turma) |>
	list_rbind()

pares |>
	left_join(select(info_municipio, tratado = cod_ibge, nome_tratado = municipio),
			  by = join_by(tratado)) |>
	left_join(select(info_municipio, controle = cod_ibge, nome_controle = municipio),
			  by = join_by(controle)) |>
	write_csv(here("data/impacto_pares.csv"))

# 4.2. Base empilhada
#
# Cada turma vira um "experimento" próprio, com seus tratados e seus controles,
# nos anos de g - 5 a g + 4. Os experimentos são empilhados numa base só. Um
# mesmo município pode servir de controle em mais de uma turma; por isso cada
# linha leva um identificador da pilha (turma) junto com o município.
#
# Peso: cada tratado vale 1, e cada um dos seus controles vale 1/vizinhos, para
# que cada tratado tenha o mesmo peso que o conjunto dos seus pares.

empilhada <- pares |>
	select(turma, tratado, controle) |>
	pivot_longer(c(tratado, controle), names_to = "papel", values_to = "cod_ibge") |>
	summarise(peso = if_else(first(papel) == "tratado", 1, sum(1 / vizinhos)),
			  .by = c(turma, cod_ibge, papel)) |>
	left_join(select(base_impacto, cod_ibge, ano, log_desmat),
			  by = join_by(cod_ibge), relationship = "many-to-many") |>
	mutate(
		evento = ano - turma,
		tratado = as.integer(papel == "tratado"),
		depois = as.integer(evento >= 0),
		pilha_municipio = paste(turma, cod_ibge),
		pilha_ano = paste(turma, ano)
	) |>
	filter(between(evento, -janela_antes, janela_depois))

# 4.3. Estimação
#
# Efeito em cada ano em relação à entrada (ano -1 como referência), com efeito
# fixo de município e de ano dentro de cada pilha:
#   log_desmat ~ tratado × ano do evento | município (na pilha) + ano (na pilha)
#
# Atenção ao ler o gráfico: os anos -1, -2 e -3 foram usados para escolher os
# pares, então ali a diferença é perto de zero por construção. O teste de
# verdade de que os pares são comparáveis está nos anos -4 e -5, que não
# entraram na escolha.

modelo_pareado_evento <- feols(
	log_desmat ~ i(evento, tratado, ref = -1) | pilha_municipio + pilha_ano,
	data = empilhada, weights = ~peso, cluster = ~cod_ibge
)

evento_pareado <- coeftable(modelo_pareado_evento) |>
	as_tibble(rownames = "termo") |>
	transmute(
		anos_desde_entrada = as.integer(sub("evento::(-?[0-9]+):tratado", "\\1", termo)),
		estimativa = Estimate,
		erro = `Std. Error`
	)

# Efeito médio depois da entrada: a média dos efeitos dos anos 0 a 4, todos
# medidos contra o ano -1. Não comparo com a média de todos os anos antes da
# entrada porque, mesmo entre os pares, os tratados vinham subindo mais rápido
# (anos -5 e -4 abaixo de zero no gráfico): essa subida entraria como "efeito".
# O erro-padrão da média sai da matriz de covariância dos coeficientes.
coeficientes <- coef(modelo_pareado_evento)
depois_entrada <- grep("::[0-4]:", names(coeficientes))
pesos_media <- rep(1 / length(depois_entrada), length(depois_entrada))

media_pareada <- sum(pesos_media * coeficientes[depois_entrada])
erro_pareado <- sqrt(drop(t(pesos_media) %*%
						  	vcov(modelo_pareado_evento)[depois_entrada, depois_entrada] %*%
						  	pesos_media))

att_pareado <- c(
	"Estimate" = media_pareada,
	"Std. Error" = erro_pareado,
	"Pr(>|t|)" = 2 * pnorm(-abs(media_pareada / erro_pareado))
)


# 5. Resultados ----

resultados <- tibble(
	abordagem = c("A. ingênua (Sun e Abraham, todos os que nunca entraram)",
				  "B. pareada (mesma trajetória antes da entrada; anos 0 a 4 contra o ano -1)"),
	tratados = c(n_distinct(base_impacto$cod_ibge[base_impacto$turma < 10000]),
				 n_distinct(pares$tratado)),
	efeito_log = c(att_ingenuo["Estimate"], att_pareado["Estimate"]),
	erro_padrao = c(att_ingenuo["Std. Error"], att_pareado["Std. Error"]),
	p_valor = c(att_ingenuo["Pr(>|t|)"], att_pareado["Pr(>|t|)"])
) |>
	mutate(
		efeito_pct = em_pct(efeito_log),
		ic95_inf_pct = em_pct(efeito_log - 1.96 * erro_padrao),
		ic95_sup_pct = em_pct(efeito_log + 1.96 * erro_padrao),
		across(where(is.numeric), \(x) round(x, 3))
	)

print(resultados)
write_csv(resultados, here("data/impacto_resultados.csv"))


# 6. Gráfico de evento ----

nomes_abordagens <- c(
	"A. ingênua: comparação com todos os que nunca entraram",
	"B. pareada: comparação com quem teve a mesma trajetória"
)

evento <- bind_rows(
	setNames(list(evento_ingenuo, evento_pareado), nomes_abordagens),
	.id = "abordagem"
) |>
	# o ano -1 é a referência (zero por definição)
	bind_rows(tibble(abordagem = nomes_abordagens, anos_desde_entrada = -1L,
					 estimativa = 0, erro = 0)) |>
	filter(between(anos_desde_entrada, -janela_antes, janela_depois))

grafico_evento <- ggplot(evento, aes(x = anos_desde_entrada, y = estimativa)) +
	geom_hline(yintercept = 0, color = "grey50") +
	geom_vline(xintercept = -0.5, linetype = "dashed", color = "grey50") +
	# faixa dos anos usados para escolher os pares (só vale para a parte B)
	annotate("rect", xmin = -3.5, xmax = -0.5, ymin = -Inf, ymax = Inf,
			 alpha = 0.08, fill = "#1b7837") +
	geom_pointrange(aes(ymin = estimativa - 1.96 * erro, ymax = estimativa + 1.96 * erro),
					color = "#1b7837", size = 0.3) +
	facet_wrap(~abordagem, ncol = 1) +
	scale_x_continuous(breaks = -janela_antes:janela_depois) +
	labs(x = "Anos desde a entrada na lista (0 = ano de entrada)",
		 y = "Diferença no log(1 + desmatamento)",
		 title = "Desmatamento antes e depois de entrar na lista de prioritários",
		 subtitle = paste("Barras: intervalo de 95%. Faixa verde: anos usados para",
		 				 "escolher os pares na parte B.")) +
	theme_minimal()

ggsave(here("figuras/impacto_evento.png"), grafico_evento, width = 7, height = 7, dpi = 150)

# as estimativas ano a ano também vão para uma tabela (o painel usa)
write_csv(evento, here("data/impacto_evento.csv"))


# 7. Como ler o resultado ----

# - A estimativa ingênua (A) mostra queda grande, mas o gráfico de evento dela
#   mostra que o desmatamento dos tratados subia muito nos anos antes da entrada.
#   Ela mistura o efeito da lista com a volta à média depois do pico.
# - A pareada (B) compara com quem teve trajetória parecida. Mesmo assim, os
#   pares não ficam perfeitos: quem entrou na lista desmatava mais que qualquer
#   município de fora dela, e subia um pouco mais rápido. É o limite destes dados.
# - A turma de 2008, a maior e a mais estudada, fica de fora: o desmatamento
#   por município no painel do INPE começa em 2008, então não há "antes" para ela.
#   O efeito da lista medido em outros estudos vem principalmente dessa turma.
