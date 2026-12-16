// -----------------------------------------------------------------------------
// graficos.js
// Peças comuns do painel, desenhadas no navegador com a biblioteca d3:
// carregamento dos dados, formatos em português, cores, dica (tooltip),
// mapa dos municípios, curva anual e gráfico do impacto da lista.
// As páginas (historia.js, sala.js, ficha.js) usam estas peças.
// -----------------------------------------------------------------------------

const Painel = {};

// 0. Dados ----
// www/dados.json (gerado pelo R/05_dados_painel.R) e os limites dos municípios
Painel.pronto = Promise.all([
	fetch("dados.json").then(r => r.json()),
	fetch("municipios.geojson").then(r => r.json())
]).then(([dados, geo]) => {
	Painel.D = dados;
	Painel.GEO = geo;
	Painel.ANOS = dados.anos;
	Painel.porCod = new Map(dados.municipios.map(m => [m.cod_ibge, m]));
	return Painel;
});

// 1. Formatos em português ----
const loc = d3.formatLocale({ decimal: ",", thousands: ".", grouping: [3], currency: ["R$ ", ""] });
Painel.f0 = loc.format(",.0f");
Painel.f1 = loc.format(",.1f");
Painel.sinal = v => (v > 0 ? "+" : v < 0 ? "−" : "") + Painel.f0(Math.abs(v));

// 2. Cores ----
// perfis: verde, laranja e roxo, testados para daltonismo; sempre com rótulo
Painel.PERFIL = {
	claro: { "Floresta conservada": "#0F7A4C", "Pecuária": "#C27A26", "Agricultura": "#6A55A8" },
	escuro: { "Floresta conservada": "#38A06A", "Pecuária": "#CC7F33", "Agricultura": "#8F7CD4" }
};
Painel.ORDEM_PERFIS = ["Floresta conservada", "Pecuária", "Agricultura"];

// desmatamento: um só tom, do neutro (nada derrubado) ao vermelho de queimada.
// No fundo escuro, quanto mais derrubado, mais claro (acende).
Painel.RAMPA = {
	claro: { zero: "#E3E7E0", cores: ["#F2D9CC", "#E7A487", "#D2603F", "#A3301B", "#5C1206"] },
	escuro: { zero: "#22362D", cores: ["#4A2A22", "#8A3520", "#CC4B26", "#F07A4A", "#FFC4A3"] }
};
// escala de raiz quadrada: poucos municípios derrubam muito, e a raiz evita
// que todo o resto fique com a mesma cor
Painel.escalaDesmat = (tema, max) => {
	const r = Painel.RAMPA[tema];
	const interp = d3.interpolateRgbBasis(r.cores);
	const s = d3.scaleSqrt().domain([0, max]).clamp(true);
	return v => (v == null || v <= 0.05 ? r.zero : interp(s(v)));
};
Painel.legendaRampa = (tema, texto) =>
	`<span>0</span><span class="barra" style="background:linear-gradient(90deg,${Painel.RAMPA[tema].cores.join(",")})"></span><span>${texto}</span>`;

// 3. Dica que segue o ponteiro ----
Painel.dica = (() => {
	const el = document.createElement("div");
	el.className = "dica";
	el.setAttribute("role", "tooltip");
	document.addEventListener("DOMContentLoaded", () => document.body.appendChild(el));
	return {
		mostra(html, ev) {
			el.innerHTML = html;
			el.style.opacity = 1;
			const x = Math.min(ev.clientX + 14, window.innerWidth - el.offsetWidth - 8);
			const y = Math.min(ev.clientY + 14, window.innerHeight - el.offsetHeight - 8);
			el.style.transform = `translate(${x}px, ${y}px)`;
		},
		esconde() { el.style.opacity = 0; }
	};
})();

Painel.htmlMunicipio = m =>
	`<strong>${m.municipio} (${m.uf})</strong><br>${Painel.f0(m.acum)} km² derrubados de 2008 a 2026<br>Perfil: ${m.perfil}`;

// 4. Mapa dos municípios ----
// cor: função que recebe o município e devolve a cor
Painel.mapa = (alvo, { largura = 800, altura = 600, cor, borda = "#fff", espessura = 0.25, aoPassar, aoClicar, margem = 8, rotulo = "Mapa dos municípios da Amazônia Legal" }) => {
	const { GEO, porCod, dica } = Painel;
	const svg = d3.select(alvo).append("svg")
		.attr("viewBox", `0 0 ${largura} ${altura}`)
		.attr("class", "mapa")
		.attr("role", "img")
		.attr("aria-label", rotulo);
	const proj = d3.geoMercator().fitExtent([[margem, margem], [largura - margem, altura - margem]], GEO);
	const caminho = d3.geoPath(proj);
	const g = svg.append("g");
	const formas = g.selectAll("path").data(GEO.features).join("path")
		.attr("d", caminho)
		.attr("fill", f => cor(porCod.get(f.properties.cod_ibge)))
		.attr("stroke", borda)
		.attr("stroke-width", espessura)
		.style("cursor", aoClicar ? "pointer" : null)
		.on("pointermove", (ev, f) => {
			const m = porCod.get(f.properties.cod_ibge);
			if (aoPassar) aoPassar(m, ev); else dica.mostra(Painel.htmlMunicipio(m), ev);
		})
		.on("pointerleave", () => dica.esconde())
		.on("click", (ev, f) => aoClicar && aoClicar(porCod.get(f.properties.cod_ibge)));
	const destaque = g.append("path").attr("class", "destaque").attr("fill", "none").attr("pointer-events", "none");
	return {
		svg, proj, caminho, destaque,
		pinta(novaCor) { formas.attr("fill", f => novaCor(porCod.get(f.properties.cod_ibge))); },
		opacidade(fn) { formas.attr("opacity", f => fn(porCod.get(f.properties.cod_ibge))); },
		realca(cod) {
			const f = cod && GEO.features.find(x => x.properties.cod_ibge === cod);
			destaque.attr("d", f ? caminho(f) : null);
		}
	};
};

// 5. Curva anual do desmatamento na Amazônia Legal ----
Painel.curva = (alvo, { largura = 900, altura = 320, tinta = "#1A2420", grade = "#CFD6CC", cor = "#C2381F", marcas = [] }) => {
	const { D, ANOS, f0, dica } = Painel;
	const valor = a => D.totais.find(t => t.ano === a).desmat;
	const m = { t: 28, r: 16, b: 28, l: 48 };
	const svg = d3.select(alvo).append("svg").attr("viewBox", `0 0 ${largura} ${altura}`).attr("class", "curva")
		.attr("role", "img").attr("aria-label", "Desmatamento anual na Amazônia Legal, de 2008 a 2026");
	const x = d3.scaleLinear().domain(d3.extent(ANOS)).range([m.l, largura - m.r]);
	const y = d3.scaleLinear().domain([0, 14000]).range([altura - m.b, m.t]);
	svg.append("g").selectAll("line").data(y.ticks(4)).join("line")
		.attr("x1", m.l).attr("x2", largura - m.r).attr("y1", y).attr("y2", y).attr("stroke", grade);
	svg.append("g").selectAll("text").data(y.ticks(4)).join("text")
		.attr("x", m.l - 8).attr("y", y).attr("dy", "0.32em").attr("text-anchor", "end").attr("class", "eixo").text(f0);
	svg.append("g").selectAll("text").data(ANOS.filter(a => a % 2 === 0)).join("text")
		.attr("x", x).attr("y", altura - 6).attr("text-anchor", "middle").attr("class", "eixo").text(d => d);
	const faixas = svg.append("g").attr("class", "faixas");
	const area = d3.area().x(d => x(d.ano)).y0(y(0)).y1(d => y(d.desmat)).curve(d3.curveMonotoneX);
	const linha = d3.line().x(d => x(d.ano)).y(d => y(d.desmat)).curve(d3.curveMonotoneX);
	svg.append("path").datum(D.totais).attr("d", area).attr("fill", cor).attr("opacity", 0.14);
	svg.append("path").datum(D.totais).attr("d", linha).attr("fill", "none").attr("stroke", cor).attr("stroke-width", 2.5);
	// só os anos que contam a história levam rótulo
	const pontos = svg.append("g").selectAll("g").data(marcas).join("g");
	pontos.append("circle").attr("cx", x).attr("cy", a => y(valor(a))).attr("r", 4.5)
		.attr("fill", cor).attr("stroke", "#fff").attr("stroke-width", 2);
	// nos vales (como 2012 e o último ano), o rótulo vai embaixo, longe da linha
	const vale = a => [a - 1, a + 1].every(b => !ANOS.includes(b) || valor(b) >= valor(a));
	pontos.append("text").attr("x", x).attr("y", a => y(valor(a)) + (vale(a) ? 26 : -12))
		.attr("text-anchor", a => (a === ANOS[0] ? "start" : a === ANOS.at(-1) ? "end" : "middle"))
		.attr("class", "rotulo").attr("fill", tinta).text(a => `${f0(valor(a))} km²`);
	// régua e dica ao passar o ponteiro
	const regua = svg.append("line").attr("y1", m.t).attr("y2", altura - m.b).attr("stroke", tinta).attr("opacity", 0);
	svg.append("rect").attr("x", m.l).attr("y", 0).attr("width", largura - m.l - m.r).attr("height", altura).attr("fill", "transparent")
		.on("pointermove", ev => {
			const ano = Math.round(x.invert(d3.pointer(ev)[0]));
			regua.attr("x1", x(ano)).attr("x2", x(ano)).attr("opacity", 0.35);
			dica.mostra(`<strong>${ano}</strong><br>${f0(valor(ano))} km² derrubados`, ev);
		})
		.on("pointerleave", () => { regua.attr("opacity", 0); dica.esconde(); });
	return {
		// acende o período que o texto ao lado está contando
		faixa(a0, a1) {
			faixas.selectAll("*").remove();
			if (a0 == null) return;
			faixas.append("rect").attr("x", x(a0) - 6).attr("width", x(a1) - x(a0) + 12)
				.attr("y", m.t - 20).attr("height", altura - m.b - m.t + 20).attr("class", "faixa");
		}
	};
};

// 6. Impacto da lista: variação ano a ano, antes e depois da entrada ----
// O modelo estima em log; aqui vira porcentagem: 100 × (e^estimativa − 1).
Painel.serieEvento = () => {
	const ordenado = [...Painel.D.impacto].sort((a, b) => a.anos_desde_entrada - b.anos_desde_entrada);
	const grupos = d3.group(ordenado, d => (d.abordagem.startsWith("A") ? "ingenua" : "pareada"));
	const pct = v => 100 * (Math.exp(v) - 1);
	const conv = d => ({ t: d.anos_desde_entrada, v: pct(d.estimativa), lo: pct(d.estimativa - 1.96 * d.erro), hi: pct(d.estimativa + 1.96 * d.erro) });
	return { ingenua: grupos.get("ingenua").map(conv), pareada: grupos.get("pareada").map(conv) };
};
Painel.evento = (alvo, { largura = 760, altura = 300, tinta = "#1A2420", grade = "#CFD6CC", fundo = "#fff", cores = { ingenua: "#8C9A92", pareada: "#C2381F" } }) => {
	const { sinal, dica } = Painel;
	const s = Painel.serieEvento();
	const m = { t: 20, r: 78, b: 36, l: 52 };
	const svg = d3.select(alvo).append("svg").attr("viewBox", `0 0 ${largura} ${altura}`).attr("class", "evento")
		.attr("role", "img").attr("aria-label", "Desmatamento antes e depois da entrada na lista, nas comparações ingênua e pareada");
	const x = d3.scaleLinear().domain([-5.5, 4.5]).range([m.l, largura - m.r]);
	const y = d3.scaleLinear().domain([-100, 100]).range([altura - m.b, m.t]);
	svg.append("g").selectAll("line").data([-100, -50, 0, 50, 100]).join("line")
		.attr("x1", m.l).attr("x2", largura - m.r).attr("y1", y).attr("y2", y)
		.attr("stroke", d => (d === 0 ? tinta : grade)).attr("stroke-width", d => (d === 0 ? 1.2 : 1));
	svg.append("g").selectAll("text").data([-100, -50, 0, 50, 100]).join("text")
		.attr("x", m.l - 8).attr("y", y).attr("dy", "0.32em").attr("text-anchor", "end").attr("class", "eixo")
		.text(d => (d === 0 ? "0" : sinal(d) + "%"));
	svg.append("line").attr("x1", x(-0.5)).attr("x2", x(-0.5)).attr("y1", m.t).attr("y2", altura - m.b)
		.attr("stroke", tinta).attr("stroke-dasharray", "3 4").attr("opacity", 0.5);
	svg.append("text").attr("x", x(-0.4)).attr("y", m.t + 10).attr("class", "rotulo").attr("fill", tinta).text("entra na lista");
	svg.append("g").selectAll("text").data(d3.range(-5, 5)).join("text")
		.attr("x", x).attr("y", altura - m.b + 18).attr("text-anchor", "middle").attr("class", "eixo")
		.text(d => (d === 0 ? "0" : sinal(d)));
	const desloc = { ingenua: -0.12, pareada: 0.12 };
	const nomes = { ingenua: "ingênua", pareada: "pareada" };
	for (const k of ["ingenua", "pareada"]) {
		const g = svg.append("g");
		const dados = s[k];
		const px = d => x(d.t + desloc[k]);
		g.selectAll("line").data(dados).join("line")
			.attr("x1", px).attr("x2", px)
			.attr("y1", d => y(Math.max(d.lo, -100))).attr("y2", d => y(Math.min(d.hi, 100)))
			.attr("stroke", cores[k]).attr("stroke-width", 2).attr("opacity", 0.55);
		g.append("path").datum(dados).attr("fill", "none").attr("stroke", cores[k]).attr("stroke-width", 2)
			.attr("d", d3.line().x(px).y(d => y(d.v)));
		g.selectAll("circle").data(dados).join("circle")
			.attr("cx", px).attr("cy", d => y(d.v)).attr("r", 4.5)
			.attr("fill", cores[k]).attr("stroke", fundo).attr("stroke-width", 1.5)
			.on("pointermove", (ev, d) => dica.mostra(
				`<strong>${d.t === 0 ? "Ano de entrada" : d.t > 0 ? `${d.t} ano(s) depois` : `${-d.t} ano(s) antes`}</strong><br>` +
				`Comparação ${nomes[k]}: ${sinal(d.v)}%<br>IC 95%: ${sinal(d.lo)}% a ${sinal(d.hi)}%`, ev))
			.on("pointerleave", () => dica.esconde());
		const ult = dados.at(-1);
		g.append("text").attr("x", x(4.5) + 6).attr("y", y(ult.v)).attr("dy", "0.32em")
			.attr("class", "rotulo").attr("fill", tinta).text(nomes[k]);
	}
	svg.append("text").attr("x", x(4)).attr("y", altura - 4).attr("text-anchor", "end").attr("class", "eixo")
		.text("anos desde a entrada (contra o ano anterior)");
};

// 7. Navegação ----
// O endereço guarda a página: #historia, #sala, #sala-2022 (ano escolhido),
// #municipio-1500602 (sala com a ficha aberta) e #sobre. Quem troca a página
// é o servidor do Shiny (nav_select); o navegador só avisa qual é.
Painel.leEndereco = () => {
	const h = location.hash.replace("#", "");
	if (h.startsWith("municipio-")) return { pagina: "sala", municipio: +h.split("-")[1] };
	if (h.startsWith("sala-")) return { pagina: "sala", ano: +h.split("-")[1] };
	if (["sala", "sobre"].includes(h)) return { pagina: h };
	return { pagina: "historia" };
};
Painel.rolagemHistoria = 0;
Painel.avisaShiny = () => {
	const alvo = Painel.leEndereco();
	// ao sair da reportagem, guarda onde o leitor estava, para voltar ao mesmo ponto
	const atual = document.querySelector("#pagina > .tab-pane.active, .tab-content > .tab-pane.active");
	if (atual && atual.dataset.value === "historia" && alvo.pagina !== "historia") Painel.rolagemHistoria = window.scrollY;
	Shiny.setInputValue("pagina_pedida", alvo.pagina, { priority: "event" });
	document.dispatchEvent(new CustomEvent("painel:endereco", { detail: alvo }));
};
$(document).on("shiny:connected", () => {
	Painel.avisaShiny();
	window.addEventListener("hashchange", Painel.avisaShiny);
});
// a página nova começa do topo; a reportagem volta ao ponto em que o leitor estava
Shiny.addCustomMessageHandler("pagina_mostrada", pagina => {
	// espera a troca de página aparecer na tela antes de rolar
	setTimeout(() => window.scrollTo(0, pagina === "historia" ? Painel.rolagemHistoria : 0), 60);
});
