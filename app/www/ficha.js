// -----------------------------------------------------------------------------
// ficha.js
// A gaveta com a ficha do município. O navegador avisa o Shiny qual município
// foi escolhido (input$municipio); o servidor escreve os textos e manda os
// números dos gráficos (mensagem "ficha"), que são desenhados aqui.
// -----------------------------------------------------------------------------

Painel.fichaAberta = null;

// 1. Abrir e fechar a gaveta ----
Painel.abreFicha = (cod, mudaEndereco = true) => {
	const gaveta = document.getElementById("ficha");
	Painel.fichaAberta = cod;
	gaveta.classList.add("aberta");
	gaveta.setAttribute("aria-hidden", "false");
	gaveta.classList.add("carregando");
	Shiny.setInputValue("municipio", cod, { priority: "event" });
	if (Painel.realcaSala) Painel.realcaSala(cod);
	if (Painel.miniMapa) Painel.miniMapa.realca(cod);
	// pushState muda o endereço sem disparar a navegação de novo
	if (mudaEndereco) history.pushState(null, "", `#municipio-${cod}`);
	gaveta.querySelector(".fechar").focus({ preventScroll: true });
};
Painel.fechaFicha = () => {
	const gaveta = document.getElementById("ficha");
	Painel.fichaAberta = null;
	gaveta.classList.remove("aberta");
	gaveta.setAttribute("aria-hidden", "true");
	if (Painel.realcaSala) Painel.realcaSala(null);
	if (location.hash.startsWith("#municipio-")) history.pushState(null, "", "#sala");
};
document.addEventListener("DOMContentLoaded", () => {
	document.querySelector("#ficha .fechar").addEventListener("click", Painel.fechaFicha);
	document.addEventListener("keydown", ev => { if (ev.key === "Escape" && Painel.fichaAberta) Painel.fechaFicha(); });
});
// sair da sala fecha a gaveta
document.addEventListener("painel:endereco", ev => { if (ev.detail.pagina !== "sala" && Painel.fichaAberta) Painel.fechaFicha(); });

// 2. Mapinha de onde fica o município (desenhado uma vez) ----
Painel.pronto.then(P => {
	Painel.miniMapa = P.mapa("#ficha-mapa", { largura: 220, altura: 180, cor: () => "#DDE2DA", borda: "#F3F5F1", espessura: 0.15, margem: 2, aoPassar: () => {}, rotulo: "Onde fica o município" });
	Painel.miniMapa.destaque.style("stroke", "#C2381F").style("stroke-width", 2.5).style("fill", "#C2381F");
	if (Painel.fichaAberta) Painel.miniMapa.realca(Painel.fichaAberta);
});

// 3. Gráficos da ficha ----
// eixo comum: anos embaixo, grade leve, números em português
function eixos(svg, x, y, { L, A, m, formatoY = Painel.f0, anosVisiveis }) {
	svg.append("g").selectAll("line").data(y.ticks(4)).join("line")
		.attr("x1", m.l).attr("x2", L - m.r).attr("y1", y).attr("y2", y).attr("stroke", "#CFD6CC");
	svg.append("g").selectAll("text").data(y.ticks(4)).join("text")
		.attr("x", m.l - 6).attr("y", y).attr("dy", "0.32em").attr("text-anchor", "end").attr("class", "eixo").text(formatoY);
	svg.append("g").selectAll("text").data(anosVisiveis).join("text")
		.attr("x", a => x(a)).attr("y", A - 6).attr("text-anchor", "middle").attr("class", "eixo").text(a => a);
}

// barras com o topo arredondado e a base reta
const barraArredondada = (bx, w, y0, y1) => {
	const r = Math.max(0, Math.min(3, (y0 - y1) / 2, w / 2));
	return `M${bx},${y0}V${y1 + r}Q${bx},${y1} ${bx + r},${y1}H${bx + w - r}Q${bx + w},${y1} ${bx + w},${y1 + r}V${y0}Z`;
};

function barras(alvo, anos, valores, { cor, unidade, linha = null, nomeLinha = "" }) {
	const { f1, dica } = Painel;
	const L = 420, A = 170, m = { t: 10, r: 6, b: 24, l: 38 };
	const caixa = d3.select(alvo).html("");
	const svg = caixa.append("svg").attr("viewBox", `0 0 ${L} ${A}`);
	const validos = valores.map(v => (v == null ? 0 : v));
	const x = d3.scaleBand().domain(anos).range([m.l, L - m.r]).paddingInner(0.25);
	const y = d3.scaleLinear().domain([0, (d3.max([...validos, ...(linha || [])]) || 1) * 1.08]).nice().range([A - m.b, m.t]);
	// valores pequenos (menos de 5) pedem uma casa decimal no eixo, senão os rótulos se repetem
	const formatoY = y.domain()[1] < 5 ? Painel.f1 : Painel.f0;
	eixos(svg, a => x(a) + x.bandwidth() / 2, y, { L, A, m, formatoY, anosVisiveis: anos.filter(a => a % 3 === 2) });
	svg.append("g").selectAll("path").data(anos.map((a, k) => ({ a, v: valores[k], ref: linha && linha[k] }))).join("path")
		.filter(d => d.v != null)
		.attr("d", d => barraArredondada(x(d.a), x.bandwidth(), y(0), y(d.v)))
		.attr("fill", cor)
		.on("pointermove", (ev, d) => dica.mostra(`<strong>${d.a}</strong><br>${f1(d.v)} ${unidade}${d.ref != null ? `<br>${nomeLinha}: ${f1(d.ref)} ${unidade}` : ""}`, ev))
		.on("pointerleave", () => dica.esconde());
	if (linha) {
		svg.append("path").datum(linha).attr("fill", "none").attr("stroke", "#1A2420").attr("stroke-width", 1.8).attr("stroke-dasharray", "4 3")
			.attr("pointer-events", "none")
			.attr("d", d3.line().defined(v => v != null).x((v, k) => x(anos[k]) + x.bandwidth() / 2).y(v => y(v)));
	}
}

function linhasUso(alvo, anos, series) {
	const { f0, dica } = Painel;
	const L = 420, A = 170, m = { t: 10, r: 84, b: 24, l: 38 };
	const caixa = d3.select(alvo).html("");
	const svg = caixa.append("svg").attr("viewBox", `0 0 ${L} ${A}`);
	const pares = series.map(s => ({ ...s, pts: anos.map((a, k) => ({ a, v: s.valores[k] })).filter(p => p.v != null) }));
	const x = d3.scaleLinear().domain(d3.extent(anos)).range([m.l, L - m.r]);
	const y = d3.scaleLinear().domain([0, 100]).range([A - m.b, m.t]);
	eixos(svg, x, y, { L, A, m, formatoY: v => `${v}%`, anosVisiveis: anos.filter(a => a % 3 === 2) });
	// rótulos no fim das linhas, afastados para não encavalar
	const fins = pares.filter(p => p.pts.length).map(p => ({ p, y: y(p.pts.at(-1).v) })).sort((a, b) => a.y - b.y);
	for (let k = 1; k < fins.length; k++) fins[k].y = Math.max(fins[k].y, fins[k - 1].y + 14);
	fins.forEach(({ p, y: yr }) => {
		svg.append("path").datum(p.pts).attr("fill", "none").attr("stroke", p.cor).attr("stroke-width", 2)
			.attr("d", d3.line().x(d => x(d.a)).y(d => y(d.v)));
		svg.append("text").attr("x", L - m.r + 6).attr("y", yr).attr("dy", "0.32em").attr("class", "rotulo")
			.attr("fill", "#1A2420").text(`${p.nome} ${f0(p.pts.at(-1).v)}%`);
	});
	svg.append("rect").attr("x", m.l).attr("width", L - m.l - m.r).attr("height", A).attr("fill", "transparent")
		.on("pointermove", ev => {
			const a = Math.round(x.invert(d3.pointer(ev)[0]));
			const linhas = pares.map(p => { const pt = p.pts.find(q => q.a === a); return pt ? `${p.nome}: ${f0(pt.v)}%` : null; }).filter(Boolean);
			if (linhas.length) dica.mostra(`<strong>${a}</strong><br>${linhas.join("<br>")}`, ev);
		})
		.on("pointerleave", () => dica.esconde());
}

// 4. Chegada dos números do servidor ----
Shiny.addCustomMessageHandler("ficha", f => {
	const cl = Painel.PERFIL.claro;
	barras("#ficha-desmat", f.anos, f.desmat, { cor: "#C2381F", unidade: "km²", linha: f.mediana_perfil, nomeLinha: "Mediana do perfil" });
	linhasUso("#ficha-uso", f.anos, [
		{ nome: "Nativa", valores: f.veg, cor: cl["Floresta conservada"] },
		{ nome: "Pasto", valores: f.past, cor: cl["Pecuária"] },
		{ nome: "Lavoura", valores: f.agri, cor: cl["Agricultura"] }
	]);
	barras("#ficha-saude", f.anos, f.internacoes, { cor: "#4E6E8E", unidade: "por mil habitantes" });
	document.getElementById("ficha").classList.remove("carregando");
});
