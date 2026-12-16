// -----------------------------------------------------------------------------
// historia.js
// Gráficos da reportagem (página inicial). Os textos vêm do app.R; aqui só
// se desenham o mapa da capa, a curva que acompanha a rolagem, a fila dos
// municípios, os mapinhas dos perfis e o gráfico do impacto.
// -----------------------------------------------------------------------------

Painel.pronto.then(P => {
	const { D, PERFIL, ORDEM_PERFIS, dica } = P;

	// 1. Capa: total derrubado de 2008 a 2026 em cada município ----
	const corAcum = P.escalaDesmat("claro", 3000);
	P.mapa("#capa-mapa", { largura: 900, altura: 720, cor: m => corAcum(m.acum), borda: "#F3F5F1", espessura: 0.3 });
	document.getElementById("capa-legenda").innerHTML = P.legendaRampa("claro", "3.000 km² ou mais, de 2008 a 2026");

	// 2. Quando: a curva acende o período do texto que está no meio da tela ----
	const curva = P.curva("#quando-curva", { largura: 720, altura: 440, marcas: [2008, 2012, 2022, 2026] });
	const passos = document.querySelectorAll(".passo");
	const observador = new IntersectionObserver(entradas => entradas.forEach(e => {
		if (!e.isIntersecting) return;
		passos.forEach(p => p.classList.toggle("ativo", p === e.target));
		curva.faixa(+e.target.dataset.inicio, +e.target.dataset.fim);
	}), { rootMargin: "-45% 0px -45% 0px" });
	passos.forEach(p => observador.observe(p));

	// 3. Onde: os 772 municípios em fila, do que mais derrubou ao que menos ----
	(() => {
		const L = 1080, A = 150, ms = D.municipios, n10 = D.resumo.n_10pct;
		const x = d3.scaleBand().domain(d3.range(ms.length)).range([0, L]).paddingInner(0.15);
		const y = d3.scaleSqrt().domain([0, d3.max(ms, m => m.acum)]).range([A, 4]);
		const svg = d3.select("#onde-fila").append("svg").attr("viewBox", `0 0 ${L} ${A + 4}`)
			.attr("role", "img").attr("aria-label", `Os ${ms.length} municípios em ordem de área derrubada; os ${n10} primeiros em vermelho`);
		svg.selectAll("rect").data(ms).join("rect")
			.attr("x", (m, i) => x(i)).attr("width", x.bandwidth())
			.attr("y", m => y(m.acum)).attr("height", m => A - y(m.acum))
			.attr("fill", (m, i) => (i < n10 ? "#C2381F" : "#9AA79F"))
			.on("pointermove", (ev, m) => dica.mostra(P.htmlMunicipio(m), ev))
			.on("pointerleave", () => dica.esconde());
		d3.select("#onde-fila").append("div").attr("class", "nota")
			.html(`<span>← os ${n10} que mais derrubaram</span><span>os outros ${ms.length - n10} →</span>`);
	})();

	// 4. Quem: um mapinha para cada perfil ----
	ORDEM_PERFIS.forEach(p => {
		const alvo = document.querySelector(`.perfil-mapa[data-perfil="${p}"]`);
		P.mapa(alvo, {
			largura: 360, altura: 290, borda: "#F3F5F1", espessura: 0.2,
			cor: m => (m.perfil === p ? PERFIL.claro[p] : "#DDE2DA"),
			rotulo: `Municípios do perfil ${p}`
		});
	});

	// 5. A lista funciona? ----
	P.evento("#impacto-grafico", { largura: 780, altura: 320, fundo: "#F3F5F1" });
});
