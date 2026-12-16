// -----------------------------------------------------------------------------
// sala.js
// A sala de monitoramento: mapa escuro ano a ano, linha do tempo que toca
// sozinha, filtro por perfil, os 10 que mais derrubaram no ano e a busca.
// Clicar num município abre a ficha dele (ficha.js + servidor do Shiny).
// -----------------------------------------------------------------------------

Painel.pronto.then(P => {
	const { D, ANOS, f0, f1, PERFIL, ORDEM_PERFIS, dica } = P;
	const cor = P.escalaDesmat("escuro", 300);
	let ano = 2022, filtro = null, relogio = null;
	const i = () => ANOS.indexOf(ano);

	// 1. Mapa ----
	const mapa = P.mapa("#sala-mapa", {
		largura: 960, altura: 760, borda: "#12211B", espessura: 0.35,
		cor: m => cor(m.serie[i()]),
		aoPassar: (m, ev) => dica.mostra(`<strong>${m.municipio} (${m.uf})</strong><br>${f1(m.serie[i()])} km² derrubados em ${ano}<br>Perfil: ${m.perfil}<br><em>Clique para abrir a ficha</em>`, ev),
		aoClicar: m => Painel.abreFicha(m.cod_ibge)
	});
	mapa.destaque.style("stroke", "#fff");
	document.getElementById("sala-legenda").innerHTML = P.legendaRampa("escuro", "300 km² ou mais no ano");

	// 2. Filtro por perfil ----
	const filtros = document.getElementById("sala-filtros");
	[null, ...ORDEM_PERFIS].forEach(p => {
		const b = document.createElement("button");
		b.type = "button";
		b.innerHTML = p ? `<span class="chip" style="--c:${PERFIL.escuro[p]}">${p}</span>` : "Todos";
		b.setAttribute("aria-pressed", p === filtro);
		b.onclick = () => {
			filtro = p;
			filtros.querySelectorAll("button").forEach(x => x.setAttribute("aria-pressed", x === b));
			desenha();
		};
		filtros.appendChild(b);
	});

	// 3. Linha do tempo: as próprias barras do total de cada ano ----
	const maxTotal = d3.max(D.totais, t => t.desmat);
	const barras = document.getElementById("sala-barras");
	D.totais.forEach(t => {
		const b = document.createElement("button");
		b.type = "button";
		b.setAttribute("aria-label", `${t.ano}: ${f0(t.desmat)} km²`);
		b.innerHTML = `<span class="coluna" style="height:${(62 * t.desmat) / maxTotal}px"></span><span class="ano">${String(t.ano).slice(2)}</span>`;
		b.onclick = () => { para(); ano = t.ano; desenha(); };
		b.onpointermove = ev => dica.mostra(`<strong>${t.ano}</strong><br>${f0(t.desmat)} km² derrubados`, ev);
		b.onpointerleave = () => dica.esconde();
		barras.appendChild(b);
	});

	// 4. Redesenha tudo para o ano e o perfil escolhidos ----
	function desenha() {
		mapa.pinta(m => cor(m.serie[i()]));
		mapa.opacidade(m => (!filtro || m.perfil === filtro ? 1 : 0.18));
		const t = D.totais[i()], anterior = D.totais[i() - 1];
		document.getElementById("sala-ano").textContent = ano;
		const soma = filtro ? d3.sum(D.municipios.filter(m => m.perfil === filtro), m => m.serie[i()]) : t.desmat;
		document.getElementById("sala-total").innerHTML =
			`${f0(soma)} km²<small>derrubados ${filtro ? "nos municípios de perfil " + filtro.toLowerCase() : "na Amazônia Legal"}</small>`;
		const v = anterior ? (100 * (t.desmat - anterior.desmat)) / anterior.desmat : null;
		document.getElementById("sala-variacao").innerHTML = v == null ? "primeiro ano da série" :
			`<span class="${v > 0 ? "sobe" : "desce"}">${v > 0 ? "▲" : "▼"} ${f0(Math.abs(v))}%</span> em relação a ${ano - 1} (Amazônia Legal)`;
		barras.querySelectorAll("button").forEach((b, k) => b.setAttribute("aria-pressed", k === i()));
		const lista = D.municipios.filter(m => !filtro || m.perfil === filtro)
			.sort((a, b) => b.serie[i()] - a.serie[i()]).slice(0, 10);
		const maior = lista[0].serie[i()] || 1;
		document.getElementById("sala-titulo-top").textContent = `Os 10 que mais derrubaram em ${ano}`;
		document.getElementById("sala-top").innerHTML = lista.map(m =>
			`<li><button type="button" data-cod="${m.cod_ibge}"><span class="nome">${m.municipio} (${m.uf})</span><span class="v">${f1(m.serie[i()])} km²</span><span class="b" style="width:${(100 * m.serie[i()]) / maior}%"></span></button></li>`).join("");
		document.querySelectorAll("#sala-top button").forEach(b => {
			b.onmouseenter = () => mapa.realca(+b.dataset.cod);
			b.onmouseleave = () => mapa.realca(Painel.fichaAberta);
			b.onclick = () => Painel.abreFicha(+b.dataset.cod);
		});
	}

	// 5. Tocar a linha do tempo ----
	const tocar = document.getElementById("sala-tocar");
	function para() { clearInterval(relogio); relogio = null; tocar.textContent = "▶"; tocar.setAttribute("aria-label", "Tocar a linha do tempo"); }
	tocar.onclick = () => {
		if (relogio) return para();
		if (ano === ANOS.at(-1)) ano = ANOS[0];
		tocar.textContent = "❚❚";
		tocar.setAttribute("aria-label", "Pausar a linha do tempo");
		desenha();
		relogio = setInterval(() => { if (ano === ANOS.at(-1)) return para(); ano++; desenha(); }, 900);
	};

	// 6. Busca por nome ----
	document.getElementById("sala-nomes").innerHTML = D.municipios.map(m => `<option value="${m.municipio} (${m.uf})">`).join("");
	document.getElementById("sala-busca").addEventListener("change", ev => {
		const m = D.municipios.find(x => `${x.municipio} (${x.uf})` === ev.target.value);
		if (m) { Painel.abreFicha(m.cod_ibge); ev.target.value = ""; }
	});

	// 7. O endereço pode pedir um ano (#sala-2022) ou um município (#municipio-...) ----
	const segueEndereco = alvo => {
		if (alvo.ano && ANOS.includes(alvo.ano)) { para(); ano = alvo.ano; desenha(); }
		if (alvo.municipio) Painel.abreFicha(alvo.municipio, false);
	};
	document.addEventListener("painel:endereco", ev => segueEndereco(ev.detail));
	Painel.realcaSala = cod => mapa.realca(cod);

	desenha();
	// se o endereço chegou antes dos dados, aplica agora
	if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected()) segueEndereco(Painel.leEndereco());
});
