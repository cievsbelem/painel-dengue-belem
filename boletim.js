/* ==========================================================================
   Boletim Epidemiológico da Dengue — documento completo, gerado
   automaticamente a partir de dados_dengue_publico.json (dados agregados).
   Usado pela aba "Informe Semanal" (informe.js).
   ========================================================================== */
window.BoletimDengue = (function () {
  "use strict";
  const f0 = n => (n === null || n === undefined || isNaN(n)) ? "–" : Number(n).toLocaleString("pt-BR", { maximumFractionDigits: 0 });
  const f1 = n => (n === null || n === undefined || isNaN(n)) ? "–" : Number(n).toLocaleString("pt-BR", { minimumFractionDigits: 1, maximumFractionDigits: 1 });
  const f2 = n => (n === null || n === undefined || isNaN(n)) ? "–" : Number(n).toLocaleString("pt-BR", { minimumFractionDigits: 2, maximumFractionDigits: 2 });
  const p1 = (a, t) => t > 0 ? f1(a / t * 100) + "%" : "–";
  const esc = s => String(s ?? "").replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
  const soma = (serie, campo, ate, de = 1) => (serie || []).filter(s => s.semana >= de && s.semana <= ate).reduce((a, s) => a + (s[campo] || 0), 0);
  const MESES = ["janeiro", "fevereiro", "março", "abril", "maio", "junho", "julho", "agosto", "setembro", "outubro", "novembro", "dezembro"];

  const CSS = `
.bol-doc{width:794px;margin:0 auto;background:#fff;color:#13213B;font-family:'Inter','Segoe UI',Arial,sans-serif;font-size:13.5px;line-height:1.55;box-shadow:0 2px 14px rgba(10,35,81,.12)}
.bol-doc *{box-sizing:border-box}
.bol-cab{background:#0A2351;padding:20px 44px;display:flex;align-items:center;justify-content:space-between}
.bol-cab .bol-logo-cievs{height:68px}
.bol-cab .bol-logo-pmb{height:46px}
.bol-faixa{display:flex;height:6px}.bol-faixa span:nth-child(1){flex:6;background:#12855A}.bol-faixa span:nth-child(2){flex:3;background:#F07A2E}.bol-faixa span:nth-child(3){flex:1;background:#1F4FA3}
.bol-titulo{padding:22px 44px 4px}
.bol-titulo .bol-sobre{font-family:'Plus Jakarta Sans','Segoe UI',sans-serif;font-size:11.5px;font-weight:800;letter-spacing:2px;text-transform:uppercase;color:#12855A}
.bol-titulo h1{font-family:'Plus Jakarta Sans','Segoe UI',sans-serif;font-size:27px;line-height:1.15;margin:6px 0 4px;font-weight:800;color:#0A2351;letter-spacing:-.4px}
.bol-titulo .bol-ed{font-size:13px;color:#4A5872}
.bol-corpo{padding:6px 44px 30px}
.bol-doc h2{font-family:'Plus Jakarta Sans','Segoe UI',sans-serif;font-size:16px;color:#0A2351;border-bottom:1px solid #DCE3EC;padding-bottom:5px;margin:24px 0 10px;font-weight:800;display:flex;align-items:center;gap:8px}
.bol-doc h2 span{display:inline-flex;align-items:center;justify-content:center;min-width:24px;height:24px;border-radius:6px;background:#F07A2E;color:#fff;font-size:12.5px}
.bol-doc p{margin:0 0 9px;text-align:justify}
.bol-resumo{background:#EAF1FB;border-top:4px solid #12855A;padding:12px 18px;border-radius:0 0 10px 10px;margin:4px 0 6px}
.bol-resumo ul{margin:4px 0 0;padding-left:18px}
.bol-resumo li{margin-bottom:4px}
.bol-kpis{display:grid;grid-template-columns:repeat(4,1fr);gap:8px;margin:12px 0 4px}
.bol-kpi{border:1px solid #DCE3EC;border-radius:10px;padding:8px 12px;background:#F5F7FA}
.bol-kpi b{display:block;font-family:'Plus Jakarta Sans','Segoe UI',sans-serif;font-size:21px;color:#0A2351;line-height:1.15}
.bol-kpi span{font-size:10.5px;color:#4A5872;text-transform:uppercase;letter-spacing:.6px;font-weight:600}
.bol-tab{width:100%;border-collapse:collapse;margin:6px 0 4px;font-size:12.5px}
.bol-tab th{background:#0A2351;color:#fff;text-align:left;padding:5px 8px;font-weight:700}
.bol-tab td{padding:4px 8px;border-bottom:1px solid #E8EDF3}
.bol-tab tr:nth-child(even) td{background:#F5F7FA}
.bol-tab .n{text-align:right;white-space:nowrap}
.bol-leg{font-size:11.5px;color:#4A5872;margin:2px 0 10px}
.bol-2c{display:grid;grid-template-columns:1fr 1fr;gap:18px}
.bol-fig{border:1px solid #DCE3EC;border-radius:10px;padding:8px 8px 2px;margin:6px 0 4px}
.bol-rec li{margin-bottom:5px}
.bol-rod{background:#0A2351;color:#C9D4E5;padding:12px 44px;font-size:11px}
.bol-rod b{color:#fff}
@media print{.bol-doc{box-shadow:none;width:100%}.bol-doc h2{break-after:avoid}.bol-tab,.bol-fig,.bol-kpis,.bol-rod{break-inside:avoid}}`;

  function zonaCanal(c) {
    if (!c) return null;
    if (c.observado > c.limite_sup) return "epidemia";
    if (c.observado > c.media) return "alerta";
    if (c.observado > 0 && c.observado >= c.limite_inf) return "segurança";
    return "sucesso";
  }

  function svgSemanal(serie, canal, revIni, revFim) {
    const W = 700, H = 230, ml = 34, mr = 8, mt = 12, mb = 28;
    const sem = Math.max(52, ...serie.map(s => s.semana));
    const maxV = Math.max(1, ...serie.map(s => s.provaveis || 0), ...canal.map(c => c.limite_sup || 0)) * 1.08;
    const x = s => ml + (s - 0.5) / sem * (W - ml - mr);
    const y = v => mt + (1 - v / maxV) * (H - mt - mb);
    const bw = (W - ml - mr) / sem * 0.72;
    let g = "";
    const passo = maxV > 200 ? 50 : maxV > 80 ? 20 : maxV > 40 ? 10 : 5;
    for (let v = 0; v <= maxV; v += passo) g += `<line x1="${ml}" x2="${W - mr}" y1="${y(v)}" y2="${y(v)}" stroke="#EEF2F7"/><text x="${ml - 4}" y="${y(v) + 3}" font-size="9" text-anchor="end" fill="#64748B">${v}</text>`;
    if (revIni <= revFim) g += `<rect x="${x(revIni) - bw}" y="${mt}" width="${x(revFim) - x(revIni) + 2 * bw}" height="${H - mt - mb}" fill="#DCE3EC" opacity=".7"/>`;
    serie.forEach(s => { const v = s.provaveis || 0; g += `<rect x="${x(s.semana) - bw / 2}" y="${y(v)}" width="${bw}" height="${y(0) - y(v)}" fill="#1F4FA3"/>`; });
    const linha = (campo, cor, tr) => `<polyline fill="none" stroke="${cor}" stroke-width="1.8" ${tr} points="${canal.map(c => `${x(c.semana)},${y(c[campo] || 0)}`).join(" ")}"/>`;
    if (canal.length) g += linha("limite_sup", "#B91C1C", 'stroke-dasharray="5 3"') + linha("media", "#12855A", "");
    for (let s = 1; s <= sem; s += (s === 1 ? 4 : 5)) g += `<text x="${x(s)}" y="${H - mb + 13}" font-size="9" text-anchor="middle" fill="#64748B">${s}</text>`;
    g += `<text x="${(W + ml) / 2}" y="${H - 3}" font-size="9.5" text-anchor="middle" fill="#475569">Semana epidemiológica de início dos sintomas</text>`;
    return `<svg viewBox="0 0 ${W} ${H}" width="100%" xmlns="http://www.w3.org/2000/svg">${g}</svg>`;
  }

  function tabela(cab, linhas, numCols) {
    const th = cab.map((c, i) => `<th class="${numCols.includes(i) ? "n" : ""}">${esc(c)}</th>`).join("");
    const tr = linhas.map(l => `<tr>${l.map((c, i) => `<td class="${numCols.includes(i) ? "n" : ""}">${esc(c)}</td>`).join("")}</tr>`).join("");
    return `<table class="bol-tab"><thead><tr>${th}</tr></thead><tbody>${tr}</tbody></table>`;
  }

  function montar(D) {
    const m = D.meta, A = m.ano_vigente, ano = String(A), antS = String(A - 1);
    const se = m.max_semana_vigente;
    const [revIni, revFim] = m.semanas_em_revisao || [se + 1, se];
    const seF = Math.max(1, revIni - 1);
    const k = D.kpis[ano] || {}, kAnt = D.kpis[antS] || {};
    const serie = D.serie_semanal[ano] || [], serieAnt = D.serie_semanal[antS] || [];
    const canal = D.canal_endemico || [];
    const c = canal.find(x => x.semana === seF);
    const zona = zonaCanal(c);
    const acimas = canal.filter(x => x.semana <= seF && x.observado > x.limite_sup).map(x => x.semana);
    const acum = soma(serie, "provaveis", seF), acumAnt = soma(serieAnt, "provaveis", seF);
    const confAc = soma(serie, "confirmados", seF), confAnt = soma(serieAnt, "confirmados", seF);
    const notAc = soma(serie, "notificados", seF), notAnt = soma(serieAnt, "notificados", seF);
    const varAno = acumAnt > 0 ? (acum - acumAnt) / acumAnt * 100 : null;
    const ult4 = soma(serie, "provaveis", seF, seF - 3), ant4 = soma(serie, "provaveis", seF - 4, seF - 7);
    const var4 = ant4 > 0 ? (ult4 - ant4) / ant4 * 100 : null;
    const pico = serie.reduce((a, s) => (s.provaveis || 0) > (a.provaveis || 0) ? s : a, {});
    const mensal = D.mensal[ano] || [];
    const mesPico = mensal.reduce((a, s) => (s.provaveis || 0) > (a.provaveis || 0) ? s : a, {});

    const sexo = D.sexo[ano] || [], totSexo = sexo.reduce((a, s) => a + s.total, 0);
    const fem = (sexo.find(s => /fem/i.test(s.sexo)) || {}).total || 0;
    const pir = (D.piramide[ano] || []).map(p => ({ faixa: p.faixa, total: (p.Masculino || 0) + (p.Feminino || 0), m: p.Masculino || 0, f: p.Feminino || 0 }));
    const totPir = pir.reduce((a, p) => a + p.total, 0);
    const faixaTop = [...pir].sort((a, b) => b.total - a.total).slice(0, 2);
    const raca = D.raca_cor[ano] || [], totRaca = raca.reduce((a, s) => a + s.total, 0);
    const racaTop = [...raca].filter(r => !/ignor/i.test(r.raca)).sort((a, b) => b.total - a.total)[0];
    const distritos = [...(D.distritos[ano] || [])].sort((a, b) => (b.incidencia || 0) - (a.incidencia || 0));
    const bairrosTodos = D.bairros[ano] || [];
    const bairros = bairrosTodos.filter(b => (b.provaveis || 0) >= 10).sort((a, b) => (b.incidencia || 0) - (a.incidencia || 0)).slice(0, 10);
    const bairrosCasos = [...bairrosTodos].sort((a, b) => (b.provaveis || 0) - (a.provaveis || 0)).slice(0, 3);
    const bairrosCom = bairrosTodos.filter(b => (b.provaveis || 0) > 0).length;
    const classif = D.classificacao[ano] || [], totClass = classif.reduce((a, s) => a + s.total, 0);
    const crit = D.criterio[ano] || [], totCrit = crit.reduce((a, s) => a + s.total, 0);
    const lab = (crit.find(x => /labor/i.test(x.criterio)) || {}).total || 0;
    const soro = (D.sorotipo[ano] || []).filter(s => /^DENV/i.test(s.sorotipo)).sort((a, b) => b.total - a.total);
    const totSoro = soro.reduce((a, s) => a + s.total, 0);
    const evol = D.evolucao[ano] || [], totEvol = evol.reduce((a, s) => a + s.total, 0);
    const aberto = (evol.find(x => /aberto|ignor/i.test(x.evolucao)) || {}).total || 0;
    const q = D.qualidade || {};
    const unid = (D.unidades[ano] || []).slice(0, 5);
    const totUnid = (D.unidades[ano] || []).reduce((a, u) => a + u.total, 0);
    const naoMap = (D.bairros_nao_mapeados && D.bairros_nao_mapeados[ano]) || null;

    // ---- textos padronizados
    const tendTxt = var4 === null ? "" : var4 > 10 ? `aumento de ${f0(var4)}%` : var4 < -10 ? `redução de ${f0(-var4)}%` : "estabilidade";
    const zonaTxt = { epidemia: "zona de epidemia (acima do limite superior esperado)", alerta: "zona de alerta (acima da média, abaixo do limite superior)", "segurança": "zona de segurança (abaixo da média histórica)", sucesso: "zona de sucesso (abaixo do esperado)" }[zona] || "sem referência";
    const resumo = [
      `Até a SE ${se}/${A} foram notificados ${f0(k.notificados)} casos suspeitos de dengue em residentes de Belém, dos quais ${f0(k.provaveis)} são casos prováveis (incidência de ${f1(k.incidencia)} casos por 100 mil habitantes).`,
      varAno === null ? null : `No período comparável (SE 1 a ${seF}), os casos prováveis ${varAno >= 0 ? "aumentaram" : "diminuíram"} ${f0(Math.abs(varAno))}% em relação a ${A - 1} (${f0(acum)} contra ${f0(acumAnt)}).`,
      c ? `Na SE ${seF}, última semana consolidada, o município está na ${zonaTxt} do diagrama de controle.` : null,
      `Foram registrados ${f0(k.sinais_alarme)} casos com sinais de alarme, ${f0(k.grave)} de dengue grave e ${f0(k.obitos)} óbito(s) pelo agravo (letalidade de ${f2(k.letalidade)}%).`,
      totSoro > 0 ? `O sorotipo predominante é o ${soro[0].sorotipo} (${p1(soro[0].total, totSoro)} das amostras com sorotipo identificado).` : null
    ].filter(Boolean);

    const kpi = (v, r) => `<div class="bol-kpi"><b>${v}</b><span>${r}</span></div>`;
    const comp = tabela(["Indicador", `${A} (SE 1–${seF})`, `${A - 1} (SE 1–${seF})`, "Variação"], [
      ["Casos notificados", f0(notAc), f0(notAnt), notAnt ? (notAc >= notAnt ? "+" : "") + f1((notAc - notAnt) / notAnt * 100) + "%" : "–"],
      ["Casos prováveis", f0(acum), f0(acumAnt), acumAnt ? (acum >= acumAnt ? "+" : "") + f1(varAno) + "%" : "–"],
      ["Casos confirmados", f0(confAc), f0(confAnt), confAnt ? (confAc >= confAnt ? "+" : "") + f1((confAc - confAnt) / confAnt * 100) + "%" : "–"]
    ], [1, 2, 3]);

    const tabClass = tabela(["Classificação final", "Casos", "%"], classif.map(x => [x.classificacao, f0(x.total), p1(x.total, totClass)]), [1, 2]);
    const tabFaixa = tabela(["Faixa etária", "Masc.", "Fem.", "Total", "%"], pir.map(p => [p.faixa + (p.faixa === "<1" ? " ano" : " anos"), f0(p.m), f0(p.f), f0(p.total), p1(p.total, totPir)]), [1, 2, 3, 4]);
    const tabRaca = tabela(["Raça/cor", "Casos", "%"], raca.map(r => [r.raca, f0(r.total), p1(r.total, totRaca)]), [1, 2]);
    const tabDist = tabela(["Distrito", "População", "Prováveis", "Incidência*", "Óbitos"], distritos.map(d => [`${d.sigla} – ${d.nome}`, f0(d.populacao), f0(d.provaveis), f1(d.incidencia), f0(d.obitos)]), [1, 2, 3, 4]);
    const tabBairro = tabela(["Bairro", "Distrito", "Prováveis", "Incidência*"], bairros.map(b => [b.bairro, b.distrito, f0(b.provaveis), f1(b.incidencia)]), [2, 3]);
    const tabLab = tabela(["Critério de confirmação", "Casos", "%"], crit.map(x => [x.criterio, f0(x.total), p1(x.total, totCrit)]), [1, 2]);
    const tabSoro = tabela(["Sorotipo", "Amostras", "%"], soro.map(s => [s.sorotipo, f0(s.total), p1(s.total, totSoro)]), [1, 2]);
    const tabUnid = tabela(["Unidade notificadora", "Notificações", "%"], unid.map(u => [u.unidade, f0(u.total), p1(u.total, totUnid)]), [1, 2]);

    const rec = [];
    if (zona === "epidemia" || zona === "alerta" || (var4 !== null && var4 > 10))
      rec.push("Intensificar as ações de controle vetorial (eliminação de criadouros, bloqueio de transmissão) nos bairros com maior incidência, priorizando " + bairros.slice(0, 3).map(b => b.bairro).join(", ") + ".");
    else rec.push("Manter as ações de rotina de controle vetorial e a vigilância de casos, com atenção aos bairros de maior incidência (" + bairros.slice(0, 3).map(b => b.bairro).join(", ") + ").");
    rec.push("Reforçar junto à rede assistencial a classificação de risco e o manejo clínico conforme o protocolo do Ministério da Saúde, com atenção aos sinais de alarme.");
    if (lab / Math.max(1, totCrit) < 0.4) rec.push(`Ampliar a coleta de amostras para diagnóstico laboratorial e sorotipagem: apenas ${p1(lab, totCrit)} dos confirmados foram por critério laboratorial.`);
    if (k.obitos_investigacao > 0) rec.push(`Concluir a investigação dos ${f0(k.obitos_investigacao)} óbito(s) em investigação.`);
    rec.push("Manter a notificação oportuna de todos os casos suspeitos no SINAN e a comunicação de risco à população.");

    return `<div class="bol-doc">
  <div class="bol-cab">
    <img class="bol-logo-cievs" src="img/logo_cievs_belem_branca.png" alt="CIEVS Belém">
    <img class="bol-logo-pmb" src="img/logo_prefeitura_belem.png" alt="Prefeitura de Belém">
  </div>
  <div class="bol-faixa"><span></span><span></span><span></span></div>
  <div class="bol-titulo">
    <div class="bol-sobre">Boletim epidemiológico · Dengue</div>
    <h1>Situação epidemiológica da dengue em Belém</h1>
    <div class="bol-ed">Semana Epidemiológica ${se}/${A} · dados do SINAN extraídos em ${esc(m.data_extracao)} · Secretaria Municipal de Saúde (SESMA)</div>
  </div>
  <div class="bol-corpo">
    <h2><span>1.</span>Resumo</h2>
    <div class="bol-resumo"><ul data-editavel="resumo">${resumo.map(t => `<li>${esc(t)}</li>`).join("")}</ul></div>
    <div class="bol-kpis">
      ${kpi(f0(k.notificados), "Notificados")}${kpi(f0(k.provaveis), "Casos prováveis")}${kpi(f0(k.confirmados), "Confirmados")}${kpi(f1(k.incidencia), "Incidência /100 mil")}
      ${kpi(f0(k.sinais_alarme), "Sinais de alarme")}${kpi(f0(k.grave), "Dengue grave")}${kpi(f0(k.obitos), "Óbitos")}${kpi(f2(k.letalidade) + "%", "Letalidade")}
    </div>

    <h2><span>2.</span>Situação epidemiológica</h2>
    <p>Em ${A}, até a SE ${se}, o CIEVS Belém contabilizou ${f0(k.notificados)} notificações de dengue em residentes do município. Destas, ${f0(k.descartados)} (${p1(k.descartados, k.notificados)}) foram descartadas, resultando em ${f0(k.provaveis)} casos prováveis e incidência acumulada de ${f1(k.incidencia)} casos por 100 mil habitantes${kAnt.incidencia ? ` (no ano de ${A - 1} inteiro, a incidência foi de ${f1(kAnt.incidencia)})` : ""}. Foram confirmados ${f0(k.confirmados)} casos; ${f0(k.investigacao)} seguem em investigação e ${f0(k.inconclusivos)} foram encerrados como inconclusivos.</p>
    <p>${varAno === null ? "" : `Considerando apenas as semanas já consolidadas (SE 1 a ${seF}), houve ${f0(acum)} casos prováveis, ${varAno >= 0 ? "aumento" : "redução"} de ${f1(Math.abs(varAno))}% em relação ao mesmo período de ${A - 1}. `}${tendTxt ? `Nas últimas quatro semanas consolidadas (SE ${seF - 3} a ${seF}) foram ${f0(ult4)} casos prováveis, ${tendTxt} em relação às quatro semanas anteriores. ` : ""}O maior número de casos ocorreu na SE ${pico.semana || "–"} (${f0(pico.provaveis)} casos prováveis) e o mês de maior registro foi ${mesPico.mes ? MESES[mesPico.mes - 1] : "–"} (${f0(mesPico.provaveis)}).</p>
    ${comp}
    <div class="bol-leg">Tabela 1. Casos de dengue em residentes de Belém no período comparável, ${A} e ${A - 1}. Fonte: SINAN.</div>

    <h2><span>3.</span>Diagrama de controle (canal endêmico)</h2>
    <p>${c ? `Na SE ${seF} foram registrados ${f0(c.observado)} casos prováveis, para uma média histórica de ${f1(c.media)} e limite superior de ${f1(c.limite_sup)} casos, o que situa o município na ${zonaTxt}. ` : ""}${acimas.length ? `No ano, ${acimas.length} semana(s) ultrapassaram o limite superior do canal endêmico (SE ${acimas.slice(0, 12).join(", ")}${acimas.length > 12 ? "…" : ""}).` : "Nenhuma semana do ano ultrapassou o limite superior do canal endêmico."} As semanas ${revIni} a ${revFim} ainda estão sujeitas a revisão por atraso de notificação e não devem ser interpretadas como queda real.</p>
    <div class="bol-fig">${svgSemanal(serie, canal, revIni, revFim)}</div>
    <div class="bol-leg">Figura 1. Casos prováveis por semana de início dos sintomas (barras), média histórica (linha verde) e limite superior (linha vermelha tracejada), Belém, ${A}. Anos de referência: ${(m.canal_anos_base || []).join(", ")}. Faixa cinza: semanas em revisão.</div>

    <h2><span>4.</span>Classificação, gravidade e desfechos</h2>
    <p>Entre os ${f0(k.confirmados)} casos confirmados, ${f0(k.dengue)} foram classificados como dengue (${p1(k.dengue, k.confirmados)}), ${f0(k.sinais_alarme)} como dengue com sinais de alarme (${p1(k.sinais_alarme, k.confirmados)}) e ${f0(k.grave)} como dengue grave (${p1(k.grave, k.confirmados)}). Houve ${f0(k.hospitalizados)} hospitalizações registradas. Foram confirmados ${f0(k.obitos)} óbito(s) por dengue${k.obitos_investigacao ? ` e ${f0(k.obitos_investigacao)} permanecem em investigação` : ""}, com letalidade de ${f2(k.letalidade)}% entre os casos prováveis${k.letalidade_graves ? ` e de ${f1(k.letalidade_graves)}% entre os casos graves e com sinais de alarme` : ""}.</p>
    ${tabClass}
    <div class="bol-leg">Tabela 2. Classificação final das notificações, Belém, ${A}.</div>

    <h2><span>5.</span>Perfil dos casos</h2>
    <p>${totSexo ? `Dos casos prováveis, ${p1(fem, totSexo)} ocorreram no sexo feminino. ` : ""}${faixaTop.length ? `As faixas etárias mais acometidas foram ${faixaTop.map(f => `${f.faixa} anos (${p1(f.total, totPir)})`).join(" e ")}. ` : ""}${racaTop ? `Quanto à raça/cor, predominou a ${racaTop.raca.toLowerCase()} (${p1(racaTop.total, totRaca)})` : ""}${raca.find(r => /ignor/i.test(r.raca)) ? `; ${p1(raca.find(r => /ignor/i.test(r.raca)).total, totRaca)} das fichas estão com o campo ignorado.` : "."}</p>
    <div class="bol-2c"><div>${tabFaixa}<div class="bol-leg">Tabela 3. Casos prováveis por faixa etária e sexo.</div></div><div>${tabRaca}<div class="bol-leg">Tabela 4. Casos prováveis por raça/cor.</div></div></div>

    <h2><span>6.</span>Distribuição espacial</h2>
    <p>Foram registrados casos prováveis em ${bairrosCom} dos ${bairrosTodos.length} bairros do município. ${distritos[0] ? `O distrito com maior incidência foi ${distritos[0].sigla} – ${distritos[0].nome} (${f1(distritos[0].incidencia)} por 100 mil hab.). ` : ""}${bairrosCasos.length ? `Os bairros com mais casos foram ${bairrosCasos.map(b => `${b.bairro} (${f0(b.provaveis)})`).join(", ")}. ` : ""}${bairros[0] ? `Entre os bairros com 10 casos ou mais, as maiores incidências ocorreram em ${bairros.slice(0, 3).map(b => `${b.bairro} (${f1(b.incidencia)})`).join(", ")}.` : ""}${naoMap && naoMap.provaveis ? ` Outros ${f0(naoMap.provaveis)} casos prováveis não tiveram o bairro de residência identificado.` : ""}</p>
    ${tabDist}
    <div class="bol-leg">Tabela 5. Casos prováveis e incidência por distrito administrativo. *Por 100 mil habitantes (Censo 2022).</div>
    ${tabBairro}
    <div class="bol-leg">Tabela 6. Os 10 bairros com maior incidência entre os que têm 10 casos prováveis ou mais.</div>

    <h2><span>7.</span>Vigilância laboratorial</h2>
    <p>${totCrit ? `Do total de confirmados, ${p1(lab, totCrit)} foram encerrados por critério laboratorial e os demais por critério clínico-epidemiológico. ` : ""}${totSoro ? `Foram identificados sorotipos em ${f0(totSoro)} amostra(s): ${soro.map(s => `${s.sorotipo} (${f0(s.total)})`).join(", ")}.` : "Não houve identificação de sorotipo no período."}</p>
    <div class="bol-2c"><div>${tabLab}<div class="bol-leg">Tabela 7. Critério de confirmação.</div></div><div>${tabSoro}<div class="bol-leg">Tabela 8. Sorotipos identificados.</div></div></div>

    <h2><span>8.</span>Unidades notificadoras e qualidade dos dados</h2>
    <p>As cinco unidades que mais notificaram concentraram ${p1(unid.reduce((a, u) => a + u.total, 0), totUnid)} das notificações. ${q.encerramento_oportuno !== undefined ? `O encerramento oportuno (até 60 dias) foi de ${f1(q.encerramento_oportuno)}%` : ""}${q.bairro_nao_mapeado !== undefined ? `, ${f1(q.bairro_nao_mapeado)}% dos casos prováveis não tiveram bairro identificado` : ""}${totEvol ? ` e ${p1(aberto, totEvol)} das notificações (incluindo as descartadas) estão com evolução ignorada ou em aberto` : ""}.</p>
    ${tabUnid}
    <div class="bol-leg">Tabela 9. Unidades com maior número de notificações, ${A}.</div>

    <h2><span>9.</span>Recomendações</h2>
    <ul class="bol-rec" data-editavel="recomendacoes">${rec.map(t => `<li>${esc(t)}</li>`).join("")}</ul>

    <h2><span>10.</span>Notas metodológicas</h2>
    <p>Dados preliminares do SINAN, sujeitos a revisão. Consideram-se apenas residentes em Belém, por semana epidemiológica de início dos sintomas. Casos prováveis correspondem às notificações exceto as descartadas (padrão do Ministério da Saúde). Incidência calculada com a população de ${f0(m.populacao_referencia)} habitantes (${esc(/provis/i.test(m.fonte_populacao || "") ? "Censo IBGE 2022, valor provisório até a estimativa oficial do ano" : (m.fonte_populacao || "IBGE"))}). O canal endêmico usa média ± ${f2(m.canal_multiplicador_dp)} desvios-padrão dos anos de referência.</p>
  </div>
  <div class="bol-rod"><b>CIEVS Belém</b> · Secretaria Municipal de Saúde (SESMA) · Boletim gerado automaticamente em ${esc(m.data_atualizacao)} a partir do Painel Epidemiológico da Dengue · https://cievsbelem.github.io/painel-dengue-belem/</div>
</div>`;
  }

  return { CSS, montar };
})();
