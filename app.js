/**
 * PAINEL EPIDEMIOLÓGICO DA DENGUE — BELÉM / SESMA / CIEVS
 * Portal web (GitHub Pages) com Plotly.js e Leaflet.
 * Lê 'dados_dengue_publico.json' (formato v2, gerado por atualizar_painel.R).
 * Reproduz as abas do painel Shiny com dados agregados (sem microdados).
 * Indicadores: residentes em Belém, por ano/semana de início dos sintomas.
 */

let DADOS = null;
let GEO_BAIRROS = null;
let GEO_DISTRITOS = null;
let MAPA = null;
let CAMADA = null;
let LEGENDA = null;
let ANOS = [];          // anos selecionados (strings)
let MODO = "individual";

const PLOTLY_CONFIG = {
  responsive: true, displayModeBar: true, displaylogo: false,
  modeBarButtonsToRemove: ['lasso2d', 'select2d'],
  toImageButtonOptions: { format: 'png', filename: 'dengue_belem', height: 600, width: 1000, scale: 2 }
};
const FONT_FAMILY = "Inter, 'Segoe UI', sans-serif";
// Paleta do design system CIEVS Belém
const PALETA = ['#1F4FA3', '#F07A2E', '#12855A', '#B91C1C', '#A9C1E8', '#F2B705', '#0A2351', '#4FD08F', '#C2410C', '#97A3B6'];
const PALETA_ANOS = ['#1F4FA3', '#B91C1C', '#F07A2E', '#12855A', '#0A2351', '#F2B705', '#4FD08F', '#A9C1E8', '#4A5872', '#C2410C', '#5F7DB5', '#8A6D1F', '#97A3B6'];
const MESES = ['Jan', 'Fev', 'Mar', 'Abr', 'Mai', 'Jun', 'Jul', 'Ago', 'Set', 'Out', 'Nov', 'Dez'];

document.addEventListener("DOMContentLoaded", async () => {
  try {
    const res = await fetch(`dados_dengue_publico.json?t=${Date.now()}`);
    if (!res.ok) throw new Error("HTTP " + res.status);
    DADOS = await res.json();
    if (DADOS.versao_formato !== 2) throw new Error("Formato de dados antigo. Rode atualizar_painel.R.");
    const [gb, gd] = await Promise.allSettled([fetch('bairros_belem.geojson?v=4'), fetch('distritos_belem.geojson?v=1')]);
    if (gb.status === 'fulfilled' && gb.value.ok) GEO_BAIRROS = await gb.value.json();
    if (gd.status === 'fulfilled' && gd.value.ok) GEO_DISTRITOS = await gd.value.json();
    inicializar();
  } catch (err) {
    console.error(err);
    const box = document.getElementById("loading-spinner");
    box.innerHTML = "";
    const div = document.createElement("div");
    div.className = "alert alert-danger mx-auto";
    div.style.maxWidth = "650px";
    div.innerHTML = '<h5 class="fw-bold">Erro ao carregar os dados epidemiológicos</h5><p class="mb-0"></p>';
    div.querySelector("p").textContent = "Não foi possível ler 'dados_dengue_publico.json' (" + err.message + ").";
    box.appendChild(div);
  }
});

// ---------------------------------------------------------------------------
// Utilitários
// ---------------------------------------------------------------------------
const fmt = (n, dec = 0) => (n === null || n === undefined || isNaN(n)) ? "–"
  : Number(n).toLocaleString("pt-BR", { minimumFractionDigits: dec, maximumFractionDigits: dec });
const setTxt = (id, txt) => { const el = document.getElementById(id); if (el) el.textContent = txt; };
const ehAnoVigente = (ano) => Number(ano) === Number(DADOS.meta.ano_vigente);
const normalizar = (s) => (s || "").normalize("NFD").replace(/[\u0300-\u036f]/g, "").toUpperCase().trim();
const anosOrdenados = () => [...ANOS].sort((a, b) => a - b);
const rotuloAnos = () => ANOS.length === 1 ? `Ano de Análise: ${ANOS[0]}`
  : `Anos Acumulados (${ANOS.length}): ${anosOrdenados().join(", ")}`;
const numInput = (id, padrao) => { const v = parseInt(document.getElementById(id)?.value, 10); return isNaN(v) ? padrao : v; };

function celula(tr, texto, classe) {
  const td = document.createElement("td");
  if (classe) td.className = classe;
  td.textContent = texto;
  tr.appendChild(td);
  return td;
}

function layoutBase(extra) {
  return Object.assign({
    font: { family: FONT_FAMILY },
    margin: { l: 50, r: 20, t: 30, b: 60 },
    legend: { orientation: 'h', x: 0, y: 1.14 },
    paper_bgcolor: 'transparent', plot_bgcolor: 'transparent'
  }, extra);
}

function semDados(id, msg) {
  Plotly.react(id, [], layoutBase({
    xaxis: { visible: false }, yaxis: { visible: false },
    annotations: [{ text: msg || "Sem dados no período.", showarrow: false, font: { size: 14, color: '#97A3B6' }, xref: 'paper', yref: 'paper', x: 0.5, y: 0.5 }]
  }), PLOTLY_CONFIG);
}

// Faixa cinza nas semanas sujeitas a revisão (só no ano vigente)
function formasRevisao(ano) {
  if (!ehAnoVigente(ano)) return { shapes: [], annotations: [] };
  const [ini, fim] = DADOS.meta.semanas_em_revisao;
  return {
    shapes: [{ type: 'rect', xref: 'x', yref: 'paper', x0: ini - 0.5, x1: fim + 0.5, y0: 0, y1: 1,
      fillcolor: 'rgba(148,163,184,0.18)', line: { width: 0 }, layer: 'below' }],
    annotations: [{ x: (ini + fim) / 2, y: 1, xref: 'x', yref: 'paper', yanchor: 'bottom', showarrow: false,
      text: 'Em revisão', font: { size: 10, color: '#4A5872' } }]
  };
}

// Baixa uma tabela como CSV (abre no Excel em português)
function baixarCSV(nome, cabecalho, linhas) {
  const esc = v => { const t = (v === null || v === undefined) ? "" : String(v); return /[;"\n]/.test(t) ? `"${t.replace(/"/g, '""')}"` : t; };
  const txt = "\ufeff" + [cabecalho, ...linhas].map(l => l.map(esc).join(";")).join("\r\n");
  const a = document.createElement("a");
  a.href = URL.createObjectURL(new Blob([txt], { type: "text/csv;charset=utf-8" }));
  a.download = nome;
  document.body.appendChild(a); a.click(); a.remove();
}

// ---------------------------------------------------------------------------
// Agregação dos anos selecionados (soma; taxas recalculadas)
// ---------------------------------------------------------------------------
function somarContagens(secao, campo) {
  const tot = {};
  ANOS.forEach(a => (DADOS[secao]?.[a] || []).forEach(d => { tot[d[campo]] = (tot[d[campo]] || 0) + d.total; }));
  return Object.entries(tot).map(([k, v]) => ({ [campo]: k, total: v })).sort((x, y) => y.total - x.total);
}

function somarTerritorio(secao, chave, fixos) {
  const tot = {};
  ANOS.forEach(a => (DADOS[secao]?.[a] || []).forEach(d => {
    if (!tot[d[chave]]) { tot[d[chave]] = {}; fixos.forEach(f => tot[d[chave]][f] = d[f]); ['notificados', 'provaveis', 'confirmados', 'obitos'].forEach(f => tot[d[chave]][f] = 0); }
    ['notificados', 'provaveis', 'confirmados', 'obitos'].forEach(f => tot[d[chave]][f] += (d[f] || 0));
  }));
  const nAnos = ANOS.length;
  return Object.values(tot).map(d => Object.assign(d, {
    incidencia: d.populacao > 0 ? Math.round(d.provaveis / d.populacao / nAnos * 1e6) / 10 : null,
    letalidade: d.provaveis > 0 ? Math.round(d.obitos / d.provaveis * 10000) / 100 : 0
  }));
}

function kpisSelecionados() {
  const campos = ['notificados', 'provaveis', 'confirmados', 'sinais_alarme', 'grave', 'descartados', 'inconclusivos',
    'investigacao', 'obitos', 'obitos_investigacao', 'nao_residentes'];
  const k = {}; campos.forEach(c => k[c] = 0);
  let popSoma = 0;
  ANOS.forEach(a => { const x = DADOS.kpis[a] || {}; campos.forEach(c => k[c] += (x[c] || 0)); popSoma += (x.populacao || 0); });
  // Em vários anos: incidência média anual (prováveis / soma das populações anuais)
  k.incidencia = popSoma > 0 ? Math.round(k.provaveis / popSoma * 1e6) / 10 : null;
  k.letalidade = k.provaveis > 0 ? Math.round(k.obitos / k.provaveis * 10000) / 100 : 0;
  k.populacao = ANOS.length === 1 ? (DADOS.kpis[ANOS[0]] || {}).populacao : null;
  return k;
}

// ---------------------------------------------------------------------------
// Inicialização
// ---------------------------------------------------------------------------
function inicializar() {
  document.getElementById("loading-spinner").style.display = "none";
  document.getElementById("conteudo-painel").style.display = "block";

  const m = DADOS.meta;
  ANOS = [String(m.ano_vigente)];
  setTxt("meta-data-atualizacao", m.data_atualizacao);
  setTxt("meta-semana-vigente", `SE ${m.max_semana_vigente} / ${m.ano_vigente}`);
  setTxt("meta-data-extracao", m.data_extracao);
  setTxt("canal-ano", m.ano_vigente);
  setTxt("qualidade-ano", m.ano_vigente);
  setTxt("canal-subtitulo",
    `Casos prováveis de residentes por SE de início dos sintomas | Referência: ${m.canal_anos_base.join(", ")} | ` +
    `Limite superior: média + ${fmt(m.canal_multiplicador_dp, 2)} × DP`);
  const ul = document.getElementById("meta-notas");
  if (ul) (m.notas || []).forEach(n => { const li = document.createElement("li"); li.textContent = n; ul.appendChild(li); });

  // Seletor de ano único
  const sel = document.getElementById("select-ano");
  sel.innerHTML = "";
  DADOS.anos_disponiveis.forEach(a => {
    const opt = document.createElement("option");
    opt.value = a;
    opt.textContent = ehAnoVigente(a) ? `${a} (ano vigente, até SE ${m.max_semana_vigente})` : a;
    if (ehAnoVigente(a)) opt.selected = true;
    sel.appendChild(opt);
  });
  sel.addEventListener("change", e => { ANOS = [String(e.target.value)]; atualizarTudo(); });

  // Lista de anos (multi-anos)
  const lista = document.getElementById("lista-anos");
  DADOS.anos_disponiveis.forEach(a => {
    const div = document.createElement("div");
    div.className = "form-check";
    div.innerHTML = `<input class="form-check-input" type="checkbox" value="${a}" id="chk-ano-${a}"><label class="form-check-label" for="chk-ano-${a}"></label>`;
    div.querySelector("label").textContent = a;
    lista.appendChild(div);
  });
  lista.addEventListener("change", () => {
    const marcados = [...lista.querySelectorAll("input:checked")].map(i => i.value);
    if (marcados.length === 0) { lista.querySelector(`input[value="${m.ano_vigente}"]`).checked = true; marcados.push(String(m.ano_vigente)); }
    ANOS = marcados;
    atualizarTudo();
  });

  document.querySelectorAll('input[name="modo-ano"]').forEach(r => r.addEventListener("change", e => {
    MODO = e.target.value;
    const multi = MODO === "cruzado";
    sel.style.display = multi ? "none" : "";
    lista.style.display = multi ? "" : "none";
    if (multi) {
      lista.querySelectorAll("input").forEach(i => i.checked = ANOS.includes(i.value));
    } else {
      ANOS = [String(sel.value)];
    }
    atualizarTudo();
  }));

  ["max-bairros", "max-unidades"].forEach(id => document.getElementById(id).addEventListener("change", atualizarTudo));
  ["mapa-tipo", "mapa-camada", "mapa-metrica"].forEach(id => document.getElementById(id).addEventListener("change", () => { atualizarMapa(); renderizarTabelasTerritorio(); }));
  document.getElementById("btn-imprimir").addEventListener("click", imprimir);

  document.querySelectorAll('button[data-bs-toggle="tab"]').forEach(btn => {
    btn.addEventListener('shown.bs.tab', e => {
      const alvo = document.querySelector(e.target.getAttribute('data-bs-target'));
      alvo.querySelectorAll('.js-plotly-plot').forEach(el => Plotly.Plots.resize(el));
      if (alvo.id === 'tab-espacial' && MAPA) setTimeout(() => { MAPA.invalidateSize(); if (CAMADA_ENQUADRADA === null) enquadrarMapa(); }, 50);
    });
  });

  const busca = document.getElementById("busca-bairro");
  if (busca) busca.addEventListener("input", filtrarBusca);

  document.getElementById("dl-bairros").addEventListener("click", baixarBairros);
  document.getElementById("dl-distritos").addEventListener("click", baixarDistritos);
  document.getElementById("dl-unidades").addEventListener("click", baixarUnidades);

  inicializarMapa();
  renderizarCanal();
  renderizarQualidade();
  atualizarTudo();
}

function atualizarTudo() {
  renderizarKpis();
  renderizarSemanal();
  atualizarMapa();
  renderizarTabelasTerritorio();
  renderizarSociodemografico();
  renderizarDiagnostico();
  renderizarUnidades();
  renderizarEvolucaoMensal();
  renderizarSeriesAnuais();
  setTxt("impressao-subtitulo", `${rotuloAnos()} • Dados até ${DADOS.meta.data_extracao} • Atualizado em ${DADOS.meta.data_atualizacao}`);
}

// ---------------------------------------------------------------------------
// ABA 1 — Visão geral
// ---------------------------------------------------------------------------
function renderizarKpis() {
  const k = kpisSelecionados();
  setTxt("kpi-notificados", fmt(k.notificados));
  setTxt("kpi-provaveis", fmt(k.provaveis));
  setTxt("kpi-confirmados", fmt(k.confirmados));
  setTxt("kpi-gravidade", `Sinais de alarme: ${fmt(k.sinais_alarme)} • Graves: ${fmt(k.grave)}`);
  setTxt("kpi-inconclusivos", fmt(k.inconclusivos));
  setTxt("kpi-investigacao", `Em investigação: ${fmt(k.investigacao)}`);
  setTxt("kpi-descartados", fmt(k.descartados));
  setTxt("kpi-obitos", fmt(k.obitos));
  setTxt("kpi-obitos-inv", `Em investigação: ${fmt(k.obitos_investigacao)}`);
  setTxt("kpi-incidencia", fmt(k.incidencia, 1));
  setTxt("kpi-incidencia-sub", ANOS.length > 1 ? "Média anual dos anos selecionados" : "Casos prováveis / população");
  setTxt("kpi-letalidade", `${fmt(k.letalidade, 2)}%`);

  if (ANOS.length === 1) {
    setTxt("meta-pop-rotulo", `População (${ANOS[0]}):`);
    setTxt("meta-populacao", k.populacao ? `${fmt(k.populacao)} hab.` : "–");
  } else {
    setTxt("meta-pop-rotulo", "População:");
    setTxt("meta-populacao", "varia por ano");
  }
  setTxt("meta-nao-residentes", k.nao_residentes
    ? `No período, ${fmt(k.nao_residentes)} notificações de residentes de outros municípios ficaram fora dos indicadores.` : "");
}

function renderizarSemanal() {
  if (ANOS.length > 1) {
    const traces = anosOrdenados().map((a, i) => {
      const d = DADOS.serie_semanal[a] || [];
      return { x: d.map(s => s.semana), y: d.map(s => s.provaveis), name: a, type: 'scatter', mode: 'lines+markers',
        line: { color: PALETA_ANOS[i % PALETA_ANOS.length], width: 2 }, marker: { size: 4 },
        hovertemplate: `${a} • SE %{x}: %{y} prováveis<extra></extra>` };
    });
    Plotly.react('plot-semanal', traces, layoutBase({
      xaxis: { title: 'Semana epidemiológica de início dos sintomas', dtick: 2, showgrid: false },
      yaxis: { title: 'Casos prováveis', gridcolor: '#EEF2F7', rangemode: 'tozero' },
      legend: { title: { text: '<b>Ano</b>' }, orientation: 'h', y: 1.14 }, hovermode: 'x unified'
    }), PLOTLY_CONFIG);
    return;
  }
  const ano = ANOS[0];
  const d = DADOS.serie_semanal[ano] || [];
  const x = d.map(s => s.semana);
  const hover = d.map(s => `SE ${s.semana} (início ${s.inicio})`);
  const traces = [
    { x, y: d.map(s => s.notificados), name: 'Notificados', type: 'bar', marker: { color: '#1F4FA3' }, customdata: hover, hovertemplate: '%{customdata}<br>Notificados: %{y}<extra></extra>' },
    { x, y: d.map(s => s.provaveis), name: 'Casos prováveis', type: 'bar', marker: { color: '#F07A2E' }, customdata: hover, hovertemplate: 'Prováveis: %{y}<extra></extra>' },
    { x, y: d.map(s => s.confirmados), name: 'Confirmados', type: 'bar', marker: { color: '#5F7DB5' }, customdata: hover, hovertemplate: 'Confirmados: %{y}<extra></extra>' }
  ];
  const rev = formasRevisao(ano);
  Plotly.react('plot-semanal', traces, layoutBase({
    barmode: 'group', shapes: rev.shapes, annotations: rev.annotations,
    xaxis: { title: 'Semana epidemiológica de início dos sintomas', dtick: 2, showgrid: false },
    yaxis: { title: 'Nº de casos', gridcolor: '#EEF2F7', rangemode: 'tozero' }, hovermode: 'x unified'
  }), PLOTLY_CONFIG);
}

// ---------------------------------------------------------------------------
// ABA 2 — Análise espacial
// ---------------------------------------------------------------------------
const ROTULO_METRICA = { incidencia: "Taxa de Incidência (por 100 mil hab.)", provaveis: "Casos Prováveis", confirmados: "Casos Confirmados", notificados: "Total Notificados" };
const CORES_ESCALA = ["#FDF3D0", "#F9D77E", "#F2B705", "#F07A2E", "#B91C1C", "#6E1212"];

function dadosTerritorio(camada) {
  return camada === "distritos"
    ? somarTerritorio("distritos", "sigla", ["sigla", "nome", "qtd_bairros", "populacao", "domicilios"])
    : somarTerritorio("bairros", "bairro", ["bairro", "distrito", "populacao", "domicilios"]);
}

function quebras(valores) {
  const v = valores.filter(x => x > 0).sort((a, b) => a - b);
  if (v.length === 0) return [];
  const q = [0.2, 0.4, 0.6, 0.8, 0.95].map(p => v[Math.min(v.length - 1, Math.floor(p * v.length))]);
  return [...new Set(q)];
}

let CAMADA_ENQUADRADA = null;
// Enquadra o mapa nos polígonos da camada atual (só quando o mapa está visível).
function enquadrarMapa() {
  if (!MAPA) return;
  const el = document.getElementById("mapa-belem");
  if (!el || el.clientWidth === 0) return;
  const camada = document.getElementById("mapa-camada").value;
  const geo = camada === "distritos" ? GEO_DISTRITOS : GEO_BAIRROS;
  if (!geo) return;
  const lim = L.geoJson(geo).getBounds();
  if (lim.isValid()) { MAPA.fitBounds(lim, { padding: [12, 12] }); CAMADA_ENQUADRADA = camada; }
}
function inicializarMapa() {
  if (!document.getElementById("mapa-belem")) return;
  MAPA = L.map("mapa-belem", { zoomControl: true, scrollWheelZoom: true, zoomSnap: 0.25 }).setView([-1.33, -48.45], 10);
  // Sem mapa de base: só os polígonos dos bairros/distritos sobre fundo branco.
  MAPA.attributionControl.setPrefix(false);
}

function atualizarMapa() {
  if (!MAPA) return;
  const tipo = document.getElementById("mapa-tipo").value;
  const camada = document.getElementById("mapa-camada").value;
  const metrica = document.getElementById("mapa-metrica").value;
  const geo = camada === "distritos" ? GEO_DISTRITOS : GEO_BAIRROS;
  if (CAMADA) { MAPA.removeLayer(CAMADA); CAMADA = null; }
  if (LEGENDA) { MAPA.removeControl(LEGENDA); LEGENDA = null; }
  if (!geo) return;

  const dados = dadosTerritorio(camada);
  const porNome = {};
  dados.forEach(d => { porNome[normalizar(camada === "distritos" ? d.sigla : d.bairro)] = d; });
  const chaveGeo = f => normalizar(camada === "distritos" ? f.properties.sigla : f.properties.nm_bairro);
  const valor = d => d ? (d[metrica] || 0) : 0;
  const qb = quebras(dados.map(valor));
  const cor = v => { if (!v) return "#DCE3EC"; let i = 0; while (i < qb.length && v > qb[i]) i++; return CORES_ESCALA[Math.min(i, CORES_ESCALA.length - 1)]; };
  const casasDec = metrica === "incidencia" ? 1 : 0;

  const tooltip = (f, d) => {
    const div = document.createElement("div");
    const b = document.createElement("b");
    b.textContent = camada === "distritos" ? `${f.properties.sigla} - ${f.properties.nome}` : (f.properties.nm_bairro || "Bairro");
    div.appendChild(b);
    d = d || { notificados: 0, provaveis: 0, confirmados: 0, incidencia: 0, populacao: f.properties.populacao || f.properties.populacao_total };
    div.insertAdjacentHTML("beforeend",
      `<br>População (Censo 2022): ${fmt(d.populacao)} hab.<br>Notificados: ${fmt(d.notificados)}` +
      `<br>Casos prováveis: <b>${fmt(d.provaveis)}</b><br>Confirmados: ${fmt(d.confirmados)}` +
      `<br>Taxa de incidência: <b>${fmt(d.incidencia, 1)}</b> por 100 mil hab.`);
    return div;
  };

  if (tipo === "calor" && typeof L.heatLayer === "function") {
    const contorno = L.geoJson(geo, { style: { color: "#4A5872", weight: 0.8, fillColor: "#EEF2F7", fillOpacity: 0.6 },
      onEachFeature: (f, layer) => layer.bindTooltip(tooltip(f, porNome[chaveGeo(f)]), { sticky: true }) });
    const maxV = Math.max(1, ...dados.map(valor));
    const pontos = [];
    contorno.eachLayer(l => { const v = valor(porNome[chaveGeo(l.feature)]); if (v > 0) { const c = l.getBounds().getCenter(); pontos.push([c.lat, c.lng, v / maxV]); } });
    const calor = L.heatLayer(pontos, { radius: camada === "distritos" ? 45 : 28, blur: 22, maxZoom: 13, max: 1, gradient: { 0.2: '#A9C1E8', 0.45: '#F2B705', 0.7: '#F07A2E', 1: '#B91C1C' } });
    CAMADA = L.layerGroup([contorno, calor]).addTo(MAPA);
    setTxt("mapa-rodape", `Mapa de calor: intensidade proporcional a ${ROTULO_METRICA[metrica].toLowerCase()} (centro de cada ${camada === "distritos" ? "distrito" : "bairro"}).`);
  } else {
    CAMADA = L.geoJson(geo, {
      style: f => ({ fillColor: cor(valor(porNome[chaveGeo(f)])), weight: 1.1, opacity: 1, color: "#ffffff", fillOpacity: 0.85 }),
      onEachFeature: (f, layer) => layer.bindTooltip(tooltip(f, porNome[chaveGeo(f)]), { sticky: true })
    }).addTo(MAPA);
    LEGENDA = L.control({ position: "bottomright" });
    LEGENDA.onAdd = () => {
      const div = L.DomUtil.create("div", "bg-white p-2 rounded shadow-sm small");
      let html = `<b>${ROTULO_METRICA[metrica]}</b><br><i style="display:inline-block;width:12px;height:12px;background:#DCE3EC;margin-right:4px;"></i>Nenhum`;
      let ant = 0;
      qb.forEach((q, i) => { html += `<br><i style="display:inline-block;width:12px;height:12px;background:${CORES_ESCALA[i]};margin-right:4px;"></i>${fmt(ant, casasDec)} a ${fmt(q, casasDec)}`; ant = q; });
      if (qb.length) html += `<br><i style="display:inline-block;width:12px;height:12px;background:${CORES_ESCALA[Math.min(qb.length, CORES_ESCALA.length - 1)]};margin-right:4px;"></i>acima de ${fmt(ant, casasDec)}`;
      div.innerHTML = html;
      return div;
    };
    LEGENDA.addTo(MAPA);
    setTxt("mapa-rodape", `Mapa coroplético: ${ROTULO_METRICA[metrica].toLowerCase()} por ${camada === "distritos" ? "distrito administrativo" : "bairro"} (faixas por quantis).`);
  }
  if (CAMADA_ENQUADRADA !== camada) enquadrarMapa();
  setTxt("mapa-anos", rotuloAnos());
}

function renderizarTabelasTerritorio() {
  const metrica = document.getElementById("mapa-metrica").value;
  const bairros = dadosTerritorio("bairros").sort((a, b) => (b[metrica] || 0) - (a[metrica] || 0));
  const tb = document.getElementById("tbody-bairros");
  tb.innerHTML = "";
  bairros.forEach(b => {
    const tr = document.createElement("tr");
    celula(tr, b.bairro, "fw-semibold"); celula(tr, b.distrito);
    celula(tr, fmt(b.populacao), "text-end"); celula(tr, fmt(b.domicilios), "text-end");
    celula(tr, fmt(b.notificados), "text-end"); celula(tr, fmt(b.provaveis), "text-end fw-bold text-primary");
    celula(tr, fmt(b.confirmados), "text-end"); celula(tr, fmt(b.incidencia, 1), "text-end");
    celula(tr, `${fmt(b.letalidade, 2)}%`, "text-end");
    tb.appendChild(tr);
  });
  filtrarBusca();

  const distritos = dadosTerritorio("distritos").sort((a, b) => b.provaveis - a.provaveis);
  const td = document.getElementById("tbody-distritos");
  td.innerHTML = "";
  distritos.forEach(d => {
    const tr = document.createElement("tr");
    celula(tr, `${d.sigla} - ${d.nome}`, "fw-semibold"); celula(tr, fmt(d.qtd_bairros), "text-end");
    celula(tr, fmt(d.populacao), "text-end"); celula(tr, fmt(d.domicilios), "text-end");
    celula(tr, fmt(d.notificados), "text-end"); celula(tr, fmt(d.provaveis), "text-end fw-bold text-primary");
    celula(tr, fmt(d.confirmados), "text-end"); celula(tr, fmt(d.incidencia, 1), "text-end");
    celula(tr, `${fmt(d.letalidade, 2)}%`, "text-end");
    td.appendChild(tr);
  });

  // KPIs do território
  const comCasos = bairros.filter(b => b.notificados > 0);
  const top = [...bairros].sort((a, b) => (b.incidencia || 0) - (a.incidencia || 0) || b.notificados - a.notificados)[0];
  setTxt("mapa-kpi-top", top && top.notificados > 0 ? `${top.bairro} (${fmt(top.incidencia, 1)} por 100 mil hab.)` : "—");
  setTxt("mapa-kpi-atingidos", `${comCasos.length} de ${bairros.length} (${Math.round(100 * comCasos.length / Math.max(1, bairros.length))}%)`);
  const media = comCasos.length ? comCasos.reduce((s, b) => s + (b.incidencia || 0), 0) / comCasos.length : 0;
  setTxt("mapa-kpi-media", `${fmt(media, 1)} por 100 mil hab.`);
  let nm = 0; ANOS.forEach(a => nm += ((DADOS.bairros_nao_mapeados || {})[a] || {}).provaveis || 0);
  setTxt("bairros-nao-mapeados", nm > 0 ? `${fmt(nm)} caso(s) provável(is) sem bairro reconhecido não aparecem no mapa nem nas tabelas.` : "");
}

function filtrarBusca() {
  const termo = (document.getElementById("busca-bairro")?.value || "").toLowerCase();
  document.querySelectorAll("#tbody-bairros tr").forEach(tr => {
    tr.style.display = tr.children[0].textContent.toLowerCase().includes(termo) ? "" : "none";
  });
}

function baixarBairros() {
  const d = dadosTerritorio("bairros").sort((a, b) => b.provaveis - a.provaveis);
  baixarCSV(`dengue_bairros_${anosOrdenados().join("-")}.csv`,
    ["Bairro", "Distrito", "População", "Domicílios", "Notificados", "Prováveis", "Confirmados", "Óbitos", "Incidência (por 100 mil hab.)", "Letalidade (%)"],
    d.map(b => [b.bairro, b.distrito, b.populacao, b.domicilios, b.notificados, b.provaveis, b.confirmados, b.obitos, fmt(b.incidencia, 1), fmt(b.letalidade, 2)]));
}
function baixarDistritos() {
  const d = dadosTerritorio("distritos").sort((a, b) => b.provaveis - a.provaveis);
  baixarCSV(`dengue_distritos_${anosOrdenados().join("-")}.csv`,
    ["Distrito", "Bairros", "População", "Domicílios", "Notificados", "Prováveis", "Confirmados", "Óbitos", "Incidência (por 100 mil hab.)", "Letalidade (%)"],
    d.map(x => [`${x.sigla} - ${x.nome}`, x.qtd_bairros, x.populacao, x.domicilios, x.notificados, x.provaveis, x.confirmados, x.obitos, fmt(x.incidencia, 1), fmt(x.letalidade, 2)]));
}

// ---------------------------------------------------------------------------
// ABA 3 — Sociodemográfico
// ---------------------------------------------------------------------------
function rosca(id, dados, campo, cores) {
  if (!dados.length) return semDados(id);
  Plotly.react(id, [{
    labels: dados.map(d => d[campo]), values: dados.map(d => d.total), type: 'pie', hole: 0.5,
    marker: { colors: cores || PALETA }, textinfo: 'percent', hoverinfo: 'label+value+percent', sort: false
  }], layoutBase({ margin: { l: 20, r: 20, t: 20, b: 20 }, legend: { orientation: 'v', x: 1, y: 0.5 } }), PLOTLY_CONFIG);
}

function renderizarSociodemografico() {
  rosca('plot-sexo', somarContagens('sexo', 'sexo'), 'sexo', ['#C2410C', '#1F4FA3', '#97A3B6']);
  rosca('plot-raca', somarContagens('raca_cor', 'raca'), 'raca');

  // Pirâmide etária
  const faixas = {}; const ordem = [];
  ANOS.forEach(a => (DADOS.piramide[a] || []).forEach(f => {
    if (!faixas[f.faixa]) { faixas[f.faixa] = { M: 0, F: 0 }; ordem.push(f.faixa); }
    faixas[f.faixa].M += f.Masculino || 0; faixas[f.faixa].F += f.Feminino || 0;
  }));
  const masc = ordem.map(f => faixas[f].M), fem = ordem.map(f => faixas[f].F);
  const max = Math.max(1, ...masc, ...fem) * 1.15;
  const ticks = [-max, -max / 2, 0, max / 2, max].map(Math.round);
  Plotly.react('plot-piramide', [
    { y: ordem, x: masc.map(v => -v), customdata: masc, name: 'Masculino', type: 'bar', orientation: 'h', marker: { color: '#1F4FA3' },
      text: masc.map(v => v > 0 ? fmt(v) : ""), textposition: 'auto', hovertemplate: '<b>%{y}</b><br>Homens: %{customdata}<extra></extra>' },
    { y: ordem, x: fem, customdata: fem, name: 'Feminino', type: 'bar', orientation: 'h', marker: { color: '#C2410C' },
      text: fem.map(v => v > 0 ? fmt(v) : ""), textposition: 'auto', hovertemplate: '<b>%{y}</b><br>Mulheres: %{customdata}<extra></extra>' }
  ], layoutBase({
    barmode: 'overlay', margin: { l: 60, r: 30, t: 30, b: 50 }, legend: { orientation: 'h', x: 0.3, y: 1.12 },
    xaxis: { title: 'Nº de casos prováveis', range: [-max, max], tickvals: ticks, ticktext: ticks.map(v => fmt(Math.abs(v))), gridcolor: '#EEF2F7' },
    yaxis: { title: 'Faixa etária (anos)' }
  }), PLOTLY_CONFIG);

  // Casos por bairro (top N)
  const n = numInput("max-bairros", 15);
  const top = dadosTerritorio("bairros").filter(b => b.provaveis > 0).sort((a, b) => b.provaveis - a.provaveis).slice(0, n).reverse();
  if (!top.length) return semDados('plot-bairro', "Nenhum caso por bairro no período.");
  Plotly.react('plot-bairro', [{ x: top.map(b => b.provaveis), y: top.map(b => b.bairro), type: 'bar', orientation: 'h',
    marker: { color: '#1F4FA3' }, hovertemplate: '<b>%{y}</b><br>Casos prováveis: %{x}<extra></extra>' }],
    layoutBase({ margin: { l: 150, r: 20, t: 20, b: 50 }, yaxis: { automargin: true }, xaxis: { title: 'Nº de casos prováveis', gridcolor: '#EEF2F7' } }), PLOTLY_CONFIG);
}

// ---------------------------------------------------------------------------
// ABA 4 — Diagnóstico & desfechos
// ---------------------------------------------------------------------------
function renderizarDiagnostico() {
  const corClass = { 'Descartado': '#97A3B6', 'Dengue': '#5F7DB5', 'Dengue com sinais de alarme': '#F07A2E', 'Dengue grave': '#B91C1C', 'Inconclusivo': '#F2B705', 'Em investigação': '#12855A' };
  const cl = somarContagens('classificacao', 'classificacao');
  rosca('plot-classificacao', cl, 'classificacao', cl.map(c => corClass[c.classificacao] || '#4A5872'));
  const corEvo = { 'Cura': '#12855A', 'Ignorado/em aberto': '#C9D4E5', 'Óbito pelo agravo': '#B91C1C', 'Óbito por outras causas': '#0A2351', 'Óbito em investigação': '#F07A2E' };
  const ev = somarContagens('evolucao', 'evolucao');
  rosca('plot-evolucao', ev, 'evolucao', ev.map(c => corEvo[c.evolucao] || '#4A5872'));
  rosca('plot-criterio', somarContagens('criterio', 'criterio'), 'criterio', ['#5F7DB5', '#12855A', '#C9D4E5']);
  const so = somarContagens('sorotipo', 'sorotipo');
  rosca('plot-sorotipo', so, 'sorotipo', so.map(s => s.sorotipo.startsWith('DENV') ? { 'DENV-1': '#1F4FA3', 'DENV-2': '#B91C1C', 'DENV-3': '#F07A2E', 'DENV-4': '#12855A' }[s.sorotipo] : '#C9D4E5'));
  const gr = somarContagens('gravidade', 'gravidade');
  rosca('plot-gravidade', gr, 'gravidade', gr.map(g => corClass[g.gravidade] || '#4A5872'));
}

// ---------------------------------------------------------------------------
// ABA 5 — Unidades notificadoras
// ---------------------------------------------------------------------------
function rankingUnidades() {
  const tot = {};
  ANOS.forEach(a => (DADOS.unidades?.[a] || []).forEach(u => {
    const k = u.cnes || u.unidade;
    if (!tot[k]) tot[k] = { unidade: u.unidade, cnes: u.cnes, total: 0 };
    tot[k].total += u.total;
  }));
  const rk = Object.values(tot).sort((a, b) => b.total - a.total);
  const soma = rk.reduce((s, u) => s + u.total, 0);
  rk.forEach((u, i) => { u.pos = i + 1; u.pct = soma > 0 ? Math.round(u.total / soma * 1000) / 10 : 0; });
  return { rk, soma };
}

function renderizarUnidades() {
  const { rk, soma } = rankingUnidades();
  setTxt("un-kpi-top", rk.length ? `${rk[0].unidade} (${fmt(rk[0].total)})` : "—");
  setTxt("un-kpi-total", fmt(soma));
  setTxt("un-kpi-ativas", `${fmt(rk.length)} estabelecimentos`);
  setTxt("un-kpi-top3", soma > 0 ? `${fmt(rk.slice(0, 3).reduce((s, u) => s + u.total, 0) / soma * 100, 1)}%` : "0%");
  setTxt("unidades-anos", rotuloAnos());

  const n = numInput("max-unidades", 15);
  const top = rk.slice(0, n).reverse();
  if (!top.length) semDados('plot-unidades', "Sem registros de estabelecimentos no período.");
  else Plotly.react('plot-unidades', [{
    x: top.map(u => u.total), y: top.map(u => `${u.pos}º - ${u.unidade}`), type: 'bar', orientation: 'h',
    marker: { color: top.map(u => u.pos === 1 ? '#0A2351' : u.pos === 2 ? '#1F4FA3' : u.pos === 3 ? '#5F7DB5' : '#A9C1E8'), line: { color: '#0A2351', width: 0.6 } },
    text: top.map(u => `${fmt(u.total)} (${fmt(u.pct, 1)}%)`), textposition: 'outside',
    customdata: top.map(u => [u.cnes || 'Não informado', fmt(u.pct, 1)]),
    hovertemplate: '<b>%{y}</b><br>Código CNES: %{customdata[0]}<br>Notificações: <b>%{x}</b><br>Participação: <b>%{customdata[1]}%</b><extra></extra>'
  }], layoutBase({ margin: { l: 20, r: 80, t: 20, b: 50 }, yaxis: { automargin: true, tickfont: { size: 11, color: '#13213B' } },
    xaxis: { title: 'Nº de notificações registradas', rangemode: 'tozero', gridcolor: '#EEF2F7' } }), PLOTLY_CONFIG);

  const tb = document.getElementById("tbody-unidades");
  tb.innerHTML = "";
  rk.forEach(u => {
    const tr = document.createElement("tr");
    celula(tr, `${u.pos}º`, "text-muted small"); celula(tr, u.unidade, "fw-semibold");
    celula(tr, u.cnes || "—", "small"); celula(tr, fmt(u.total), "text-end fw-bold text-primary");
    celula(tr, `${fmt(u.pct, 1)}%`, "text-end");
    tb.appendChild(tr);
  });
}

function baixarUnidades() {
  const { rk } = rankingUnidades();
  baixarCSV(`dengue_unidades_${anosOrdenados().join("-")}.csv`, ["Posição", "Estabelecimento de Saúde", "CNES", "Notificações", "Participação (%)"],
    rk.map(u => [u.pos, u.unidade, u.cnes, u.total, fmt(u.pct, 1)]));
}

// ---------------------------------------------------------------------------
// ABA 6 — Análise epidemiológica
// ---------------------------------------------------------------------------
function renderizarCanal() {
  const c = DADOS.canal_endemico || [];
  const x = c.map(s => s.semana);
  const cores = c.map(s => (s.observado !== null && s.observado > s.limite_sup) ? '#B91C1C' : '#1F4FA3');
  const rev = formasRevisao(DADOS.meta.ano_vigente);
  Plotly.react('plot-canal', [
    { x, y: c.map(s => s.observado), name: `Prováveis ${DADOS.meta.ano_vigente}`, type: 'bar', marker: { color: cores }, hovertemplate: 'SE %{x}: %{y} casos<extra></extra>' },
    { x, y: c.map(s => s.limite_sup), name: 'Limite superior (alerta)', type: 'scatter', mode: 'lines', line: { color: '#B91C1C', width: 2, dash: 'dash' }, hovertemplate: 'Limite superior: %{y}<extra></extra>' },
    { x, y: c.map(s => s.media), name: 'Média histórica', type: 'scatter', mode: 'lines', line: { color: '#12855A', width: 2.5 }, hovertemplate: 'Média: %{y}<extra></extra>' },
    { x, y: c.map(s => s.limite_inf), name: 'Limite inferior', type: 'scatter', mode: 'lines', line: { color: '#4FD08F', width: 1.5, dash: 'dot' }, hovertemplate: 'Limite inferior: %{y}<extra></extra>' }
  ], layoutBase({
    shapes: rev.shapes, annotations: rev.annotations, legend: { orientation: 'h', x: 0, y: 1.16 },
    xaxis: { title: `Semana epidemiológica de início dos sintomas (${DADOS.meta.ano_vigente})`, dtick: 2, showgrid: false },
    yaxis: { title: 'Casos prováveis', gridcolor: '#EEF2F7', rangemode: 'tozero' }, hovermode: 'x unified'
  }), PLOTLY_CONFIG);
}

function renderizarEvolucaoMensal() {
  const pontos = [];
  anosOrdenados().forEach(a => {
    const pop = (DADOS.kpis[a] || {}).populacao;
    (DADOS.mensal?.[a] || []).forEach(m => {
      if (ehAnoVigente(a) && m.provaveis === 0 && m.obitos === 0) return;
      pontos.push({ rot: `${MESES[m.mes - 1]}/${a}`, prov: m.provaveis, conf: m.confirmados, ob: m.obitos,
        inc: pop ? Math.round(m.provaveis / pop * 1e6) / 10 : null,
        let: m.provaveis > 0 ? Math.round(m.obitos / m.provaveis * 10000) / 100 : 0 });
    });
  });
  if (!pontos.length) { semDados('plot-evol-incidencia'); semDados('plot-evol-letalidade'); return; }
  const eixoX = { title: 'Mês de início dos sintomas', tickangle: -45, type: 'category', nticks: 24 };
  Plotly.react('plot-evol-incidencia', [{ x: pontos.map(p => p.rot), y: pontos.map(p => p.inc), type: 'bar', marker: { color: '#1F4FA3' },
    customdata: pontos.map(p => p.prov), hovertemplate: '<b>%{x}</b><br>Incidência: %{y} por 100 mil hab.<br>Casos prováveis: %{customdata}<extra></extra>' }],
    layoutBase({ xaxis: eixoX, yaxis: { title: 'Taxa de incidência (por 100 mil hab.)', gridcolor: '#EEF2F7' }, margin: { l: 60, r: 20, t: 20, b: 80 } }), PLOTLY_CONFIG);
  Plotly.react('plot-evol-letalidade', [{ x: pontos.map(p => p.rot), y: pontos.map(p => p.let), type: 'bar', marker: { color: '#B91C1C' },
    customdata: pontos.map(p => [p.ob, p.prov]), hovertemplate: '<b>%{x}</b><br>Letalidade: %{y}%<br>Óbitos: %{customdata[0]}<br>Casos prováveis: %{customdata[1]}<extra></extra>' }],
    layoutBase({ xaxis: eixoX, yaxis: { title: 'Taxa de letalidade (%)', gridcolor: '#EEF2F7' }, margin: { l: 60, r: 20, t: 20, b: 80 } }), PLOTLY_CONFIG);
}

function renderizarSeriesAnuais() {
  // Ano único: mostra a série completa; multi-anos: só os anos selecionados
  const anos = (ANOS.length > 1 ? anosOrdenados() : [...DADOS.anos_disponiveis].sort((a, b) => a - b)).map(String);
  const k = a => DADOS.kpis[a] || {};
  Plotly.react('plot-casos-ano', [
    { x: anos, y: anos.map(a => k(a).confirmados), name: 'Confirmados', type: 'bar', marker: { color: '#B91C1C' }, hovertemplate: 'Confirmados: %{y}<extra></extra>' },
    { x: anos, y: anos.map(a => Math.max(0, (k(a).provaveis || 0) - (k(a).confirmados || 0))), name: 'Prováveis (não conf.)', type: 'bar', marker: { color: '#F07A2E' },
      customdata: anos.map(a => fmt(k(a).provaveis)), hovertemplate: 'Prováveis não conf.: %{y}<br><b>Total prováveis: %{customdata}</b><extra></extra>' },
    { x: anos, y: anos.map(a => k(a).descartados), name: 'Descartados', type: 'bar', marker: { color: '#97A3B6' },
      customdata: anos.map(a => fmt(k(a).notificados)), hovertemplate: 'Descartados: %{y}<br><b>Total notificados: %{customdata}</b><extra></extra>' }
  ], layoutBase({ barmode: 'stack', xaxis: { title: 'Ano (início dos sintomas)', type: 'category' }, yaxis: { title: 'Nº de casos', gridcolor: '#EEF2F7' },
    legend: { orientation: 'h', x: 0.05, y: 1.15 }, hovermode: 'x unified' }), PLOTLY_CONFIG);

  Plotly.react('plot-obitos-ano', [
    { x: anos, y: anos.map(a => k(a).obitos), name: 'Óbitos por dengue', type: 'bar', marker: { color: '#0A2351' }, text: anos.map(a => k(a).obitos || ""), textposition: 'outside',
      hovertemplate: 'Ano %{x}: %{y} óbito(s)<extra></extra>' },
    { x: anos, y: anos.map(a => k(a).letalidade), name: 'Letalidade (%)', type: 'scatter', mode: 'lines+markers', yaxis: 'y2', line: { color: '#B91C1C' },
      hovertemplate: 'Letalidade: %{y}%<extra></extra>' }
  ], layoutBase({ xaxis: { title: 'Ano (início dos sintomas)', type: 'category' }, yaxis: { title: 'Óbitos', gridcolor: '#EEF2F7', rangemode: 'tozero' },
    yaxis2: { title: 'Letalidade (%)', overlaying: 'y', side: 'right', rangemode: 'tozero', showgrid: false }, margin: { l: 50, r: 60, t: 30, b: 60 } }), PLOTLY_CONFIG);
}

function renderizarQualidade() {
  const tbody = document.getElementById("tbody-qualidade");
  const q = DADOS.qualidade;
  if (!tbody || !q) return;
  const soro = (q.sorotipos || []).map(s => `${s.sorotipo}: ${fmt(s.total)}`).join(", ") || "nenhum";
  [
    ["Investigações encerradas em até 60 dias", `${fmt(q.encerramento_oportuno, 1)}%`],
    ["Confirmados por critério laboratorial", `${fmt(q.confirmados_laboratorial, 1)}%`],
    ["Residentes sem bairro reconhecido", `${fmt(q.bairro_nao_mapeado, 1)}%`],
    ["Sem data de início dos sintomas", `${fmt(q.inicio_sintomas_ausente, 1)}%`],
    ["Sorotipos identificados", soro]
  ].forEach(([rot, val]) => {
    const tr = document.createElement("tr");
    celula(tr, rot, "small"); celula(tr, val, "text-end fw-bold small");
    tbody.appendChild(tr);
  });
}

// ---------------------------------------------------------------------------
// Impressão / PDF: mostra todas as abas e redimensiona os gráficos
// ---------------------------------------------------------------------------
function imprimir() {
  const panes = document.querySelectorAll('.tab-pane');
  panes.forEach(p => p.classList.add('show', 'active'));
  setTimeout(() => {
    document.querySelectorAll('.js-plotly-plot').forEach(el => Plotly.Plots.resize(el));
    if (MAPA) MAPA.invalidateSize();
    setTimeout(() => {
      window.print();
      const ativa = document.querySelector('#painelTab .nav-link.active')?.getAttribute('data-bs-target');
      panes.forEach(p => { if ('#' + p.id !== ativa) p.classList.remove('show', 'active'); });
    }, 400);
  }, 300);
}
