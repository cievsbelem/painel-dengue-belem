/**
 * PAINEL EPIDEMIOLÓGICO DA DENGUE — BELÉM / SESMA / CIEVS
 * Portal web (GitHub Pages) com Plotly.js e Leaflet.
 * Lê 'dados_dengue_publico.json' (formato v2, gerado por atualizar_painel.R).
 * Todos os indicadores: residentes em Belém, por SE de início dos sintomas.
 */

let DADOS = null;
let GEOJSON_BAIRROS = null;
let MAPA = null;
let CAMADA = null;
let LEGENDA = null;
let ANO = null;

const PLOTLY_CONFIG = {
  responsive: true,
  displayModeBar: true,
  displaylogo: false,
  modeBarButtonsToRemove: ['lasso2d', 'select2d'],
  toImageButtonOptions: { format: 'png', filename: 'dengue_belem', height: 600, width: 1000, scale: 2 }
};
const FONT_FAMILY = "'Plus Jakarta Sans', sans-serif";
const COR_PROVAVEL = '#1E3A8A';
const COR_CONFIRMADO = '#3B82F6';

document.addEventListener("DOMContentLoaded", async () => {
  try {
    const res = await fetch(`dados_dengue_publico.json?t=${Date.now()}`);
    if (!res.ok) throw new Error("HTTP " + res.status);
    DADOS = await res.json();
    if (DADOS.versao_formato !== 2) throw new Error("Formato de dados antigo. Rode atualizar_painel.R.");
    try {
      const g = await fetch(`bairros_belem.geojson?v=3`);
      if (g.ok) GEOJSON_BAIRROS = await g.json();
    } catch (e) { console.warn("GeoJSON de bairros indisponível."); }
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

function celula(tr, texto, classe) {
  const td = document.createElement("td");
  if (classe) td.className = classe;
  td.textContent = texto;
  tr.appendChild(td);
  return td;
}

// Faixa cinza nas semanas sujeitas a revisão (só no ano vigente)
function formasRevisao(ano) {
  if (!ehAnoVigente(ano)) return { shapes: [], annotations: [] };
  const [ini, fim] = DADOS.meta.semanas_em_revisao;
  return {
    shapes: [{
      type: 'rect', xref: 'x', yref: 'paper', x0: ini - 0.5, x1: fim + 0.5, y0: 0, y1: 1,
      fillcolor: 'rgba(148,163,184,0.18)', line: { width: 0 }, layer: 'below'
    }],
    annotations: [{
      x: (ini + fim) / 2, y: 1, xref: 'x', yref: 'paper', yanchor: 'bottom', showarrow: false,
      text: 'Em revisão', font: { size: 10, color: '#64748B' }
    }]
  };
}

function layoutBase(extra) {
  return Object.assign({
    font: { family: FONT_FAMILY },
    margin: { l: 50, r: 20, t: 30, b: 60 },
    legend: { orientation: 'h', x: 0, y: 1.14 },
    paper_bgcolor: 'transparent',
    plot_bgcolor: 'transparent'
  }, extra);
}

// ---------------------------------------------------------------------------
// Inicialização
// ---------------------------------------------------------------------------
function inicializar() {
  document.getElementById("loading-spinner").style.display = "none";
  document.getElementById("conteudo-painel").style.display = "block";

  const m = DADOS.meta;
  ANO = String(m.ano_vigente);
  setTxt("meta-data-atualizacao", m.data_atualizacao);
  setTxt("meta-semana-vigente", `SE ${m.max_semana_vigente} / ${m.ano_vigente}`);
  setTxt("meta-data-extracao", m.data_extracao);
  setTxt("canal-ano", m.ano_vigente);
  setTxt("ranking-ano", m.ano_vigente);
  setTxt("qualidade-ano", m.ano_vigente);
  setTxt("canal-subtitulo",
    `Casos prováveis de residentes por SE de início dos sintomas | Referência: ${m.canal_anos_base.join(", ")} | ` +
    `Limite superior: média + ${fmt(m.canal_multiplicador_dp, 2)} × DP`);

  const ul = document.getElementById("meta-notas");
  if (ul) (m.notas || []).forEach(n => { const li = document.createElement("li"); li.textContent = n; ul.appendChild(li); });

  const sel = document.getElementById("select-ano");
  sel.innerHTML = "";
  DADOS.anos_disponiveis.forEach(a => {
    const opt = document.createElement("option");
    opt.value = a;
    opt.textContent = ehAnoVigente(a) ? `${a} (ano vigente, até SE ${m.max_semana_vigente})` : a;
    if (ehAnoVigente(a)) opt.selected = true;
    sel.appendChild(opt);
  });
  sel.addEventListener("change", e => { ANO = e.target.value; atualizarAno(ANO); });

  document.querySelectorAll('button[data-bs-toggle="tab"]').forEach(btn => {
    btn.addEventListener('shown.bs.tab', e => {
      const alvo = e.target.getAttribute('data-bs-target');
      const graficos = {
        '#tab-visao': ['plot-semanal'], '#tab-canal': ['plot-canal'],
        '#tab-sociodemo': ['plot-piramide', 'plot-raca'], '#tab-rede': ['plot-criterio', 'plot-gravidade']
      };
      (graficos[alvo] || []).forEach(id => Plotly.Plots.resize(id));
      if (alvo === '#tab-espacial' && MAPA) setTimeout(() => MAPA.invalidateSize(), 50);
    });
  });

  const busca = document.getElementById("busca-bairro");
  if (busca) busca.addEventListener("input", e => {
    const termo = e.target.value.toLowerCase();
    document.querySelectorAll("#tbody-bairros tr").forEach(tr => {
      tr.style.display = tr.children[1].textContent.toLowerCase().includes(termo) ? "" : "none";
    });
  });

  inicializarMapa();
  renderizarRanking();
  renderizarQualidade();
  renderizarCanal();
  atualizarAno(ANO);
}

function atualizarAno(ano) {
  const k = DADOS.kpis[ano] || {};
  setTxt("kpi-notificados", fmt(k.notificados));
  setTxt("kpi-provaveis", fmt(k.provaveis));
  setTxt("kpi-confirmados", fmt(k.confirmados));
  setTxt("kpi-gravidade", `Sinais de alarme: ${fmt(k.sinais_alarme)} • Graves: ${fmt(k.grave)}`);
  setTxt("kpi-descartados", fmt(k.descartados));
  setTxt("kpi-investigacao", fmt(k.investigacao));
  setTxt("kpi-inconclusivos", `Inconclusivos: ${fmt(k.inconclusivos)}`);
  setTxt("kpi-incidencia", fmt(k.incidencia, 1));
  setTxt("kpi-obitos", fmt(k.obitos));
  let sub = `Letalidade: ${fmt(k.letalidade, 2)}%`;
  if (k.obitos_investigacao > 0) sub += ` • ${fmt(k.obitos_investigacao)} em investigação`;
  setTxt("kpi-letalidade", sub);

  setTxt("meta-pop-ano", ano);
  setTxt("meta-populacao", k.populacao ? `${fmt(k.populacao)} hab.` : "–");
  setTxt("meta-nao-residentes", k.nao_residentes
    ? `Em ${ano}, ${fmt(k.nao_residentes)} notificações de residentes de outros municípios ficaram fora dos indicadores.` : "");
  setTxt("mapa-ano", ano);

  renderizarSemanal(ano);
  renderizarPiramide(ano);
  renderizarPizza('plot-raca', (DADOS.raca_cor[ano] || []), 'raca',
    ['#1E3A8A', '#3B82F6', '#F59E0B', '#10B981', '#8B5CF6', '#94A3B8']);
  renderizarPizza('plot-criterio', (DADOS.criterio[ano] || []), 'criterio', ['#3B82F6', '#10B981', '#CBD5E1']);
  renderizarPizza('plot-gravidade', (DADOS.gravidade[ano] || []), 'gravidade', ['#93C5FD', '#F59E0B', '#DC2626']);
  atualizarMapa(ano);
  renderizarTabelaBairros(ano);
}

// ---------------------------------------------------------------------------
// Curva semanal
// ---------------------------------------------------------------------------
function renderizarSemanal(ano) {
  const d = DADOS.serie_semanal[ano] || [];
  const x = d.map(s => s.semana);
  const hover = d.map(s => `SE ${s.semana} (início ${s.inicio})`);
  const traces = [
    { x, y: d.map(s => s.provaveis), name: 'Casos prováveis', type: 'bar', marker: { color: COR_PROVAVEL },
      customdata: hover, hovertemplate: '%{customdata}<br>Prováveis: %{y}<extra></extra>' },
    { x, y: d.map(s => s.confirmados), name: 'Confirmados', type: 'bar', marker: { color: COR_CONFIRMADO },
      customdata: hover, hovertemplate: '%{customdata}<br>Confirmados: %{y}<extra></extra>' }
  ];
  const rev = formasRevisao(ano);
  Plotly.react('plot-semanal', traces, layoutBase({
    barmode: 'group',
    shapes: rev.shapes, annotations: rev.annotations,
    xaxis: { title: 'Semana epidemiológica de início dos sintomas', dtick: 2, showgrid: false },
    yaxis: { title: 'Casos', gridcolor: '#F1F5F9', rangemode: 'tozero' },
    hovermode: 'x unified'
  }), PLOTLY_CONFIG);
}

// ---------------------------------------------------------------------------
// Canal endêmico (ano vigente)
// ---------------------------------------------------------------------------
function renderizarCanal() {
  const c = DADOS.canal_endemico || [];
  const x = c.map(s => s.semana);
  const cores = c.map(s => (s.observado !== null && s.observado > s.limite_sup) ? '#DC2626' : '#2563EB');
  const traces = [
    { x, y: c.map(s => s.observado), name: `Prováveis ${DADOS.meta.ano_vigente}`, type: 'bar', marker: { color: cores },
      hovertemplate: 'SE %{x}: %{y} casos<extra></extra>' },
    { x, y: c.map(s => s.limite_sup), name: 'Limite superior (alerta)', type: 'scatter', mode: 'lines',
      line: { color: '#DC2626', width: 2 }, hovertemplate: 'Limite superior: %{y}<extra></extra>' },
    { x, y: c.map(s => s.media), name: 'Média histórica', type: 'scatter', mode: 'lines',
      line: { color: '#1E3A8A', width: 2, dash: 'dash' }, hovertemplate: 'Média: %{y}<extra></extra>' },
    { x, y: c.map(s => s.limite_inf), name: 'Limite inferior', type: 'scatter', mode: 'lines',
      line: { color: '#10B981', width: 1.5, dash: 'dot' }, hovertemplate: 'Limite inferior: %{y}<extra></extra>' }
  ];
  const rev = formasRevisao(DADOS.meta.ano_vigente);
  Plotly.react('plot-canal', traces, layoutBase({
    shapes: rev.shapes, annotations: rev.annotations,
    legend: { orientation: 'h', x: 0, y: 1.16 },
    xaxis: { title: `Semana epidemiológica de início dos sintomas (${DADOS.meta.ano_vigente})`, dtick: 2, showgrid: false },
    yaxis: { title: 'Casos prováveis', gridcolor: '#F1F5F9', rangemode: 'tozero' },
    hovermode: 'x unified'
  }), PLOTLY_CONFIG);
}

// ---------------------------------------------------------------------------
// Pirâmide etária e gráficos de rosca
// ---------------------------------------------------------------------------
function renderizarPiramide(ano) {
  const d = DADOS.piramide[ano] || [];
  const faixas = d.map(f => f.faixa);
  const masc = d.map(f => f.Masculino || 0);
  const fem = d.map(f => f.Feminino || 0);
  const max = Math.max(1, ...masc, ...fem) * 1.15;
  const ticks = [-max, -max / 2, 0, max / 2, max].map(Math.round);
  Plotly.react('plot-piramide', [
    { y: faixas, x: masc.map(v => -v), customdata: masc, name: 'Masculino', type: 'bar', orientation: 'h',
      marker: { color: '#1E3A8A' }, hovertemplate: '%{y}: %{customdata} (masc.)<extra></extra>' },
    { y: faixas, x: fem, customdata: fem, name: 'Feminino', type: 'bar', orientation: 'h',
      marker: { color: '#EC4899' }, hovertemplate: '%{y}: %{customdata} (fem.)<extra></extra>' }
  ], layoutBase({
    barmode: 'relative', margin: { l: 60, r: 20, t: 30, b: 50 },
    legend: { orientation: 'h', x: 0.3, y: 1.12 },
    xaxis: { title: 'Casos prováveis', range: [-max, max], tickvals: ticks, ticktext: ticks.map(v => fmt(Math.abs(v))), gridcolor: '#F1F5F9' },
    yaxis: { title: 'Faixa etária (anos)' }
  }), PLOTLY_CONFIG);
}

function renderizarPizza(id, dados, campo, cores) {
  if (!document.getElementById(id)) return;
  Plotly.react(id, [{
    labels: dados.map(d => d[campo]), values: dados.map(d => d.total),
    type: 'pie', hole: 0.45, marker: { colors: cores }, textinfo: 'percent', hoverinfo: 'label+value+percent', sort: false
  }], layoutBase({ margin: { l: 20, r: 20, t: 20, b: 20 }, legend: { orientation: 'v', x: 1, y: 0.5 } }), PLOTLY_CONFIG);
}

// ---------------------------------------------------------------------------
// Mapa e tabela de bairros (casos prováveis do ano selecionado)
// ---------------------------------------------------------------------------
const FAIXAS_MAPA = [
  { min: 50, cor: "#7F1D1D", rotulo: "50 ou mais" },
  { min: 25, cor: "#DC2626", rotulo: "25 a 49" },
  { min: 10, cor: "#F97316", rotulo: "10 a 24" },
  { min: 5,  cor: "#FBBF24", rotulo: "5 a 9" },
  { min: 1,  cor: "#93C5FD", rotulo: "1 a 4" },
  { min: 0,  cor: "#E2E8F0", rotulo: "Nenhum" }
];
const corCasos = (n) => FAIXAS_MAPA.find(f => n >= f.min).cor;
const normalizar = (s) => (s || "").normalize("NFD").replace(/[\u0300-\u036f]/g, "").toUpperCase().trim();

function inicializarMapa() {
  if (!document.getElementById("mapa-belem")) return;
  MAPA = L.map("mapa-belem", { zoomControl: true, scrollWheelZoom: true }).setView([-1.42, -48.47], 11);
  L.tileLayer("https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png", {
    maxZoom: 18, attribution: "&copy; OpenStreetMap &copy; CARTO"
  }).addTo(MAPA);
  LEGENDA = L.control({ position: "bottomright" });
  LEGENDA.onAdd = () => {
    const div = L.DomUtil.create("div", "bg-white p-2 rounded shadow-sm small");
    div.innerHTML = "<b>Casos prováveis</b><br>" + FAIXAS_MAPA.map(f =>
      `<i style="display:inline-block;width:12px;height:12px;background:${f.cor};margin-right:4px;"></i>${f.rotulo}`).join("<br>");
    return div;
  };
  LEGENDA.addTo(MAPA);
}

function atualizarMapa(ano) {
  if (!MAPA || !GEOJSON_BAIRROS) return;
  if (CAMADA) MAPA.removeLayer(CAMADA);
  const porBairro = {};
  (DADOS.bairros[ano] || []).forEach(b => { porBairro[normalizar(b.bairro)] = b; });
  CAMADA = L.geoJson(GEOJSON_BAIRROS, {
    style: f => {
      const b = porBairro[normalizar(f.properties.nm_bairro)];
      return { fillColor: corCasos(b ? b.provaveis : 0), weight: 1.2, opacity: 1, color: "#ffffff", fillOpacity: 0.8 };
    },
    onEachFeature: (f, layer) => {
      const b = porBairro[normalizar(f.properties.nm_bairro)] || { provaveis: 0, notificados: 0, incidencia: null };
      const div = document.createElement("div");
      const titulo = document.createElement("b");
      titulo.textContent = f.properties.nm_bairro || "Bairro";
      div.appendChild(titulo);
      div.insertAdjacentHTML("beforeend",
        `<br>Casos prováveis: <b>${fmt(b.provaveis)}</b><br>Notificados: ${fmt(b.notificados)}` +
        `<br>Incidência: ${fmt(b.incidencia, 1)} /100 mil hab.`);
      layer.bindTooltip(div, { sticky: true });
    }
  }).addTo(MAPA);
}

function renderizarTabelaBairros(ano) {
  const tbody = document.getElementById("tbody-bairros");
  if (!tbody) return;
  tbody.innerHTML = "";
  (DADOS.bairros[ano] || []).forEach((b, i) => {
    const tr = document.createElement("tr");
    celula(tr, i + 1, "text-muted small");
    celula(tr, b.bairro, "fw-semibold");
    celula(tr, fmt(b.provaveis), "text-end fw-bold text-primary");
    celula(tr, fmt(b.incidencia, 1), "text-end text-muted");
    tbody.appendChild(tr);
  });
  const nm = (DADOS.bairros_nao_mapeados || {})[ano];
  setTxt("bairros-nao-mapeados", nm && nm.provaveis > 0
    ? `${fmt(nm.provaveis)} caso(s) provável(is) sem bairro reconhecido não aparecem no mapa.` : "");
  const busca = document.getElementById("busca-bairro");
  if (busca && busca.value) busca.dispatchEvent(new Event("input"));
}

// ---------------------------------------------------------------------------
// Rede notificadora e qualidade (ano vigente)
// ---------------------------------------------------------------------------
function renderizarRanking() {
  const tbody = document.getElementById("tbody-unidades");
  if (!tbody) return;
  tbody.innerHTML = "";
  (DADOS.ranking_unidades || []).forEach((u, i) => {
    const tr = document.createElement("tr");
    celula(tr, `${i + 1}º`, "text-muted small");
    celula(tr, u.unidade, "fw-semibold");
    celula(tr, fmt(u.total), "text-end fw-bold text-primary");
    tbody.appendChild(tr);
  });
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
    celula(tr, rot, "small");
    celula(tr, val, "text-end fw-bold small");
    tbody.appendChild(tr);
  });
}
