/* ==========================================================================
   Aba "Informe Semanal" — infográfico gerado automaticamente a partir de
   dados_dengue_publico.json (só dados agregados). Cada atualização dos dados
   do painel atualiza o informe sozinho.
   ========================================================================== */
(function () {
  "use strict";
  const URL_HTML2CANVAS = "https://cdn.jsdelivr.net/npm/html2canvas@1.4.1/dist/html2canvas.min.js";
  const MIN_CASOS_BAIRRO = 10; // evita taxas altas em bairros muito pequenos
  // Acesso da equipe (editar e baixar): guarda só a derivação PBKDF2-SHA256 da senha
  // (sal aleatório, 600.000 iterações), nunca a senha. Para trocar a senha, gere novos
  // SENHA_SAL e SENHA_HASH com o script trocar_senha_informe.py e substitua os valores.
  // Observação: o site é estático e público; a senha impede o acesso casual, não é segurança forte.
  const SENHA_SAL = "9851ada8ec037d801b7deec7c6b3732e";
  const SENHA_ITERACOES = 600000;
  const SENHA_HASH = "e56c157bb8913f51342f2126a6e20f3ccd373b3169e5801adbd9bcd158983c11";
  const CHAVE_SESSAO = "painel-dengue:informe-liberado";

  const f0 = n => (n === null || n === undefined || isNaN(n)) ? "–" : Number(n).toLocaleString("pt-BR", { maximumFractionDigits: 0 });
  const f1 = n => (n === null || n === undefined || isNaN(n)) ? "–" : Number(n).toLocaleString("pt-BR", { minimumFractionDigits: 1, maximumFractionDigits: 1 });
  const esc = s => String(s ?? "").replace(/[&<>"']/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
  const soma = (serie, campo, ate, de = 1) => (serie || []).filter(s => s.semana >= de && s.semana <= ate).reduce((a, s) => a + (s[campo] || 0), 0);
  const f2 = n => (n === null || n === undefined || isNaN(n)) ? "–" : Number(n).toLocaleString("pt-BR", { minimumFractionDigits: 2, maximumFractionDigits: 2 });
  const pct = (a, b) => b > 0 ? ((a - b) / b) * 100 : null;

  // ---------------------------------------------------------------- cálculo
  function calcular(D) {
    const m = D.meta, ano = String(m.ano_vigente);
    const se = m.max_semana_vigente;
    const [revIni, revFim] = m.semanas_em_revisao || [se + 1, se];
    const seFechada = Math.max(1, revIni - 1);          // última semana consolidada
    const k = D.kpis[ano] || {};
    const serie = D.serie_semanal[ano] || [];
    const serieAnt = D.serie_semanal[String(m.ano_vigente - 1)] || [];

    // Canal endêmico na última semana consolidada
    const canal = (D.canal_endemico || []).find(c => c.semana === seFechada) || null;
    let zona = { nome: "Sem referência", cor: "#4A5872", tinta: "#FFFFFF", txt: "Canal endêmico indisponível." };
    if (canal) {
      const o = canal.observado, sup = canal.limite_sup, med = canal.media, inf = canal.limite_inf;
      if (o > sup) zona = { nome: "Zona de epidemia", cor: "#B91C1C", tinta: "#FFFFFF" };
      else if (o > med) zona = { nome: "Zona de alerta", cor: "#F2B705", tinta: "#13213B" };
      else if (o >= inf && o > 0) zona = { nome: "Zona de segurança", cor: "#1F7A4D", tinta: "#FFFFFF" };
      else zona = { nome: "Zona de sucesso", cor: "#0E5C3A", tinta: "#FFFFFF" };
      zona.txt = `SE ${seFechada}: ${f0(o)} casos prováveis. Média esperada ${f1(med)}; limite superior ${f1(sup)}.`;
    }
    const semanasAcima = (D.canal_endemico || []).filter(c => c.semana <= seFechada && c.observado > c.limite_sup).length;

    // Comparações (só semanas consolidadas)
    const acum = soma(serie, "provaveis", seFechada);
    const acumAnt = soma(serieAnt, "provaveis", seFechada);
    const ult4 = soma(serie, "provaveis", seFechada, seFechada - 3);
    const ant4 = soma(serie, "provaveis", seFechada - 4, seFechada - 7);

    // Bairros
    const bairros = (D.bairros[ano] || []).filter(b => (b.provaveis || 0) >= MIN_CASOS_BAIRRO)
      .sort((a, b) => (b.incidencia || 0) - (a.incidencia || 0)).slice(0, 5);
    const bairrosCom = (D.bairros[ano] || []).filter(b => (b.provaveis || 0) > 0).length;
    const bairrosTot = (D.bairros[ano] || []).length;

    // Sorotipos (só os identificados)
    const soro = (D.sorotipo[ano] || []).filter(s => /^DENV/i.test(s.sorotipo)).sort((a, b) => b.total - a.total);
    const soroTot = soro.reduce((a, s) => a + s.total, 0);

    // Destaques automáticos
    const d = [];
    d.push({ c: "inf-neutro", t: `${f0(k.provaveis)} casos prováveis de dengue em ${ano} até a SE ${se} (incidência de ${f1(k.incidencia)} por 100 mil habitantes).` });
    const var4 = pct(ult4, ant4);
    if (var4 !== null) {
      const sobe = var4 > 10, desce = var4 < -10;
      d.push({ c: sobe ? "inf-alerta" : (desce ? "inf-bom" : "inf-neutro"),
        t: `Últimas 4 semanas consolidadas (SE ${seFechada - 3} a ${seFechada}): ${f0(ult4)} casos, ${sobe ? `aumento de ${f0(var4)}%` : (desce ? `redução de ${f0(-var4)}%` : `estabilidade (variação de ${var4 >= 0 ? "+" : ""}${f0(var4)}%)`)} em relação às 4 semanas anteriores.` });
    }
    const varAno = pct(acum, acumAnt);
    if (varAno !== null) {
      d.push({ c: varAno > 0 ? "inf-alerta" : "inf-bom",
        t: `Até a SE ${seFechada}, ${f0(acum)} casos prováveis: ${f0(Math.abs(varAno))}% ${varAno > 0 ? "a mais" : "a menos"} que no mesmo período de ${m.ano_vigente - 1} (${f0(acumAnt)}).` });
    }
    if (canal) d.push({ c: semanasAcima > 0 ? "inf-alerta" : "inf-bom",
      t: semanasAcima > 0 ? `${semanasAcima} semana(s) do ano acima do limite superior do canal endêmico.` : "Nenhuma semana do ano acima do limite superior do canal endêmico." });
    d.push({ c: (k.grave || 0) + (k.obitos || 0) > 0 ? "inf-alerta" : "inf-neutro",
      t: `${f0(k.sinais_alarme)} casos com sinais de alarme, ${f0(k.grave)} graves e ${f0(k.obitos)} óbito(s) por dengue (letalidade de ${f2(k.letalidade)}%).` });
    if (soroTot > 0) d.push({ c: "inf-neutro", t: `Sorotipo predominante: ${soro[0].sorotipo} (${f0(soro[0].total / soroTot * 100)}% das ${f0(soroTot)} amostras com sorotipo identificado).` });
    d.push({ c: "inf-neutro", t: `${bairrosCom} de ${bairrosTot} bairros com casos prováveis no ano.` });

    return { m, ano, se, seFechada, revIni, revFim, k, serie, zona, bairros, destaques: d };
  }

  // Ícones dos contatos (SVG embutido, para sair também na imagem e no PDF)
  const ICONE_AMBULANCIA = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 64 48" width="64" height="48" aria-hidden="true"><rect x="18" y="3" width="10" height="6" rx="2" fill="#F07A2E"/><path d="M5 9h35v29H5a3 3 0 0 1-3-3V12a3 3 0 0 1 3-3z" fill="#FFFFFF" stroke="#0A2351" stroke-width="2.5"/><path d="M40 16h10l10 11v11H40z" fill="#FFFFFF" stroke="#0A2351" stroke-width="2.5" stroke-linejoin="round"/><path d="M44 20h5l6 7H44z" fill="#9DB3D9"/><rect x="3.2" y="31" width="55.6" height="3.6" fill="#F07A2E"/><path d="M18.5 13h5v4.5H28v5h-4.5V27h-5v-4.5H14v-5h4.5z" fill="#B91C1C"/><circle cx="15" cy="39" r="6" fill="#0A2351"/><circle cx="15" cy="39" r="2.4" fill="#FFFFFF"/><circle cx="48" cy="39" r="6" fill="#0A2351"/><circle cx="48" cy="39" r="2.4" fill="#FFFFFF"/></svg>';
  const ICONE_MOSQUITO = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 64 64" width="56" height="56" aria-hidden="true"><g fill="none" stroke="#0A2351" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M29 22L17 17L9 5"/><path d="M35 22L47 17L55 5"/><path d="M29 26L14 27L4 37"/><path d="M35 26L50 27L60 37"/><path d="M29 29L18 43L15 60"/><path d="M35 29L46 43L49 60"/><path d="M32 12V2"/><path d="M30.5 13L25 6"/><path d="M33.5 13L39 6"/></g><ellipse cx="21" cy="37" rx="4.8" ry="14" transform="rotate(38 21 37)" fill="#9DB3D9" stroke="#1F4FA3" stroke-width="1.2"/><ellipse cx="43" cy="37" rx="4.8" ry="14" transform="rotate(-38 43 37)" fill="#9DB3D9" stroke="#1F4FA3" stroke-width="1.2"/><ellipse cx="32" cy="43" rx="4.2" ry="14" fill="#0A2351"/><path d="M28.4 37h7.2M28 42h8M28.3 47h7.4M29.4 52h5.2" stroke="#FFFFFF" stroke-width="1.8"/><ellipse cx="32" cy="24" rx="6" ry="7.5" fill="#0A2351"/><path d="M29.5 20v7M34.5 20v7" stroke="#FFFFFF" stroke-width="1.4" stroke-linecap="round"/><circle cx="32" cy="14" r="4" fill="#0A2351"/></svg>';

  // ---------------------------------------------------------------- montagem
  function montar(D) {
    const r = calcular(D);
    const ult = r.serie.filter(s => s.semana > r.se - 12 && s.semana <= r.se);
    const maxV = Math.max(1, ...ult.map(s => s.provaveis || 0));
    const barras = ult.map(s => {
      const rev = s.semana >= r.revIni && s.semana <= r.revFim;
      const h = Math.round((s.provaveis || 0) / maxV * 100);
      return `<div class="inf-barra-col"><div class="inf-barra-val">${f0(s.provaveis)}</div>` +
        `<div class="inf-barra-ret${rev ? " inf-rev" : ""}" style="height:${h}%"></div><div class="inf-barra-se">${s.semana}</div></div>`;
    }).join("");
    const bairros = r.bairros.map((b, i) =>
      `<tr><td class="inf-pos">${i + 1}º</td><td>${esc(b.bairro)} <small>(${f0(b.provaveis)} casos)</small></td><td class="inf-num">${f1(b.incidencia)}</td></tr>`).join("")
      || `<tr><td>Nenhum bairro com ${MIN_CASOS_BAIRRO} casos ou mais.</td></tr>`;
    const dest = r.destaques.map(x => `<li class="${x.c}">${esc(x.t)}</li>`).join("");

    return `
<div id="informe-card">
  <div class="inf-cabeca">
    <img class="inf-logo-cievs" src="img/logo_cievs_belem_branca.png" alt="CIEVS Belém">
    <img class="inf-logo-pmb" src="img/logo_prefeitura_belem.png" alt="Prefeitura de Belém">
  </div>
  <div class="inf-faixa"><span></span><span></span><span></span></div>
  <div class="inf-corpo">
    <div class="inf-sobretitulo">Informe epidemiológico semanal · SE ${r.se}/${r.ano}</div>
    <h1 class="inf-titulo">Dengue em Belém</h1>
    <p class="inf-sub">Residentes em Belém · dados do SINAN até ${esc(r.m.data_extracao)}</p>

    <div class="inf-linha inf-l2">
      <div class="inf-caixa inf-status" style="background:${r.zona.cor};color:${r.zona.tinta}">
        <div class="inf-rotulo">Canal endêmico · SE ${r.seFechada}</div>
        <div class="inf-status-nome">${esc(r.zona.nome)}</div>
        <div class="inf-status-txt">${esc(r.zona.txt)}</div>
      </div>
      <div class="inf-caixa">
        <div class="inf-rotulo">Casos prováveis em ${r.ano}</div>
        <div class="inf-grande">${f0(r.k.provaveis)}</div>
        <div class="inf-nota">Incidência: <b>${f1(r.k.incidencia)}</b> por 100 mil hab. · ${f0(r.k.notificados)} notificações</div>
      </div>
    </div>

    <div class="inf-linha inf-l4">
      <div class="inf-caixa inf-kpi"><div class="inf-rotulo">Confirmados</div><div class="inf-kpi-num">${f0(r.k.confirmados)}</div><div class="inf-kpi-det">${f0(r.k.investigacao)} em investigação</div></div>
      <div class="inf-caixa inf-kpi"><div class="inf-rotulo">Sinais de alarme</div><div class="inf-kpi-num inf-cor-alerta">${f0(r.k.sinais_alarme)}</div><div class="inf-kpi-det">${f0(r.k.grave)} dengue grave</div></div>
      <div class="inf-caixa inf-kpi"><div class="inf-rotulo">Hospitalizados</div><div class="inf-kpi-num">${f0(r.k.hospitalizados)}</div><div class="inf-kpi-det">entre os notificados</div></div>
      <div class="inf-caixa inf-kpi"><div class="inf-rotulo">Óbitos</div><div class="inf-kpi-num inf-cor-obito">${f0(r.k.obitos)}</div><div class="inf-kpi-det">letalidade ${f2(r.k.letalidade)}% · ${f0(r.k.obitos_investigacao)} em investigação</div></div>
    </div>

    <div class="inf-linha"><div class="inf-caixa">
      <div class="inf-rotulo">Destaques da semana</div>
      <ul class="inf-lista" data-editavel="destaques">${dest}</ul>
    </div></div>

    <div class="inf-linha inf-l2">
      <div class="inf-caixa">
        <div class="inf-rotulo">Casos prováveis por semana</div>
        <div class="inf-grafico">${barras}</div>
        <div class="inf-legenda">Últimas 12 semanas epidemiológicas (início dos sintomas). Barras claras: semanas ${r.revIni} a ${r.revFim}, ainda em revisão.</div>
      </div>
      <div class="inf-caixa">
        <div class="inf-rotulo">Maior incidência por bairro</div>
        <table class="inf-bairros">${bairros}</table>
        <div class="inf-legenda">Por 100 mil hab., bairros com ${MIN_CASOS_BAIRRO} casos prováveis ou mais em ${r.ano}.</div>
      </div>
    </div>

    <div class="inf-linha"><div class="inf-caixa">
      <div class="inf-rotulo">Orientações para a população</div>
      <ul class="inf-lista inf-orient" data-editavel="orientacoes">
        <li>Elimine água parada: vasos, pneus, garrafas, calhas e caixas d'água destampadas</li>
        <li>Febre com dor no corpo, atrás dos olhos ou manchas: procure a unidade de saúde</li>
        <li>Não se automedique: evite AAS e anti-inflamatórios; beba bastante líquido</li>
        <li>Sinais de alarme (dor na barriga, vômitos, sangramentos): procure atendimento imediato</li>
      </ul>
    </div></div>

    <div class="inf-caixa inf-contatos">
      <div class="inf-rotulo" style="width:100%;margin-bottom:0">Contatos de emergência</div>
      <div class="inf-contato">${ICONE_AMBULANCIA}<b>192</b><span>SAMU</span></div>
      <div class="inf-contato">${ICONE_MOSQUITO}<b>(91) 98402-0894</b><span>Disk Endemias</span></div>
    </div>
  </div>
  <div class="inf-rodape">
    <b>CIEVS Belém · Secretaria Municipal de Saúde (SESMA)</b>
    <span>Informe SE ${r.se}/${r.ano} · gerado em ${esc(r.m.data_atualizacao)} · Fonte: SINAN, dados preliminares</span>
  </div>
</div>`;
  }

  // ---------------------------------------------------------------- aba
  function criarAba() {
    const tabs = document.getElementById("painelTab");
    const conteudo = document.querySelector(".tab-content");
    if (!tabs || !conteudo || document.getElementById("tab-informe")) return;
    const li = document.createElement("li");
    li.className = "nav-item"; li.setAttribute("role", "presentation");
    li.innerHTML = `<button class="nav-link" data-bs-toggle="tab" data-bs-target="#tab-informe" type="button" role="tab"><i class="bi bi-newspaper me-1"></i> Informe Semanal</button>`;
    tabs.appendChild(li);
    const pane = document.createElement("div");
    pane.className = "tab-pane fade"; pane.id = "tab-informe";  pane.setAttribute("role", "tabpanel");
    pane.innerHTML = `
      <div class="inf-acesso" id="inf-acesso">
        <span id="inf-acesso-status"><i class="bi bi-lock-fill me-1"></i> Versão pública (somente leitura)</span>
        <button class="btn btn-sm btn-outline-secondary" id="inf-acesso-abrir" type="button"><i class="bi bi-key-fill me-1"></i> Acesso da equipe CIEVS (editar e baixar)</button>
        <form id="inf-form-senha" autocomplete="off" style="display:none">
          <input type="password" id="inf-senha" class="form-control form-control-sm" placeholder="Senha da equipe" aria-label="Senha" required>
          <button type="submit" class="btn btn-sm btn-primary fw-bold">Entrar</button>
          <span id="inf-senha-erro" class="inf-senha-erro" role="alert"></span>
        </form>
      </div>
      <div id="inf-protegido">
      <div class="btn-group mb-3" role="group" aria-label="Tipo de documento">
        <input type="radio" class="btn-check" name="inf-tipo" id="inf-tipo-informe" value="informe" checked>
        <label class="btn btn-outline-primary fw-bold" for="inf-tipo-informe"><i class="bi bi-image me-1"></i> Informe semanal (infográfico)</label>
        <input type="radio" class="btn-check" name="inf-tipo" id="inf-tipo-boletim" value="boletim">
        <label class="btn btn-outline-primary fw-bold" for="inf-tipo-boletim"><i class="bi bi-journal-text me-1"></i> Boletim epidemiológico (completo)</label>
      </div>
      <div id="inf-area-informe">
        <div class="inf-barra">
          <button class="btn btn-primary fw-bold inf-so-edicao" id="inf-png"><i class="bi bi-download me-1"></i> Baixar imagem (WhatsApp)</button>
          <button class="btn btn-outline-primary fw-bold inf-so-edicao" id="inf-pdf"><i class="bi bi-file-earmark-pdf me-1"></i> Imprimir / PDF</button>
          <button class="btn btn-outline-secondary inf-so-edicao" id="inf-restaurar" title="Desfaz as edições e volta ao texto gerado pelos dados"><i class="bi bi-arrow-counterclockwise me-1"></i> Restaurar textos automáticos</button>
          <span class="inf-dica inf-so-edicao">Clique nos textos com borda tracejada (destaques e orientações) para editar antes de baixar.</span>
        </div>
        <div class="inf-palco"><div class="inf-escala" id="inf-escala"></div></div>
      </div>
      <div id="inf-area-boletim" style="display:none">
        <div class="inf-barra">
          <button class="btn btn-primary fw-bold inf-so-edicao" id="bol-pdf"><i class="bi bi-file-earmark-pdf me-1"></i> Imprimir / Salvar PDF</button>
          <button class="btn btn-outline-secondary inf-so-edicao" id="bol-restaurar" title="Desfaz as edições e volta ao texto gerado pelos dados"><i class="bi bi-arrow-counterclockwise me-1"></i> Restaurar textos automáticos</button>
          <span class="inf-dica inf-so-edicao">Clique nos textos com borda tracejada para editar antes de imprimir. As tabelas e o gráfico vêm dos dados.</span>
        </div>
        <div class="inf-palco-bol"><div id="bol-escala"></div></div>
      </div>
      </div>`;
    conteudo.appendChild(pane);
    document.getElementById("inf-acesso-abrir").addEventListener("click", () => {
      document.getElementById("inf-acesso-abrir").style.display = "none";
      document.getElementById("inf-form-senha").style.display = "flex";
      document.getElementById("inf-senha").focus();
    });
    document.getElementById("inf-form-senha").addEventListener("submit", async e => {
      e.preventDefault();
      const campo = document.getElementById("inf-senha");
      const ok = await conferirSenha(campo.value);
      campo.value = "";
      if (ok) { try { sessionStorage.setItem(CHAVE_SESSAO, SENHA_HASH); } catch (err) { /* sem armazenamento */ } liberar(); }
      else document.getElementById("inf-senha-erro").textContent = "Senha incorreta.";
    });
    let liberado = false;
    try { liberado = sessionStorage.getItem(CHAVE_SESSAO) === SENHA_HASH; } catch (err) { /* sem armazenamento */ }
    if (liberado) liberar();
    li.querySelector("button").addEventListener("shown.bs.tab", ajustarEscala);
    window.addEventListener("resize", ajustarEscala);
    document.getElementById("inf-png").addEventListener("click", baixarPNG);
    document.getElementById("inf-pdf").addEventListener("click", imprimirPDF);
    document.getElementById("bol-pdf").addEventListener("click", imprimirBoletim);
    document.getElementById("inf-restaurar").addEventListener("click", () => { limparEdicoes("informe"); montarInforme(window.DADOS_INFORME); });
    document.getElementById("bol-restaurar").addEventListener("click", () => { limparEdicoes("boletim"); montarBoletim(window.DADOS_INFORME); });
    pane.querySelectorAll('input[name="inf-tipo"]').forEach(r => r.addEventListener("change", e => {
      const bol = e.target.value === "boletim";
      document.getElementById("inf-area-informe").style.display = bol ? "none" : "";
      document.getElementById("inf-area-boletim").style.display = bol ? "" : "none";
      if (!bol) ajustarEscala();
    }));
    if (window.BoletimDengue && !document.getElementById("bol-css")) {
      const st = document.createElement("style"); st.id = "bol-css"; st.textContent = window.BoletimDengue.CSS;
      document.head.appendChild(st);
    }
  }

  function imprimirBoletim() {
    if (!EDICAO) return;
    const doc = document.querySelector("#bol-escala .bol-doc");
    if (!doc) return;
    const w = window.open("", "_blank");
    if (!w) { alertar("Permita janelas pop-up para imprimir o boletim."); return; }
    const m = window.DADOS_INFORME.meta;
    w.document.title = `boletim_dengue_belem_SE${String(m.max_semana_vigente).padStart(2, "0")}_${m.ano_vigente}`;
    const base = w.document.createElement("base"); base.href = document.baseURI; w.document.head.appendChild(base);
    const st = w.document.createElement("style");
    st.textContent = "@page{size:A4 portrait;margin:10mm}body{margin:0;background:#fff;-webkit-print-color-adjust:exact;print-color-adjust:exact}" + window.BoletimDengue.CSS;
    w.document.head.appendChild(st);
    w.document.body.innerHTML = doc.outerHTML;
    const img = w.document.querySelector("img");
    const imprimir = () => setTimeout(() => w.print(), 300);
    if (img && !img.complete) { img.onload = imprimir; img.onerror = imprimir; } else imprimir();
  }

  async function conferirSenha(senha) {
    if (!senha || !window.crypto || !crypto.subtle) return false;
    const chave = await crypto.subtle.importKey("raw", new TextEncoder().encode(senha), "PBKDF2", false, ["deriveBits"]);
    const sal = new Uint8Array(SENHA_SAL.match(/../g).map(h => parseInt(h, 16)));
    const bits = await crypto.subtle.deriveBits({ name: "PBKDF2", hash: "SHA-256", salt: sal, iterations: SENHA_ITERACOES }, chave, 256);
    const hex = [...new Uint8Array(bits)].map(b => b.toString(16).padStart(2, "0")).join("");
    return hex === SENHA_HASH;
  }
  // Libera o modo de edição (a aba em si é pública, só leitura)
  let EDICAO = false;
  function liberar() {
    EDICAO = true;
    document.getElementById("tab-informe").classList.add("inf-editando");
    document.getElementById("inf-form-senha").style.display = "none";
    document.getElementById("inf-acesso-abrir").style.display = "none";
    const st = document.getElementById("inf-acesso-status");
    st.innerHTML = '<i class="bi bi-unlock-fill me-1"></i> Equipe CIEVS: edição e download liberados nesta sessão';
    if (window.DADOS_INFORME) { montarInforme(window.DADOS_INFORME); montarBoletim(window.DADOS_INFORME); }
  }

  function ajustarEscala() {
    const palco = document.querySelector(".inf-palco"), esc_ = document.getElementById("inf-escala");
    if (!palco || !esc_ || palco.clientWidth === 0) return;
    const s = Math.min(1, palco.clientWidth / 1080);
    esc_.style.transform = `scale(${s})`;
    palco.style.height = (esc_.offsetHeight * s) + "px";
  }

  function carregarHtml2canvas() {
    if (window.html2canvas) return Promise.resolve(window.html2canvas);
    return new Promise((ok, falha) => {
      const s = document.createElement("script");
      s.src = URL_HTML2CANVAS; s.onload = () => ok(window.html2canvas); s.onerror = falha;
      document.head.appendChild(s);
    });
  }

  // Renderiza uma cópia do infográfico fora da tela, em tamanho real (1080 px)
  async function gerarCanvas() {
    const h2c = await carregarHtml2canvas();
    const caixa = document.createElement("div");
    caixa.style.cssText = "position:fixed;left:-20000px;top:0;width:1080px;z-index:-1;";
    caixa.appendChild(document.getElementById("informe-card").cloneNode(true));
    document.body.appendChild(caixa);
    try {
      await new Promise(r => setTimeout(r, 60));
      return await h2c(caixa.firstElementChild, { scale: 2, backgroundColor: null, useCORS: true, logging: false, width: 1080, windowWidth: 1280 });
    } finally { caixa.remove(); }
  }

  function nomeArquivo(ext) {
    const m = window.DADOS_INFORME.meta;
    return `informe_dengue_belem_SE${String(m.max_semana_vigente).padStart(2, "0")}_${m.ano_vigente}.${ext}`;
  }

  async function baixarPNG() {
    if (!EDICAO) return;
    const btn = document.getElementById("inf-png"); const txt = btn.innerHTML;
    btn.disabled = true; btn.textContent = "Gerando imagem…";
    try {
      const c = await gerarCanvas();
      const a = document.createElement("a");
      a.href = c.toDataURL("image/png"); a.download = nomeArquivo("png");
      document.body.appendChild(a); a.click(); a.remove();
    } catch (e) { console.error(e); alertar("Não foi possível gerar a imagem. Verifique a conexão e tente de novo."); }
    finally { btn.disabled = false; btn.innerHTML = txt; }
  }

  async function imprimirPDF() {
    if (!EDICAO) return;
    const btn = document.getElementById("inf-pdf"); const txt = btn.innerHTML;
    btn.disabled = true; btn.textContent = "Preparando…";
    try {
      const c = await gerarCanvas();
      const w = window.open("", "_blank");
      if (!w) { alertar("Permita janelas pop-up para imprimir o informe."); return; }
      w.document.title = nomeArquivo("pdf");
      const st = w.document.createElement("style");
      st.textContent = "@page{size:A4 portrait;margin:8mm}body{margin:0}img{width:100%;display:block}";
      w.document.head.appendChild(st);
      const img = w.document.createElement("img");
      img.onload = () => setTimeout(() => w.print(), 200);
      img.src = c.toDataURL("image/png");
      w.document.body.appendChild(img);
    } catch (e) { console.error(e); alertar("Não foi possível preparar o PDF. Verifique a conexão e tente de novo."); }
    finally { btn.disabled = false; btn.innerHTML = txt; }
  }

  function alertar(msg) {
    const st = document.getElementById("inf-acesso-status");
    if (st) { st.textContent = msg; st.style.color = "#B91C1C"; }
  }

  // ---------------------------------------------------------------- edição
  // Textos marcados com data-editavel podem ser editados na tela antes de
  // baixar/imprimir. As edições ficam salvas neste navegador para a semana
  // epidemiológica atual; quando os dados mudam de semana, volta o texto automático.
  function prefixoEdicao(doc) {
    const m = window.DADOS_INFORME.meta;
    return `painel-dengue:${doc}:${m.ano_vigente}-SE${m.max_semana_vigente}:`;
  }
  function lerEditavel(el) {
    if (el.tagName === "UL") return JSON.stringify([...el.querySelectorAll("li")]
      .map(li => ({ t: li.textContent.trim(), c: li.className })).filter(x => x.t));
    return JSON.stringify(el.textContent);
  }
  function aplicarEditavel(el, salvo) {
    let v; try { v = JSON.parse(salvo); } catch (e) { return; }
    if (el.tagName === "UL" && Array.isArray(v)) {
      el.textContent = "";
      v.forEach(x => { const li = document.createElement("li"); li.textContent = x.t; if (x.c) li.className = x.c; el.appendChild(li); });
    } else if (typeof v === "string") el.textContent = v;
  }
  function ativarEdicao(container, doc, aoMudar) {
    if (!EDICAO) {   // versão pública: texto automático, sem edição
      container.querySelectorAll("[data-editavel]").forEach(el => el.removeAttribute("data-editavel"));
      return;
    }
    const pre = prefixoEdicao(doc);
    container.querySelectorAll("[data-editavel]").forEach(el => {
      const chave = pre + el.dataset.editavel;
      try { const s = localStorage.getItem(chave); if (s !== null) aplicarEditavel(el, s); } catch (e) { /* sem armazenamento */ }
      el.contentEditable = "true";
      el.spellcheck = true;
      el.addEventListener("paste", e => {
        e.preventDefault();
        document.execCommand("insertText", false, (e.clipboardData || window.clipboardData).getData("text/plain"));
      });
      el.addEventListener("input", () => {
        if (el.tagName === "UL" && !el.querySelector("li")) { const li = document.createElement("li"); li.appendChild(document.createElement("br")); el.textContent = ""; el.appendChild(li); }
        try { localStorage.setItem(chave, lerEditavel(el)); } catch (e) { /* sem armazenamento */ }
        if (aoMudar) aoMudar();
      });
    });
  }
  function limparEdicoes(doc) {
    const pre = prefixoEdicao(doc);
    try { Object.keys(localStorage).filter(k => k.startsWith(pre)).forEach(k => localStorage.removeItem(k)); } catch (e) { /* sem armazenamento */ }
  }

  function montarInforme(D) {
    const alvo = document.getElementById("inf-escala");
    if (!alvo) return;
    alvo.innerHTML = montar(D);
    ativarEdicao(alvo, "informe", ajustarEscala);
    alvo.querySelectorAll("img").forEach(img => { if (!img.complete) img.addEventListener("load", ajustarEscala); });
    ajustarEscala();
  }

  function montarBoletim(D) {
    const bol = document.getElementById("bol-escala");
    if (!bol || !window.BoletimDengue) return;
    try {
      bol.innerHTML = window.BoletimDengue.montar(D);
      bol.querySelectorAll(".bol-corpo > p").forEach((p, i) => { p.dataset.editavel = "paragrafo-" + (i + 1); });
      ativarEdicao(bol, "boletim");
    } catch (e) { console.error("Boletim:", e); bol.textContent = "Não foi possível montar o boletim com os dados atuais."; }
  }

  function renderizar(D) {
    window.DADOS_INFORME = D;
    criarAba();
    montarInforme(D);
    montarBoletim(D);
  }

  // Carrega os mesmos dados do painel (o navegador reaproveita do cache)
  function iniciar() {
    fetch("dados_dengue_publico.json", { cache: "no-cache" })
      .then(r => r.json())
      .then(renderizar)
      .catch(e => console.error("Informe semanal:", e));
  }
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", iniciar);
  else iniciar();
})();
