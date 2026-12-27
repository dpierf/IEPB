// Partes comuns às páginas do painel: tema, menu de dicas, gráfico de linhas e filtros.
// Claro ou escuro: na primeira visita vale a configuração do aparelho; depois, a escolha da pessoa
(() => {
  const raiz = document.documentElement, botao = document.getElementById('tema'), sistema = matchMedia('(prefers-color-scheme: dark)');
  const escuro = () => raiz.dataset.tema ? raiz.dataset.tema === 'escuro' : sistema.matches;
  const rotular = () => { botao.textContent = escuro() ? 'Modo claro' : 'Modo escuro'; };
  botao.addEventListener('click', () => {
    raiz.dataset.tema = escuro() ? 'claro' : 'escuro';
    try { localStorage.setItem('iepb-tema', raiz.dataset.tema); } catch (e) {}
    rotular();
  });
  sistema.addEventListener('change', rotular);
  rotular();
})();


// D: dados da página (datas, estimado...). estado: { inicio, leitura }
window.criarPainel = (D, estado) => {
const N = D.datas.length, U = N - 1;
const $ = id => document.getElementById(id);
const el = (tag, props = {}, ...filhos) => { const e = document.createElement(tag); Object.assign(e, props); e.append(...filhos); return e; };
const NS = 'http://www.w3.org/2000/svg';
const sv = (tag, at) => { const e = document.createElementNS(NS, tag); for (const k in at) e.setAttribute(k, at[k]); return e; };
const MES = ['janeiro','fevereiro','março','abril','maio','junho','julho','agosto','setembro','outubro','novembro','dezembro'];
const FAIXAS = ['Muito baixo','Baixo','Normal','Elevado','Crítico'];
const CORTES = [-1.5, -0.5, 0.5, 1.5];
const AREAS = { custo_vida: 'Custo de vida', credito: 'Crédito', trabalho_informalidade: 'Trabalho', inadimplencia: 'Inadimplência', beneficios_sociais: 'Benefícios sociais', saude: 'Saúde', energia_combustiveis: 'Energia e gás' };
const LEITURAS = { historico: 'Histórico', movel: 'Janela móvel' };
const PRELIMINAR = 20;   // % de indicadores estimados a partir do qual o mês é tratado como preliminar
const num = (v, c = 2) => { if (v == null) return '–'; const t = Math.abs(v).toFixed(c); return (v < 0 && +t ? '−' : '') + t.replace('.', ','); };
const sinal = v => (v > 0 ? '+' : '') + num(v);
const mesAno = d => { const [a, m] = d.split('-'); return `${MES[m - 1]} de ${a}`; };
const curto = d => { const [a, m] = d.split('-'); return `${m}/${a}`; };

/* ---------- Dica ---------- */
const dica = $('dica');
function mostrarDica(x, y, titulo, linhas) {
  dica.replaceChildren(el('div', { className: 't', textContent: titulo }), ...linhas.map(([v, nome, cor]) => {
    const l = el('div', { className: 'l' });
    if (cor) { const t = el('span', { className: 'traco' }); t.style.background = cor; l.append(t); }
    l.append(el('b', { textContent: v }), document.createTextNode(nome));
    return l;
  }));
  dica.style.display = 'block';
  const r = dica.getBoundingClientRect();
  dica.style.left = Math.max(8, Math.min(innerWidth - r.width - 8, x + 14 + r.width > innerWidth ? x - r.width - 14 : x + 14)) + 'px';
  dica.style.top = Math.max(8, Math.min(innerHeight - r.height - 8, y - r.height - 12)) + 'px';
}
const esconderDica = () => { dica.style.display = 'none'; };
addEventListener('scroll', esconderDica, { passive: true });

/* ---------- Gráfico de linhas ---------- */
function linhas(caixa, series, op) {
  const L = caixa.clientWidth; if (!L) return;
  const mini = op.mini, A = op.altura, nomes = op.faixas && L > 520, m = mini ? { t: 8, r: 40, b: 20, l: 2 } : { t: 18, r: nomes ? 112 : 48, b: 26, l: 38 };
  const i0 = estado.inicio, n = N - i0;
  const todos = op.dominio || series.flatMap(s => s.dados.slice(i0));
  let lo = Math.min(-1, ...todos), hi = Math.max(1, ...todos); const fo = (hi - lo) * .06; lo -= fo; hi += fo;
  const x = i => m.l + (n < 2 ? 0 : (i - i0) / (n - 1)) * (L - m.l - m.r), y = v => m.t + (hi - v) / (hi - lo) * (A - m.t - m.b);
  const s = sv('svg', { viewBox: `0 0 ${L} ${A}`, height: A, role: 'img', tabindex: 0, 'aria-label': op.rotulo });
  const texto = (px, py, t, at = {}) => { const e = sv('text', { x: px, y: py, ...at }); e.textContent = t; s.append(e); };
  const reta = (y1, cor) => s.append(sv('line', { x1: m.l, x2: L - m.r, y1, y2: y1, stroke: cor, 'stroke-width': 1 }));

  if (op.faixas) {
    CORTES.forEach(c => { reta(y(c), 'var(--grade)'); texto(m.l - 7, y(c) + 4, num(c, 1), { 'text-anchor': 'end' }); });
    const lim = [lo, ...CORTES, hi];
    if (nomes) FAIXAS.forEach((f, k) => { if (y(lim[k]) - y(lim[k + 1]) > 15) texto(L - m.r + 34, (y(lim[k]) + y(lim[k + 1])) / 2 + 4, f, { opacity: .85 }); });
  } else if (!mini) for (let v = Math.ceil(lo); v <= hi; v++) { reta(y(v), 'var(--grade)'); texto(m.l - 7, y(v) + 4, num(v, 0), { 'text-anchor': 'end' }); }
  reta(y(0), 'var(--eixo)');

  const anos = []; for (let i = i0; i < N; i++) if (D.datas[i].endsWith('-01')) anos.push(i);
  const passo = Math.max(1, Math.ceil(anos.length / Math.max(1, Math.floor((L - m.l - m.r) / (mini ? 62 : 58)))));
  anos.filter((_, k) => k % passo === 0).forEach(i => texto(x(i), A - 6, D.datas[i].slice(0, 4), { 'text-anchor': x(i) < 16 ? 'start' : 'middle' }));

  let pre = U + 1; while (pre > i0 && D.estimado[pre - 1] >= PRELIMINAR) pre--;
  if (!mini && pre <= U) {
    const px = x(Math.max(i0, pre - 1));
    s.append(sv('rect', { x: px, y: m.t, width: x(U) - px + 5, height: A - m.t - m.b, fill: 'var(--lavagem)' }));
    texto(x(U) + 5, m.t - 6, 'preliminar', { 'text-anchor': 'end' });
  }
  const guia = sv('line', { y1: m.t, y2: A - m.b, stroke: 'var(--tinta2)', 'stroke-width': 1, visibility: 'hidden' }); s.append(guia);
  series.forEach(q => s.append(sv('path', { d: q.dados.slice(i0).map((v, k) => (k ? 'L' : 'M') + x(i0 + k).toFixed(1) + ' ' + y(v).toFixed(1)).join(''), fill: 'none', stroke: q.cor, 'stroke-width': q.forte ? 3 : 2, opacity: q.fraca ? .18 : 1, 'stroke-dasharray': q.traco || 'none', 'stroke-linejoin': 'round', 'stroke-linecap': 'round' })));
  const pontos = series.map(q => { const c = sv('circle', { r: 4.5, opacity: q.fraca ? .18 : 1, fill: q.cor, stroke: 'var(--sup)', 'stroke-width': 2, cx: x(U), cy: y(q.dados[U]) }); s.append(c); return c; });
  const fins = series.map(q => y(q.dados[U])).sort((a, b) => a - b);
  if (fins.every((v, k) => !k || v - fins[k - 1] > 14)) series.forEach(q => texto(x(U) + 7, y(q.dados[U]) + 4, num(q.dados[U], mini ? 1 : 2), { class: 'fim' }));

  let atual = null;
  const ir = (i, px, py) => {
    atual = Math.max(i0, Math.min(U, i));
    guia.setAttribute('x1', x(atual)); guia.setAttribute('x2', x(atual)); guia.setAttribute('visibility', 'visible');
    pontos.forEach((c, k) => { c.setAttribute('cx', x(atual)); c.setAttribute('cy', y(series[k].dados[atual])); });
    const r = s.getBoundingClientRect();
    const estimado = op.estimado || D.estimado, est = estimado[atual] ? [[num(estimado[atual], 0) + '%', D.rotuloEstimado || 'dos indicadores estimados']] : [];
    const vistas = op.ordenar ? [...series].sort((a, b) => b.dados[atual] - a.dados[atual]) : series;
    mostrarDica(px ?? r.left + x(atual), py ?? r.top + 60, mesAno(D.datas[atual]), [...vistas.map(q => [num(q.dados[atual]), q.nome + (q.faixa ? `: ${q.faixa[atual]}` : ''), q.cor]), ...est]);
  };
  const sair = () => { atual = null; guia.setAttribute('visibility', 'hidden'); pontos.forEach((c, k) => { c.setAttribute('cx', x(U)); c.setAttribute('cy', y(series[k].dados[U])); }); esconderDica(); };
  const mover = e => { const r = s.getBoundingClientRect(); ir(i0 + Math.round((e.clientX - r.left - m.l) / (L - m.l - m.r) * (n - 1)), e.clientX, e.clientY); };
  s.addEventListener('pointermove', mover); s.addEventListener('pointerdown', mover); s.addEventListener('pointerleave', sair); s.addEventListener('blur', sair);
  s.addEventListener('keydown', e => { const p = { ArrowLeft: -1, ArrowRight: 1, PageUp: -12, PageDown: 12 }[e.key]; if (p) { e.preventDefault(); ir((atual ?? U) + (atual == null ? 0 : p)); } else if (e.key === 'Escape') sair(); });
  caixa.replaceChildren(s);
}
const legenda = (id, itens, classe) => $(id).replaceChildren(...itens.map(([nome, cor]) => { const t = el('i', { className: classe }); t.style.background = cor; return el('span', {}, t, nome); }));

function controle(id, opcoes, ativo, aoMudar, desenhar) {
  const bs = opcoes.map(([v, t]) => { const b = el('button', { type: 'button', textContent: t }); b.setAttribute('aria-pressed', v === ativo); b.addEventListener('click', () => { bs.forEach(o => o.setAttribute('aria-pressed', o === b)); aoMudar(v); esconderDica(); desenhar(); }); return b; });
  $(id).append(...bs);
}
return { N, U, $, el, sv, MES, FAIXAS, AREAS, LEITURAS, PRELIMINAR, num, sinal, mesAno, curto, mostrarDica, esconderDica, linhas, legenda, controle };
};
