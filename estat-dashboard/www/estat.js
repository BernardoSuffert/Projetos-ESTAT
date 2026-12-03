// Navegacao, painel de periodo e periodo salvo no navegador.

function estatIrPara(pagina) {
  document.querySelectorAll('.menu-item').forEach(function (b) {
    var ativo = b.getAttribute('data-pagina') === pagina;
    b.classList.toggle('ativo', ativo);
    if (ativo) b.setAttribute('aria-current', 'page'); else b.removeAttribute('aria-current');
  });
  if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('pagina', pagina, { priority: 'event' });
  window.scrollTo({ top: 0, behavior: 'smooth' });
}

function estatAlternarPeriodo(forcar) {
  var painel = document.getElementById('periodo-painel');
  var botao = document.getElementById('periodo-botao');
  if (!painel) return;
  var abrir = typeof forcar === 'boolean' ? forcar : !painel.classList.contains('aberto');
  painel.classList.toggle('aberto', abrir);
  botao.setAttribute('aria-expanded', abrir ? 'true' : 'false');
}

// Fecha o painel ao clicar fora (ignora o calendario, que fica fora do painel no DOM).
document.addEventListener('click', function (e) {
  var painel = document.getElementById('periodo-painel');
  if (!painel || !painel.classList.contains('aberto')) return;
  if (e.target.closest('.periodo') || e.target.closest('.datepicker')) return;
  estatAlternarPeriodo(false);
});
document.addEventListener('keydown', function (e) {
  if (e.key === 'Escape') estatAlternarPeriodo(false);
});

var ESTAT_CHAVE = 'estat_periodo_fixado';

$(document).on('shiny:connected', function () {
  try {
    var salvo = JSON.parse(localStorage.getItem(ESTAT_CHAVE) || 'null');
    if (salvo && salvo.inicio && salvo.fim) Shiny.setInputValue('periodo_salvo', salvo, { priority: 'event' });
  } catch (err) { /* navegador sem localStorage: segue sem periodo salvo */ }
  Shiny.setInputValue('pagina', 'geral');
});

$(function () {
  Shiny.addCustomMessageHandler('estatSalvarPeriodo', function (msg) {
    try { localStorage.setItem(ESTAT_CHAVE, JSON.stringify(msg)); } catch (err) {}
  });
  Shiny.addCustomMessageHandler('estatLimparPeriodo', function (msg) {
    try { localStorage.removeItem(ESTAT_CHAVE); } catch (err) {}
  });
});

// Graficos interativos -------------------------------------------------------------
// Clique numa barra ou ponto: filtra o painel pelo mes (clicar de novo desfaz).
function estatLigarGrafico(el) {
  if (el.removeAllListeners) el.removeAllListeners('plotly_click');
  el.on('plotly_click', function (d) {
    var pt = d && d.points && d.points[0];
    if (!pt || !pt.customdata) return;
    Shiny.setInputValue('grafico_mes', { mes: pt.customdata, n: Date.now() }, { priority: 'event' });
  });
  // Grafico redesenhado: todas as series voltam a aparecer.
  var card = el.closest('.card-grafico');
  if (card) card.querySelectorAll('.legenda-item').forEach(function (it) { it.classList.remove('legenda-off'); });
}

// Clique na legenda: mostra ou esconde a serie correspondente no grafico do mesmo cartao.
function estatAlternarSerie(item) {
  var card = item.closest('.card-grafico');
  var graf = card && card.querySelector('.js-plotly-plot');
  if (!graf || !graf.data || !window.Plotly) return;
  var texto = item.textContent.trim();
  var alvo = -1, tam = -1;
  graf.data.forEach(function (t, i) {
    var nome = (t.name || '').trim();
    if (nome && (texto.indexOf(nome) === 0 || nome.indexOf(texto) === 0) && nome.length > tam) { alvo = i; tam = nome.length; }
  });
  if (alvo < 0) return;
  var visiveis = graf.data.filter(function (t) { return t.visible !== 'legendonly'; }).length;
  var escondida = graf.data[alvo].visible === 'legendonly';
  if (!escondida && visiveis <= 1) return;   // nao deixa o grafico vazio
  Plotly.restyle(graf, { visible: escondida ? true : 'legendonly' }, [alvo]);
  item.classList.toggle('legenda-off', !escondida);
}
$(document).on('click', '.legenda-item', function () { estatAlternarSerie(this); });
$(document).on('keydown', '.legenda-item', function (e) {
  if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); estatAlternarSerie(this); }
});
