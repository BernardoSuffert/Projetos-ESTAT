/**
 * Painel ESTAT · Lembretes de demandas no Slack
 *
 * Fica dentro da planilha "Painel ESTAT · Bases" (Extensões > Apps Script).
 * Lê as abas "demandas" e "pessoas" e manda UMA mensagem direta no Slack para cada
 * pessoa, pelo app "Painel ESTAT", com:
 *   - lembrete quando faltam 3 dias, 1 dia ou é o dia do prazo;
 *   - cobrança das demandas atrasadas só na segunda e na quinta.
 * Tudo que é enviado fica registrado na aba "envios_slack".
 *
 * Como usar (uma vez só):
 *   1. Configurações do projeto (engrenagem) > Propriedades do script > adicionar
 *      SLACK_TOKEN = o Bot User OAuth Token do app (começa com xoxb-).
 *   2. Rode "previa" para ver no registro de execução o que seria enviado, sem enviar.
 *   3. Rode "testarComigo" para receber no seu Slack a sua própria mensagem.
 *   4. Rode "configurar" para ligar o envio automático (todo dia, por volta das 9h).
 * Para desligar: rode "desligar".
 */

// ---- Ajustes ---------------------------------------------------------------------
const LINK_PAINEL = 'https://seu-usuario.shinyapps.io/estat-dashboard/';
const DIAS_LEMBRETE = [3, 1, 0];          // faltam 3 dias, 1 dia, vence hoje
const DIAS_COBRANCA_ATRASADAS = [1, 4];   // 1 = segunda, 4 = quinta
const HORA_ENVIO = 9;
const FUSO = 'America/Sao_Paulo';
const EMAIL_TESTE = 'seu.email@empresa.com.br';  // quem recebe o testarComigo

// ---- Funções para rodar pelo editor -----------------------------------------------

/** Mostra no registro o que seria enviado hoje, sem mandar nada. */
function previa() {
  const msgs = montarMensagens_();
  if (!msgs.length) { console.log('Nada para enviar hoje.'); return; }
  msgs.forEach(m => console.log(`Para ${m.nome} <${m.email}>:\n${m.texto}\n`));
  console.log(`${msgs.length} mensagem(ns) seriam enviadas.`);
}

/** Manda só a mensagem de EMAIL_TESTE (se ele tiver algo para hoje), ou uma mensagem de teste. */
function testarComigo() {
  const minha = montarMensagens_().find(m => m.email.toLowerCase() === EMAIL_TESTE.toLowerCase());
  const texto = minha ? minha.texto :
    'Teste do Painel ESTAT: a ligação com o Slack está funcionando. Você não tem demandas com aviso para hoje.';
  const id = acharNoSlack_(EMAIL_TESTE, '');
  enviar_(id, texto);
  console.log('Mensagem de teste enviada para ' + EMAIL_TESTE);
}

/** Liga o envio automático (apaga gatilhos antigos desta função antes). */
function configurar() {
  desligar();
  ScriptApp.newTrigger('enviarLembretes').timeBased().everyDays(1).atHour(HORA_ENVIO).inTimezone(FUSO).create();
  console.log(`Envio automático ligado: todo dia, inclusive sábado e domingo, por volta das ${HORA_ENVIO}h.`);
}

function desligar() {
  ScriptApp.getProjectTriggers()
    .filter(t => t.getHandlerFunction() === 'enviarLembretes')
    .forEach(t => ScriptApp.deleteTrigger(t));
}

/** Roda pelo gatilho diário. */
function enviarLembretes() {
  const jaEnviados = enviadosHoje_();
  const msgs = montarMensagens_();
  msgs.forEach(m => {
    if (jaEnviados.has(m.email.toLowerCase())) return;               // não repete no mesmo dia
    let status = 'enviado';
    try {
      enviar_(acharNoSlack_(m.email, m.slack_id), m.texto);
    } catch (e) {
      status = 'erro: ' + e.message;
      console.error(`Falha para ${m.nome}: ${e.message}`);
    }
    registrar_(m, status);
  });
}

// ---- Montagem das mensagens ---------------------------------------------------------

function montarMensagens_() {
  const demandas = lerAba_('demandas');
  const pessoas = lerAba_('pessoas');
  const hoje = hoje_();
  const diaSemana = hoje.getUTCDay();

  const porNome = new Map();
  pessoas.forEach(p => {
    if (['nao', 'n'].includes(chave_(p.ativo))) return;
    porNome.set(chave_(p.nome), p);
  });

  const grupos = new Map();
  const semPessoa = [];
  demandas.forEach(d => {
    if (!d.nome || chave_(d.status) === 'concluida') return;
    const prazo = lerData_(d.prazo);
    if (!prazo) return;
    const dias = Math.round((prazo - hoje) / 86400000);
    let tipo = null;
    if (dias < 0 && DIAS_COBRANCA_ATRASADAS.includes(diaSemana)) tipo = 'atrasadas';
    else if (DIAS_LEMBRETE.includes(dias)) tipo = 'lembretes';
    if (!tipo) return;
    const p = porNome.get(chave_(d.responsavel));
    if (!p || !(p.email || p.slack_id)) { semPessoa.push(`${d.nome} (${d.responsavel || 'sem responsável'})`); return; }
    const k = chave_(p.nome);
    if (!grupos.has(k)) grupos.set(k, { p, atrasadas: [], lembretes: [] });
    grupos.get(k)[tipo].push({ nome: d.nome, prazo, dias, plano: d.plano_id });
  });
  if (semPessoa.length) console.warn('Demandas cujo responsável não está na aba pessoas: ' + semPessoa.join('; '));

  const quando = n => n === 0 ? 'vence hoje' : n === 1 ? 'vence amanhã' : `vence em ${n} dias`;
  const plano = id => id ? ` · plano ${id}` : '';
  const saida = [];
  grupos.forEach(({ p, atrasadas, lembretes }) => {
    const linhas = [`Oi, ${String(p.nome).split(' ')[0]}! Aqui estão suas demandas do Painel ESTAT:`];
    if (atrasadas.length) {
      linhas.push('', ':red_circle: *Atrasadas*');
      atrasadas.sort((a, b) => a.dias - b.dias).forEach(a =>
        linhas.push(`• ${a.nome} (prazo ${ddmm_(a.prazo)}, ${-a.dias} ${-a.dias === 1 ? 'dia' : 'dias'} de atraso${plano(a.plano)})`));
    }
    if (lembretes.length) {
      linhas.push('', ':large_yellow_circle: *Prazo chegando*');
      lembretes.sort((a, b) => a.dias - b.dias).forEach(a =>
        linhas.push(`• ${a.nome} (${quando(a.dias)}, ${ddmm_(a.prazo)}${plano(a.plano)})`));
    }
    linhas.push('', `Quando avançar, atualize o status no painel: <${LINK_PAINEL}|Abrir o Painel ESTAT>`);
    saida.push({ nome: p.nome, email: String(p.email || ''), slack_id: String(p.slack_id || ''),
                 texto: linhas.join('\n'), n: atrasadas.length + lembretes.length });
  });
  return saida;
}

// ---- Slack --------------------------------------------------------------------------

function token_() {
  const t = PropertiesService.getScriptProperties().getProperty('SLACK_TOKEN');
  if (!t) throw new Error('Falta a propriedade SLACK_TOKEN (Configurações do projeto > Propriedades do script).');
  return t;
}

function slack_(metodo, opcoes) {
  const r = UrlFetchApp.fetch('https://slack.com/api/' + metodo, Object.assign({
    headers: { Authorization: 'Bearer ' + token_() }, muteHttpExceptions: true
  }, opcoes || {}));
  const corpo = JSON.parse(r.getContentText());
  if (!corpo.ok) throw new Error(`${metodo}: ${corpo.error}`);
  return corpo;
}

function acharNoSlack_(email, slackId) {
  if (slackId) return slackId;
  return slack_('users.lookupByEmail?email=' + encodeURIComponent(email)).user.id;
}

function enviar_(canal, texto) {
  slack_('chat.postMessage', {
    method: 'post', contentType: 'application/json; charset=utf-8',
    payload: JSON.stringify({ channel: canal, text: texto, unfurl_links: false })
  });
}

// ---- Registro dos envios -----------------------------------------------------------

function abaRegistro_() {
  const ss = SpreadsheetApp.getActiveSpreadsheet();
  let aba = ss.getSheetByName('envios_slack');
  if (!aba) {
    aba = ss.insertSheet('envios_slack');
    aba.appendRow(['data', 'hora', 'pessoa', 'email', 'demandas', 'status']);
  }
  return aba;
}

function enviadosHoje_() {
  const dia = Utilities.formatDate(new Date(), FUSO, 'yyyy-MM-dd');
  const valores = abaRegistro_().getDataRange().getValues().slice(1);
  return new Set(valores
    .filter(l => formatarData_(l[0]) === dia && String(l[5]) === 'enviado')
    .map(l => String(l[3]).toLowerCase()));
}

function registrar_(m, status) {
  const agora = new Date();
  abaRegistro_().appendRow([Utilities.formatDate(agora, FUSO, 'yyyy-MM-dd'), Utilities.formatDate(agora, FUSO, 'HH:mm'),
                            m.nome, m.email, m.n, status]);
}

// ---- Ajudantes ----------------------------------------------------------------------

function lerAba_(nome) {
  if (nome === 'pessoas' && !SpreadsheetApp.getActiveSpreadsheet().getSheetByName('pessoas')) criarAbaPessoas();
  const aba = SpreadsheetApp.getActiveSpreadsheet().getSheetByName(nome);
  if (!aba) throw new Error(`A aba "${nome}" não existe na planilha.`);
  const [cab, ...linhas] = aba.getDataRange().getValues();
  const nomes = cab.map(c => String(c).trim());
  return linhas.filter(l => l.some(v => v !== '')).map(l => Object.fromEntries(nomes.map((c, i) => [c, l[i]])));
}

function chave_(s) {
  return String(s || '').normalize('NFD').replace(/[̀-ͯ]/g, '')
    .toLowerCase().replace(/[^a-z ]/g, ' ').replace(/\s+/g, ' ').trim();
}

function hoje_() {
  return new Date(Utilities.formatDate(new Date(), FUSO, 'yyyy-MM-dd') + 'T00:00:00Z');
}

function formatarData_(v) {
  if (v instanceof Date) return Utilities.formatDate(v, FUSO, 'yyyy-MM-dd');
  return String(v).slice(0, 10);
}

// Aceita data do Sheets, 2026-11-18 ou 18/11/2026.
function lerData_(v) {
  if (v === null || v === undefined || v === '') return null;
  if (v instanceof Date) return new Date(Utilities.formatDate(v, FUSO, 'yyyy-MM-dd') + 'T00:00:00Z');
  const s = String(v).trim();
  let m = s.match(/^(\d{4})-(\d{2})-(\d{2})/);
  if (m) return new Date(Date.UTC(+m[1], +m[2] - 1, +m[3]));
  m = s.match(/^(\d{1,2})\/(\d{1,2})\/(\d{4})/);
  if (m) return new Date(Date.UTC(+m[3], +m[2] - 1, +m[1]));
  return null;
}

function ddmm_(d) {
  return String(d.getUTCDate()).padStart(2, '0') + '/' + String(d.getUTCMonth() + 1).padStart(2, '0');
}


/** Cria a aba "pessoas" (nome, e-mail, slack_id, ativo, observacao) se ela ainda não existir. Rodar uma vez. */
function criarAbaPessoas() {
  const ss = SpreadsheetApp.getActiveSpreadsheet();
  if (ss.getSheetByName('pessoas')) { console.log('A aba pessoas já existe.'); return; }
  const dados = [["nome", "email", "slack_id", "ativo", "observacao"], ["Ana Ribeiro", "ana.ribeiro@empresa.com.br", "", "Sim", ""], ["Bruno Teixeira", "bruno.teixeira@empresa.com.br", "", "Sim", ""]];  // troque pelos membros reais
  const aba = ss.insertSheet('pessoas');
  aba.getRange(1, 1, dados.length, dados[0].length).setValues(dados);
  aba.setFrozenRows(1);
  aba.getRange(1, 1, 1, dados[0].length).setFontWeight('bold');
  console.log('Aba pessoas criada com ' + (dados.length - 1) + ' pessoas.');
}
