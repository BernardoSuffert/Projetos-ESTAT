# Configuracoes gerais do Painel ESTAT ------------------------------------------

CORES <- list(
  vermelho = "#691013",
  bege = "#F6F3EB",
  escuro = "#2B2624",
  cinza = "#6E6E6E",
  linha = "#EFE8DC",
  borda = "#D9D1C3",
  rosado = "#C9A9A6",
  verde = "#22503A"
)

MESES_ABREV <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")

DIRETORIAS <- c("Presidência", "Vice-Presidência", "Gestão", "Negócios", "Projetos")
STATUS_DEMANDA <- c("Não iniciada", "Em andamento", "Concluída")
PRIORIDADES <- c("Baixa", "Média", "Alta")

# Situacao de cada fonte de dados.
#   "real"       = dado de verdade ligado
#   "simulado"   = o app usa os CSVs gerados por scripts/gerar_dados_simulados.R
#   "a_enviar"   = layout pronto, fonte ainda nao enviada (mostra etiqueta "Dados a enviar")
#   "sem_acesso" = espaco reservado, sem dados (marketing do site)
# Quando uma fonte real for ligada, troque o valor aqui.
FONTES <- list(
  portal     = list(rotulo = "Portal BJ",            situacao = "real"),
  vendas     = list(rotulo = "Planilha de vendas",   situacao = "real"),
  negocios   = list(rotulo = "Pipefy de Negócios",   situacao = "simulado"),
  projetos   = list(rotulo = "Pipefy de Projetos",   situacao = "simulado"),
  qualidade  = list(rotulo = "Farol de Alocação",    situacao = "real"),
  nps        = list(rotulo = "NPS",                  situacao = "a_enviar"),
  farol      = list(rotulo = "Farol de Alocação",    situacao = "real"),
  calendario = list(rotulo = "Calendário da equipe", situacao = "real"),
  provas     = list(rotulo = "Provas dos membros",   situacao = "real"),
  acompanhamento = list(rotulo = "Acompanhamento quinzenal", situacao = "real"),
  infracoes  = list(rotulo = "Infrações 2026",       situacao = "real"),
  caixa      = list(rotulo = "Fluxo de caixa",       situacao = "real"),
  gestao     = list(rotulo = "Clima e diversidade",  situacao = "a_enviar"),
  dashboard  = list(rotulo = "Registrado no dashboard", situacao = "real"),
  marketing  = list(rotulo = "Marketing do site",    situacao = "sem_acesso")
)

ha_dados_simulados <- function() {
  any(vapply(FONTES, function(f) f$situacao %in% c("simulado", "a_enviar"), logical(1)))
}

# Planilha de vendas da ESTAT ([Vendas] - ESTAT).
VENDAS_PLANILHA_ID <- Sys.getenv("ESTAT_VENDAS_ID", "")
VENDAS_ABA <- "Vendas - Anual"
# Qual coluna conta como faturamento: "valor_contrato" (a que a propria planilha soma
# em "Faturamento 26") ou "faturamento_real". Decisao pendente da Direx.
VENDAS_VALOR <- Sys.getenv("ESTAT_VENDAS_VALOR", "valor_contrato")
# Clientes com cobranca mensal recorrente: entram no faturamento, mas nao contam
# como venda nova no numero de vendas nem no ticket medio.
CLIENTES_RECORRENTES <- c("Cliente Recorrente")   # clientes com mensalidade fixa

# Onde ficam demandas e sugestoes:
#   "csv"     = arquivos em data/ (bom para rodar localmente)
#   "gsheets" = Google Sheets (necessario no shinyapps.io, que apaga arquivos ao reiniciar)
ARMAZENAMENTO <- Sys.getenv("ESTAT_ARMAZENAMENTO", "csv")
# Planilha "Painel ESTAT · Bases" no Google Drive da ESTAT.
PLANILHA_ID <- Sys.getenv("ESTAT_PLANILHA_ID", "")

# Valor da opcao "Toda a diretoria" / "Todas as pessoas" nos filtros de pessoa.
TODOS <- "todos"

# Planilha "Farol de Alocação - Modelo Novo" (Projetos): historico de alocacao com
# CSAT, farol de disponibilidade dos membros, respostas semanais e materias.
FAROL_PLANILHA_ID <- Sys.getenv("ESTAT_FAROL_PLANILHA", "")

# Niveis do farol (1 = me aloque ja, 5 = nao posso ser alocado).
FAROL_NIVEIS <- data.frame(
  nivel = 1:5,
  emoji = c("\U0001F7E2", "\U0001F7E1", "\U0001F7E0", "\U0001F534", "\u26AB"),
  rotulo = c("Me aloque já", "Disponível", "Apertando", "Só emergência", "Indisponível"),
  cor = c("#2E7D4F", "#D9A92B", "#D9772B", "#A3201B", "#2B2624"),
  stringsAsFactors = FALSE)

MESES_COMPLETOS <- c("Janeiro", "Fevereiro", "Março", "Abril", "Maio", "Junho", "Julho", "Agosto", "Setembro", "Outubro", "Novembro", "Dezembro")

# Planilhas da Gestão (lidas pela conta de serviço; compartilhe cada uma com ela como leitor).
ACOMPANHAMENTO_PLANILHA_ID <- Sys.getenv("ESTAT_ACOMPANHAMENTO_PLANILHA", "")
INFRACOES_PLANILHA_ID <- Sys.getenv("ESTAT_INFRACOES_PLANILHA", "")
CAIXA_PLANILHA_ID <- Sys.getenv("ESTAT_CAIXA_PLANILHA", "")

# Como a pessoa se sentiu nos ultimos 15 dias (acompanhamento quinzenal), de 1 a 5.
SENTIMENTOS <- data.frame(
  nota = 1:5,
  rotulo = c("Péssimo", "Mal", "Normal", "Bem", "Excelente"),
  padrao = c("p[eé]ssim", "\\bmal\\b", "normal", "\\bbem\\b", "excelente"),
  cor = c("#2B2624", "#A3201B", "#D9A92B", "#7FA86B", "#2E7D4F"),
  stringsAsFactors = FALSE)

# Gastos que contam como investimento no membro quando a linha do fluxo de caixa
# nao foi marcada na coluna "Investimento no membro".
CATEGORIAS_INVESTIMENTO_MEMBRO <- c("Evento interno", "Evento externo", "Mimos", "Capacitação", "Bonificação", "Estatscore",
                                    "Investimento na sede", "Auxílio Uber", "Produtos Estat")
# Gastos que sempre contam como investimento no membro, pela especificacao do lancamento
# (vale mesmo se a linha estiver marcada como "Nao").
ESPECIFICACOES_INVESTIMENTO_MEMBRO <- c("assinatura de ferramenta")   # trechos da especificacao, em minusculas
CATEGORIAS_NAO_INVESTIMENTO <- c("Plataforma", "Terceirização de projeto", "Semestralidade da Concentro", "Imposto")
