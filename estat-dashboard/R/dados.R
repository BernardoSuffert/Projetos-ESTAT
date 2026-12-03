# Leitura e gravacao de dados ----------------------------------------------------
# Cada fonte tem uma funcao carregar_*() que devolve um data.frame com as colunas
# descritas no README. Para ligar a fonte real, troque o corpo da funcao
# (por exemplo, pela chamada a API do Pipefy) mantendo as mesmas colunas.

# Arquivos de data/ que, no modo Google Sheets, sao lidos da planilha
# "Painel ESTAT · Bases" (nome do arquivo = nome da aba).
ABAS_PLANILHA <- c(portal_bj = "portal_bj", metas = "metas", objetivos = "objetivos",
                   planos = "planos", premissas = "premissas", gestao_clima = "clima",
                   gestao_diversidade = "diversidade", projetos_qualidade = "csat_nps")

ler_csv <- function(nome, ...) {
  if (ARMAZENAMENTO == "gsheets" && nome %in% names(ABAS_PLANILHA)) {
    df <- googlesheets4::read_sheet(PLANILHA_ID, sheet = ABAS_PLANILHA[[nome]], col_types = "c")
    caminho <- tempfile(fileext = ".csv")
    readr::write_csv(df, caminho, na = "")
  } else {
    caminho <- file.path("data", paste0(nome, ".csv"))
    if (!file.exists(caminho)) return(NULL)
  }
  readr::read_csv(caminho, show_col_types = FALSE, progress = FALSE,
                  locale = readr::locale(encoding = "UTF-8"), ...)
}

# Autenticacao do Google Sheets (so quando ESTAT_ARMAZENAMENTO=gsheets) --------------
# Procura a chave da conta de servico em: ESTAT_CREDENCIAIS, pasta do app e
# ~/.estat/credenciais.json (este ultimo sobrevive quando a pasta do app e trocada
# por uma versao nova). Depois testa o acesso a planilha de bases. Se algo falhar, o
# app continua com os CSVs de data/, mas mostra o motivo na Diretoria Executiva.
ARMAZENAMENTO_INFO <- list(modo = ARMAZENAMENTO, motivo = NULL, credenciais = NULL)

achar_credenciais <- function() {
  cand <- c(Sys.getenv("ESTAT_CREDENCIAIS"), "credenciais.json", path.expand("~/.estat/credenciais.json"))
  cand <- cand[nzchar(cand)]
  achou <- cand[file.exists(cand)]
  if (length(achou)) return(normalizePath(achou[1]))
  # Chave baixada do Google com o nome original (ex.: dashboard-514304-abc123.json)
  jsons <- list.files(".", pattern = "\\.json$", full.names = TRUE)
  for (j in jsons) if (any(grepl('"service_account"', readLines(j, n = 5, warn = FALSE), fixed = TRUE))) return(normalizePath(j))
  NULL
}

usar_csv <- function(motivo) {
  warning(motivo, call. = FALSE)
  ARMAZENAMENTO <<- "csv"
  ARMAZENAMENTO_INFO$modo <<- "csv"
  ARMAZENAMENTO_INFO$motivo <<- motivo
}

if (ARMAZENAMENTO == "gsheets") {
  credenciais <- achar_credenciais()
  if (is.null(credenciais)) {
    usar_csv("o arquivo credenciais.json não foi encontrado na pasta do app nem em ~/.estat/.")
  } else {
    ARMAZENAMENTO_INFO$credenciais <- credenciais
    acesso <- tryCatch({
      googlesheets4::gs4_auth(path = credenciais)
      googlesheets4::gs4_get(PLANILHA_ID)
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(acesso)) {
      email <- tryCatch(jsonlite::fromJSON(credenciais)$client_email, error = function(e) "a conta de serviço")
      usar_csv(paste0("não foi possível abrir a planilha Painel ESTAT · Bases com ", email,
                      ". Confira se ela está compartilhada com esse e-mail como Editor. Erro do Google: ",
                      gsub("\\s+", " ", paste(acesso, collapse = " "))))
    }
  }
} else {
  ARMAZENAMENTO_INFO$motivo <- "a linha ESTAT_ARMAZENAMENTO=gsheets não está no arquivo .Renviron da pasta do app."
}

# Tabelas editaveis pelo proprio dashboard (demandas e sugestoes).
ler_tabela <- function(nome) {
  if (ARMAZENAMENTO == "gsheets") {
    df <- googlesheets4::read_sheet(PLANILHA_ID, sheet = nome, col_types = "c")
    return(as.data.frame(df))
  }
  df <- ler_csv(nome, col_types = readr::cols(.default = readr::col_character()))
  as.data.frame(df)
}

salvar_tabela <- function(nome, df) {
  if (ARMAZENAMENTO == "gsheets") {
    # Limpa so os valores abaixo do cabecalho e reescreve, mantendo as listas de opcoes e a formatacao.
    googlesheets4::range_clear(PLANILHA_ID, sheet = nome, range = "A2:Z5000", reformat = FALSE)
    if (nrow(df) > 0) {
      googlesheets4::range_write(PLANILHA_ID, df, sheet = nome, range = "A2", col_names = FALSE, reformat = FALSE)
    }
    return(invisible(TRUE))
  }
  readr::write_csv(df, file.path("data", paste0(nome, ".csv")), na = "")
  invisible(TRUE)
}

# ---- Fontes --------------------------------------------------------------------

carregar_portal <- function() ler_csv("portal_bj")

carregar_metas <- function() {
  m <- ler_csv("metas")
  stats::setNames(as.numeric(m$valor), m$indicador)
}

# Planilha de vendas ([Vendas] - ESTAT, aba "Vendas - Anual") -------------------
# A aba empilha um bloco por ano ("VENDAS 2026", "VENDAS 2025"...), cada um com
# o cabecalho Projeto | Nome do Projeto | Data da Venda | Faturamento Real |
# Valor do Contrato | Produto | Area | Publico | Projeto Chave | Termo Aditivo |
# Dias Uteis | Assessor Vendas | Parcelas (colunas B a N).

parse_moeda <- function(x) {
  x <- trimws(gsub("R\\$|\\s", "", as.character(x)))
  x[x == ""] <- NA
  br <- !is.na(x) & grepl(",", x)
  x[br] <- gsub(",", ".", gsub("\\.", "", x[br]))
  suppressWarnings(as.numeric(x))
}

parse_data_br <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  as.Date(lubridate::parse_date_time(x, orders = c("dmY", "dmy", "Ymd"), quiet = TRUE))
}

ler_grade_vendas <- function() {
  g <- NULL
  if (ARMAZENAMENTO == "gsheets") {
    g <- tryCatch(googlesheets4::range_read(VENDAS_PLANILHA_ID, sheet = VENDAS_ABA, range = "B:N",
                                            col_names = FALSE, col_types = "c"),
                  error = function(e) {
                    message("Falha ao ler a planilha de vendas (usando a cópia local): ", conditionMessage(e))
                    FONTES$vendas$erro <<- "a conta de serviço não conseguiu abrir a planilha de vendas; usando a cópia salva em data/."
                    NULL
                  })
  }
  if (is.null(g)) {
    g <- readr::read_csv(file.path("data", "vendas_planilha.csv"), col_names = FALSE,
                         col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  }
  g <- as.data.frame(g)
  while (ncol(g) < 13) g[[paste0("extra", ncol(g))]] <- NA_character_
  g <- g[, 1:13]
  names(g) <- c("codigo_projeto", "cliente", "data_txt", "faturamento_real", "valor_contrato", "produto",
                "area", "publico", "projeto_chave", "termo_aditivo", "dias_uteis", "assessor", "parcelas")
  g
}

carregar_vendas <- function() {
  g <- ler_grade_vendas()
  # Ano do bloco em que cada linha esta.
  bloco <- integer(nrow(g)); atual <- NA_integer_
  for (i in seq_len(nrow(g))) {
    m <- regmatches(g$data_txt[i], regexpr("VENDAS\\s+\\d{4}", g$data_txt[i]))
    if (length(m)) atual <- as.integer(sub("VENDAS\\s+", "", m))
    bloco[i] <- atual
  }
  data_venda <- parse_data_br(g$data_txt)
  ok <- !is.na(data_venda)
  v <- data.frame(
    bloco = bloco[ok], data_venda = data_venda[ok],
    codigo_projeto = trimws(g$codigo_projeto[ok]), cliente = trimws(g$cliente[ok]),
    faturamento_real = parse_moeda(g$faturamento_real[ok]), valor_contrato = parse_moeda(g$valor_contrato[ok]),
    produto = trimws(g$produto[ok]), publico = trimws(g$publico[ok]),
    termo_aditivo = trimws(g$termo_aditivo[ok]), assessor = trimws(g$assessor[ok]),
    stringsAsFactors = FALSE)
  v$codigo_projeto[is.na(v$codigo_projeto)] <- ""
  # A linha conta no ano do bloco em que a equipe colocou a venda (ex.: uma venda com data
  # de dez/2025 lancada no bloco de 2026 entra em 1/jan/2026).
  fora <- !is.na(v$bloco) & as.integer(format(v$data_venda, "%Y")) != v$bloco
  v$data <- v$data_venda
  if (any(fora)) v$data[fora] <- as.Date(paste0(v$bloco[fora], "-01-01"))
  v$ajustada_para_o_bloco <- fora
  principal <- if (VENDAS_VALOR == "faturamento_real") v$faturamento_real else v$valor_contrato
  reserva <- if (VENDAS_VALOR == "faturamento_real") v$valor_contrato else v$faturamento_real
  v$valor <- ifelse(is.na(principal), reserva, principal)
  v$valor[is.na(v$valor)] <- 0
  v$recorrente <- grepl(paste(tolower(CLIENTES_RECORRENTES), collapse = "|"), tolower(v$cliente))
  v$colaborativo <- FALSE   # a planilha nao tem essa coluna; o valor oficial vem do Portal BJ
  v
}

# Tenta o Pipefy; se o token nao existir ou a API falhar, usa o CSV simulado
# e marca a fonte como simulada (a etiqueta no dashboard muda sozinha).
PIPEFY_FALHAS <- list()   # hora da ultima falha de cada pipe, para nao travar cada sessao nova

via_pipefy <- function(fonte, f_pipefy, f_csv, forcar) {
  falhou_ha_pouco <- !forcar && !is.null(PIPEFY_FALHAS[[fonte]]) &&
    difftime(Sys.time(), PIPEFY_FALHAS[[fonte]], units = "mins") < 10
  if (falhou_ha_pouco) {
    FONTES[[fonte]]$situacao <<- "simulado"
    return(f_csv())
  }
  FONTES[[fonte]]$erro <<- NULL
  if (pipefy_ativo()) {
    res <- tryCatch(f_pipefy(forcar), error = function(e) {
      PIPEFY_FALHAS[[fonte]] <<- Sys.time()
      FONTES[[fonte]]$erro <<- paste(gsub("\\s+", " ", conditionMessage(e)), collapse = " ")
      message("Falha ao ler o Pipefy (", fonte, "): ", conditionMessage(e))
      NULL
    })
    if (!is.null(res) && nrow(res) > 0) {
      PIPEFY_FALHAS[[fonte]] <<- NULL
      FONTES[[fonte]]$situacao <<- "real"
      return(res)
    }
    if (is.null(FONTES[[fonte]]$erro)) FONTES[[fonte]]$erro <<- "a API respondeu, mas sem nenhum card nesse pipe (confira o ID do pipe)."
  } else {
    FONTES[[fonte]]$erro <<- "PIPEFY_TOKEN não foi encontrado. Confira se o arquivo .Renviron está na pasta do app e reinicie o R."
  }
  FONTES[[fonte]]$situacao <<- "simulado"
  f_csv()
}

# Pipefy de Negocios: card_id, cliente, data_criacao, data_diagnostico, data_proposta,
# data_fechamento, data_perda, fase_atual
carregar_negocios <- function(forcar = FALSE) {
  via_pipefy("negocios", pipefy_negocios, function() {
    n <- ler_csv("pipefy_negocios", col_types = readr::cols(
      data_criacao = "D", data_diagnostico = "D", data_proposta = "D", data_fechamento = "D", data_perda = "D", .default = "c"))
    if (!"data_criacao" %in% names(n)) n$data_criacao <- n$data_diagnostico
    n
  }, forcar)
}

# Pipefy de Projetos: card_id, projeto, data_inicio, data_encerramento,
# tipo_encerramento (concluido / cancelado / rescisao / vazio), gerente, executores ("a; b; c")
carregar_projetos <- function(forcar = FALSE) {
  via_pipefy("projetos", pipefy_projetos, function() {
    ler_csv("pipefy_projetos", col_types = readr::cols(
      data_inicio = "D", data_encerramento = "D", .default = "c"))
  }, forcar)
}

# Farol de Alocacao ------------------------------------------------------------------
# Le uma aba da planilha do Farol (Google Sheets no modo gsheets; senao, a copia
# data/farol_<nome>.csv). As colunas sao lidas pela posicao, entao renomear um
# cabecalho na planilha nao quebra o painel; mudar a ordem das colunas quebra.
ler_aba_farol <- function(aba, nome, ncol) {
  df <- NULL
  if (ARMAZENAMENTO == "gsheets") {
    df <- tryCatch(googlesheets4::range_read(FAROL_PLANILHA_ID, sheet = aba, col_types = "c"),
                   error = function(e) { message("Falha ao ler o Farol (", aba, "): ", conditionMessage(e)); NULL })
  }
  if (is.null(df)) {
    caminho <- file.path("data", paste0("farol_", nome, ".csv"))
    if (!file.exists(caminho)) return(NULL)
    df <- readr::read_csv(caminho, col_types = readr::cols(.default = "c"), show_col_types = FALSE,
                          locale = readr::locale(encoding = "UTF-8"))
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  df[, seq_len(min(ncol, ncol(df))), drop = FALSE]
}

parse_data_flex <- function(x) {
  x <- as.character(x); x[is.na(x)] <- ""
  as.Date(lubridate::parse_date_time(x, orders = c("Ymd HMS", "Ymd", "dmY HMS", "dmY HM", "dmY", "dmy"), quiet = TRUE))
}

nivel_farol <- function(texto) {
  t <- ifelse(is.na(texto), "", texto)
  n <- rep(NA_integer_, length(t))
  for (i in seq_len(nrow(FAROL_NIVEIS))) n[is.na(n) & startsWith(t, FAROL_NIVEIS$emoji[i])] <- FAROL_NIVEIS$nivel[i]
  n
}

carregar_farol <- function() {
  h <- ler_aba_farol("Histórico de alocação", "historico", 10)
  historico <- if (is.null(h)) NULL else {
    h <- h[!is.na(h[[1]]) & nzchar(trimws(h[[1]])), ]
    csat_txt <- trimws(h[[10]])
    data.frame(
      projeto = trimws(h[[1]]),
      codigo_projeto = sub("^\\s*(\\d{5}).*$", "\\1", ifelse(grepl("^\\s*\\d{5}", h[[1]]), h[[1]], "")),
      cliente = trimws(sub("^\\s*\\d{5}\\s*-\\s*", "", h[[1]])),
      fase = trimws(h[[2]]), criado_em = parse_data_flex(h[[3]]),
      pessoa = gsub("\\s+", " ", trimws(h[[4]])), funcao = trimws(h[[5]]),
      csat = suppressWarnings(as.numeric(sub(",", ".", csat_txt))),
      csat_sem_resposta = csat_txt %in% "-",
      stringsAsFactors = FALSE)
  }
  m <- ler_aba_farol("Farol", "membros", 7)
  membros <- if (is.null(m)) NULL else {
    m <- m[!is.na(m[[1]]) & nzchar(trimws(m[[1]])), ]
    nv <- suppressWarnings(as.integer(m[[3]]))
    nv[is.na(nv)] <- nivel_farol(m[[2]])[is.na(nv)]
    data.frame(nome = trimws(m[[1]]), nivel = nv, interesse = m[[4]], materias_desejadas = m[[5]],
               atualizado = grepl("\u2714", m[[6]]), ultimo_farol = parse_data_flex(m[[7]]),
               stringsAsFactors = FALSE)
  }
  r <- ler_aba_farol("Respostas", "respostas", 3)
  respostas <- if (is.null(r)) NULL else {
    data.frame(data = parse_data_flex(r[[1]]), nome = trimws(r[[2]]), nivel = nivel_farol(r[[3]]),
               stringsAsFactors = FALSE) |> (\(x) x[!is.na(x$data) & !is.na(x$nivel), ])()
  }
  g <- ler_aba_farol("Geral", "materias", 31)
  materias <- if (is.null(g)) NULL else {
    g <- g[!is.na(g[[1]]) & nzchar(trimws(g[[1]])), ]
    base <- data.frame(nome = trimws(g[[1]]), ultima_alocacao = parse_data_flex(g[[5]]),
                       executados = suppressWarnings(as.integer(g[[6]])),
                       em_execucao = suppressWarnings(as.integer(g[[7]])), stringsAsFactors = FALSE)
    for (j in 8:ncol(g)) base[[paste0("mat_", trimws(names(g)[j]))]] <- suppressWarnings(as.integer(g[[j]]))
    base
  }
  list(historico = historico, membros = membros, respostas = respostas, materias = materias)
}

# CSAT e NPS: card_id, data_resposta, csat (1 a 5), nps (0 a 10)
carregar_qualidade <- function() {
  ler_csv("projetos_qualidade", col_types = readr::cols(data_resposta = "D", csat = "d", nps = "d", .default = "c"))
}

carregar_clima <- function() ler_csv("gestao_clima", col_types = readr::cols(mes = "D", nota_clima = "d"))
carregar_diversidade <- function() ler_csv("gestao_diversidade", col_types = readr::cols(mes = "D", .default = "d"))

carregar_objetivos <- function() ler_csv("objetivos", col_types = readr::cols(.default = "c"))
carregar_planos <- function() ler_csv("planos", col_types = readr::cols(.default = "c"))
carregar_premissas <- function() ler_csv("premissas", col_types = readr::cols(.default = "c"))

COLUNAS_DEMANDAS <- c("id", "nome", "descricao", "diretoria", "plano_id", "responsavel",
                      "prazo", "status", "prioridade", "criado_em", "data_conclusao")

carregar_demandas <- function() {
  d <- ler_tabela("demandas")
  if (!is.null(d)) d[] <- lapply(d, function(x) if (is.list(x)) vapply(x, function(v) paste(v, collapse = ""), "") else as.character(x))
  if (is.null(d) || nrow(d) == 0) {
    d <- as.data.frame(stats::setNames(replicate(length(COLUNAS_DEMANDAS), character(0), simplify = FALSE), COLUNAS_DEMANDAS))
  }
  for (col in setdiff(COLUNAS_DEMANDAS, names(d))) d[[col]] <- NA_character_
  d[is.na(d)] <- ""
  d[, COLUNAS_DEMANDAS]
}

# Pessoas: nome, email (da empresa), slack_id (opcional), ativo, observacao.
# E a lista de responsaveis das demandas e o que o Apps Script usa para achar cada pessoa
# no Slack. No modo Google Sheets, se a aba "pessoas" ainda nao existir na planilha
# de bases, o app cria a aba com o conteudo de data/pessoas.csv.
carregar_pessoas <- function() {
  semente <- function() {
    f <- file.path("data", "pessoas.csv")
    if (!file.exists(f)) return(NULL)
    as.data.frame(readr::read_csv(f, col_types = readr::cols(.default = "c"), show_col_types = FALSE))
  }
  p <- NULL
  if (ARMAZENAMENTO == "gsheets") {
    p <- tryCatch({
      if (!"pessoas" %in% googlesheets4::sheet_names(PLANILHA_ID)) {
        s <- semente()
        googlesheets4::sheet_add(PLANILHA_ID, sheet = "pessoas")
        s[is.na(s)] <- ""
        googlesheets4::range_write(PLANILHA_ID, s, sheet = "pessoas", range = "A1", col_names = TRUE, reformat = FALSE)
        message("Aba pessoas criada na planilha de bases.")
      }
      as.data.frame(googlesheets4::read_sheet(PLANILHA_ID, sheet = "pessoas", col_types = "c"))
    }, error = function(e) { message("Falha ao ler a aba pessoas: ", conditionMessage(e)); NULL })
  }
  if (is.null(p)) p <- semente()
  if (is.null(p) || nrow(p) == 0) return(data.frame(nome = character(), email = character(), ativo = character()))
  p[is.na(p)] <- ""
  p$nome <- gsub("\\s+", " ", trimws(p$nome))
  p <- p[nzchar(p$nome), ]
  if (!"ativo" %in% names(p)) p$ativo <- "Sim"
  p[order(p$nome), ]
}

# Abas editaveis da planilha de bases que o app cria sozinho na primeira vez, a
# partir da copia em data/<nome>.csv. Depois disso, quem manda e a planilha.
garantir_aba <- function(nome) {
  semente <- function() {
    f <- file.path("data", paste0(nome, ".csv"))
    if (!file.exists(f)) return(NULL)
    as.data.frame(readr::read_csv(f, col_types = readr::cols(.default = "c"), show_col_types = FALSE,
                                  locale = readr::locale(encoding = "UTF-8")))
  }
  if (ARMAZENAMENTO != "gsheets") return(semente())
  tryCatch({
    if (!nome %in% googlesheets4::sheet_names(PLANILHA_ID)) {
      s <- semente(); s[is.na(s)] <- ""
      googlesheets4::sheet_add(PLANILHA_ID, sheet = nome)
      googlesheets4::range_write(PLANILHA_ID, s, sheet = nome, range = "A1", col_names = TRUE, reformat = FALSE)
      message("Aba ", nome, " criada na planilha de bases.")
    }
    as.data.frame(googlesheets4::read_sheet(PLANILHA_ID, sheet = nome, col_types = "c"))
  }, error = function(e) { message("Falha ao ler a aba ", nome, ": ", conditionMessage(e)); semente() })
}

# Calendario da equipe: titulo, dia, mes, ano (vazio = todo ano), tipo
# (Aniversário, Data comemorativa, Feriado, Evento ESTAT).
carregar_calendario <- function() {
  c <- garantir_aba("calendario")
  if (is.null(c) || nrow(c) == 0) return(data.frame(titulo = character(), dia = integer(), mes = integer(),
                                                    ano = integer(), tipo = character()))
  c[is.na(c)] <- ""
  data.frame(titulo = trimws(c$titulo), dia = suppressWarnings(as.integer(c$dia)), mes = suppressWarnings(as.integer(c$mes)),
             ano = suppressWarnings(as.integer(c$ano)), tipo = trimws(c$tipo), stringsAsFactors = FALSE) |>
    (\(x) x[!is.na(x$dia) & !is.na(x$mes) & nzchar(x$titulo), ])()
}

# Provas e entregas dos membros: pessoa, nome_no_slack, data (AAAA-MM-DD ou DD/MM/AAAA),
# avaliacao, prioridade (1 a 5; vazio conta como 3), observacao.
carregar_provas <- function() {
  p <- garantir_aba("provas")
  if (is.null(p) || nrow(p) == 0) return(data.frame(pessoa = character(), data = as.Date(character()),
                                                    avaliacao = character(), prioridade = numeric()))
  p[is.na(p)] <- ""
  pr <- suppressWarnings(as.numeric(p$prioridade))
  data.frame(pessoa = gsub("\\s+", " ", trimws(p$pessoa)), data = parse_data_flex(p$data),
             avaliacao = trimws(p$avaliacao), prioridade = ifelse(is.na(pr), 3, pr),
             prioridade_informada = !is.na(pr), stringsAsFactors = FALSE) |>
    (\(x) x[!is.na(x$data) & nzchar(x$pessoa), ])()
}

# Planilhas da Gestao ---------------------------------------------------------------
# Le uma planilha externa (Google Sheets no modo gsheets; senao, a copia em data/).
# Colunas pela posicao. A copia local nao guarda textos livres nem nomes de terceiros.
ler_externa <- function(id, aba, posicoes, nomes, arquivo) {
  df <- NULL
  if (ARMAZENAMENTO == "gsheets") {
    df <- tryCatch({
      g <- as.data.frame(googlesheets4::range_read(id, sheet = aba, col_types = "c"))
      g <- g[, posicoes[posicoes <= ncol(g)], drop = FALSE]
      names(g) <- nomes[seq_len(ncol(g))]
      g
    }, error = function(e) { message("Falha ao ler ", aba, " (", arquivo, "): ", conditionMessage(e)); NULL })
  }
  if (is.null(df)) {
    caminho <- file.path("data", paste0(arquivo, ".csv"))
    if (!file.exists(caminho)) return(NULL)
    df <- as.data.frame(readr::read_csv(caminho, col_types = readr::cols(.default = "c"), show_col_types = FALSE,
                                        locale = readr::locale(encoding = "UTF-8")))
    names(df) <- nomes[seq_len(ncol(df))]
  }
  df[is.na(df)] <- ""
  df
}

nota_sentimento <- function(x) {
  x <- tolower(x); n <- rep(NA_integer_, length(x))
  for (i in seq_len(nrow(SENTIMENTOS))) n[is.na(n) & grepl(SENTIMENTOS$padrao[i], x, perl = TRUE)] <- SENTIMENTOS$nota[i]
  n
}

# Acompanhamento quinzenal: data, nome, diretoria, sentimento (1 a 5), motivacao (1 a 5),
# bom e desafio (listas separadas por virgula), inicio da quinzena.
carregar_acompanhamento <- function() {
  a <- ler_externa(ACOMPANHAMENTO_PLANILHA_ID, "Respostas", c(1, 2, 3, 4, 5, 6, 11, 12),
                   c("carimbo", "nome", "diretoria", "sentimento", "bom", "desafio", "motivacao", "periodo"), "acompanhamento")
  if (is.null(a) || nrow(a) == 0) return(NULL)
  a <- a[nzchar(a$nome), ]
  data.frame(data = parse_data_flex(a$carimbo), nome = gsub("\\s+", " ", trimws(a$nome)), diretoria = trimws(a$diretoria),
             sentimento = nota_sentimento(a$sentimento), motivacao = suppressWarnings(as.numeric(a$motivacao)),
             bom = a$bom, desafio = a$desafio,
             quinzena = parse_data_flex(sub("\\s*-.*$", "", a$periodo)), stringsAsFactors = FALSE) |>
    (\(x) { x$quinzena[is.na(x$quinzena)] <- x$data[is.na(x$quinzena)]; x[!is.na(x$data), ] })()
}

# Infracoes (aba Registro): membro, diretoria, motivo, criacao, vencimento, gravidade, pontos.
categoria_infracao <- function(motivo) {
  m <- tolower(motivo)
  dplyr::case_when(
    grepl("forms|feedback|respondeu|datas de prova", m) ~ "Não respondeu formulário",
    grepl("hora|clockify|expediente", m) ~ "Horas mínimas",
    grepl("falt|atraso|sa[ií]da no meio", m) ~ "Falta ou atraso",
    grepl("planilha|prazo", m) ~ "Entrega fora do prazo",
    grepl("prospec", m) ~ "Meta de prospecção",
    TRUE ~ "Conduta")
}

carregar_infracoes <- function() {
  i <- ler_externa(INFRACOES_PLANILHA_ID, "Registro", 1:8,
                   c("membro", "diretoria", "motivo", "data_criacao", "data_vencimento", "gravidade", "vencido", "pontos"), "infracoes")
  if (is.null(i) || nrow(i) == 0) return(NULL)
  i <- i[nzchar(trimws(i$membro)), ]
  pts <- suppressWarnings(as.numeric(i$pontos))
  padrao <- c("Advertência" = 1, "Leve" = 3, "Média" = 5, "Grave" = 7)
  pts[is.na(pts)] <- padrao[trimws(i$gravidade)][is.na(pts)]
  data.frame(membro = gsub("\\s+", " ", trimws(i$membro)), diretoria = trimws(i$diretoria), motivo = trimws(i$motivo),
             categoria = categoria_infracao(i$motivo), criacao = parse_data_flex(i$data_criacao),
             vencimento = parse_data_flex(i$data_vencimento), gravidade = trimws(i$gravidade),
             pontos = ifelse(is.na(pts), 0, pts), stringsAsFactors = FALSE) |>
    (\(x) x[!is.na(x$criacao), ])()
}

# Fluxo de caixa (aba Registros): data, tipo (Entrada/Saida), categoria, valor, investimento no membro.
carregar_caixa <- function() {
  c <- ler_externa(CAIXA_PLANILHA_ID, "Registros", c(3, 5, 7, 9, 13, 8),
                   c("data", "tipo", "categoria", "valor", "investimento_membro", "especificacao"), "caixa")
  if (!"especificacao" %in% names(c)) c$especificacao <- ""
  if (is.null(c) || nrow(c) == 0) return(NULL)
  valor <- parse_moeda(c$valor)
  inv <- trimws(c$investimento_membro)
  marcado <- inv %in% c("Sim", "Não")
  inferido <- ifelse(c$categoria %in% CATEGORIAS_INVESTIMENTO_MEMBRO, "Sim",
               ifelse(c$categoria %in% CATEGORIAS_NAO_INVESTIMENTO, "Não", "Não classificado"))
  por_especificacao <- grepl(paste(ESPECIFICACOES_INVESTIMENTO_MEMBRO, collapse = "|"), tolower(c$especificacao))
  investimento <- ifelse(por_especificacao, "Sim", ifelse(marcado, inv, inferido))
  data.frame(data = parse_data_flex(c$data), tipo = trimws(c$tipo),
             categoria = ifelse(nzchar(trimws(c$categoria)), trimws(c$categoria), "Sem categoria"),
             valor = valor, investimento = investimento, marcado = marcado | por_especificacao,
             stringsAsFactors = FALSE) |>
    (\(x) x[!is.na(x$data) & !is.na(x$valor), ])()
}

# ---- Ajudantes de periodo --------------------------------------------------------

no_periodo <- function(datas, periodo) !is.na(datas) & datas >= periodo[1] & datas <= periodo[2]

meses_do_periodo <- function(periodo) {
  ini <- lubridate::floor_date(periodo[1], "month")
  fim <- lubridate::floor_date(periodo[2], "month")
  seq(ini, fim, by = "month")
}

rotulo_mes <- function(meses, destaque = NULL) {
  anos <- unique(format(meses, "%Y"))
  r <- MESES_ABREV[as.integer(format(meses, "%m"))]
  if (length(anos) > 1) r <- paste0(r, "/", format(meses, "%y"))
  # Os graficos usam estes atributos para o clique filtrar o mes e para destacar
  # o mes escolhido.
  attr(r, "meses") <- as.character(meses)
  attr(r, "destaque") <- if (length(destaque)) as.character(destaque) else NULL
  r
}

# Meta de faturamento proporcional aos meses do periodo (meta anual / 12 por mes).
meta_faturamento_periodo <- function(metas, periodo) {
  mensal <- metas[["meta_faturamento_anual"]] / 12
  ini <- periodo[1]; fim <- periodo[2]
  meses <- meses_do_periodo(periodo)
  total <- 0
  for (i in seq_along(meses)) {
    m_ini <- meses[i]; m_fim <- lubridate::ceiling_date(m_ini, "month") - 1
    dias_mes <- as.numeric(m_fim - m_ini) + 1
    cobertos <- as.numeric(min(fim, m_fim) - max(ini, m_ini)) + 1
    total <- total + mensal * cobertos / dias_mes
  }
  total
}
