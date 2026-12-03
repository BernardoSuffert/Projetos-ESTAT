# Integracao com o Pipefy ----------------------------------------------------------
# Le os cards dos pipes de Negocios (leads) e de Projetos pela API GraphQL e
# transforma no formato que o dashboard usa. O token e os IDs ficam no .Renviron:
#   PIPEFY_TOKEN=...
#   PIPEFY_PIPE_LEADS=<id do pipe de leads>
#   PIPEFY_PIPE_PROJETOS=<id do pipe de projetos>
# Se o token nao estiver definido, o app usa os dados simulados de data/.
#
# Os nomes das fases e dos campos de cada pipe sao reconhecidos pelas expressoes
# em PIPEFY_REGRAS (abaixo). Rode scripts/explorar_pipefy.R para ver os nomes
# reais e ajuste as expressoes se algo nao for reconhecido.

PIPEFY_URL <- "https://api.pipefy.com/graphql"
PIPEFY_CACHE_HORAS <- as.numeric(Sys.getenv("PIPEFY_CACHE_HORAS", "6"))

PIPEFY_REGRAS <- list(
  # Pipe de Negocios: fases que marcam cada etapa do funil (sem diferenciar maiusculas)
  diagnostico = "diagn",
  proposta    = "propost|precifica",
  fechado     = "fechad|fechament|ganh|contrat|vendid",
  perdido     = "perd|descart|arquiv|cancel",
  # Pipe de Projetos
  execucao    = "execu|andamento|kick|in[ií]cio|desenvolv|an[aá]lise|coleta",
  concluido   = "conclu|finaliz|entreg",
  cancelado   = "cancel",
  rescisao    = "rescis",
  # Campos do card de projeto
  campo_gerente    = "gerente",
  campo_executores = "executor|consultor|aloca|membro|equipe",
  # Campo do card de negocio com o assessor/vendedor (se nao existir, usa os responsaveis do card)
  campo_responsavel = "assessor|vendedor|respons"
)

pipefy_ativo <- function() nzchar(Sys.getenv("PIPEFY_TOKEN"))

pipefy_consulta <- function(query, variaveis = list()) {
  resp <- httr2::request(PIPEFY_URL) |>
    httr2::req_auth_bearer_token(Sys.getenv("PIPEFY_TOKEN")) |>
    httr2::req_body_json(list(query = query, variables = variaveis)) |>
    httr2::req_retry(max_tries = 2) |>
    httr2::req_timeout(60) |>
    httr2::req_error(body = function(r) tryCatch({
      b <- httr2::resp_body_json(r)
      b$errors[[1]]$message %||% b$error_description %||% b$message
    }, error = function(e) NULL)) |>
    httr2::req_perform()
  corpo <- httr2::resp_body_json(resp, simplifyVector = FALSE)
  if (!is.null(corpo$errors)) stop("Pipefy: ", corpo$errors[[1]]$message)
  corpo$data
}

PIPEFY_QUERY_CARDS <- "
query($pipe: ID!, $depois: String) {
  allCards(pipeId: $pipe, first: 50, after: $depois) {
    pageInfo { hasNextPage endCursor }
    edges { node {
      id title createdAt finished_at
      current_phase { name }
      phases_history { phase { name } firstTimeIn lastTimeOut }
      assignees { name }
      fields { name value }
    } }
  }
}"

# Baixa todos os cards de um pipe, com cache em disco para nao chamar a API a cada acesso.
pipefy_cards <- function(pipe_id, forcar = FALSE) {
  cache <- file.path(tempdir(), paste0("pipefy_", pipe_id, ".rds"))
  if (!forcar && file.exists(cache) &&
      difftime(Sys.time(), file.mtime(cache), units = "hours") < PIPEFY_CACHE_HORAS) {
    return(readRDS(cache))
  }
  cards <- list(); depois <- NULL
  repeat {
    d <- pipefy_consulta(PIPEFY_QUERY_CARDS, list(pipe = as.character(pipe_id), depois = depois))
    pagina <- d$allCards
    cards <- c(cards, lapply(pagina$edges, `[[`, "node"))
    if (!isTRUE(pagina$pageInfo$hasNextPage)) break
    depois <- pagina$pageInfo$endCursor
  }
  saveRDS(cards, cache)
  cards
}

# ---- Ajudantes ---------------------------------------------------------------------

pf_data <- function(x) {
  if (is.null(x) || identical(x, "")) return(as.Date(NA))
  as.Date(substr(as.character(x), 1, 10))
}

# Primeira vez que o card entrou numa fase cujo nome casa com a expressao.
pf_entrada <- function(card, regra) {
  h <- card$phases_history
  if (!length(h)) return(as.Date(NA))
  nomes <- vapply(h, function(x) x$phase$name %||% "", "")
  datas <- vapply(h, function(x) as.character(x$firstTimeIn %||% NA), "")
  ok <- grepl(regra, nomes, ignore.case = TRUE) & !is.na(datas)
  if (!any(ok)) return(as.Date(NA))
  min(pf_data(datas[ok]))
}

pf_fase_atual <- function(card) card$current_phase$name %||% ""

# Valor de um campo do card pelo nome (os campos de pessoa vem como '["Nome"]').
pf_campo <- function(card, regra) {
  f <- card$fields
  if (!length(f)) return(NA_character_)
  nomes <- vapply(f, function(x) x$name %||% "", "")
  k <- which(grepl(regra, nomes, ignore.case = TRUE))
  if (!length(k)) return(NA_character_)
  valor <- f[[k[1]]]$value %||% ""
  valor <- gsub('^\\[|\\]$', "", valor)
  valor <- gsub('"', "", valor)
  valor <- gsub("\\s*,\\s*", "; ", valor)
  if (!nzchar(valor)) NA_character_ else valor
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- Transformacoes ---------------------------------------------------------------

pipefy_negocios <- function(forcar = FALSE) {
  cards <- pipefy_cards(Sys.getenv("PIPEFY_PIPE_LEADS"), forcar)
  r <- PIPEFY_REGRAS
  do.call(rbind, lapply(cards, function(cd) {
    data.frame(
      card_id = cd$id, cliente = cd$title %||% "",
      data_criacao = pf_data(cd$createdAt),
      data_diagnostico = pf_entrada(cd, r$diagnostico),
      data_proposta = pf_entrada(cd, r$proposta),
      data_fechamento = pf_entrada(cd, r$fechado),
      data_perda = pf_entrada(cd, r$perdido),
      fase_atual = pf_fase_atual(cd),
      responsavel = {
        resp <- pf_campo(cd, r$campo_responsavel)
        if (is.na(resp)) {
          nomes <- vapply(cd$assignees %||% list(), function(a) a$name %||% "", "")
          resp <- if (length(nomes)) paste(nomes, collapse = "; ") else NA_character_
        }
        resp
      },
      stringsAsFactors = FALSE)
  }))
}

pipefy_projetos <- function(forcar = FALSE) {
  cards <- pipefy_cards(Sys.getenv("PIPEFY_PIPE_PROJETOS"), forcar)
  r <- PIPEFY_REGRAS
  do.call(rbind, lapply(cards, function(cd) {
    concl <- pf_entrada(cd, r$concluido)
    canc <- pf_entrada(cd, r$cancelado)
    resc <- pf_entrada(cd, r$rescisao)
    fins <- c(concluido = concl, cancelado = canc, rescisao = resc)
    fins <- fins[!is.na(fins)]
    tipo <- if (length(fins)) names(fins)[which.min(fins)] else ""
    fim <- if (length(fins)) min(fins) else as.Date(NA)
    inicio <- pf_entrada(cd, r$execucao)
    if (is.na(inicio)) inicio <- pf_data(cd$createdAt)
    responsaveis <- vapply(cd$assignees %||% list(), function(a) a$name %||% "", "")
    gerente <- pf_campo(cd, r$campo_gerente)
    if (is.na(gerente) && length(responsaveis)) gerente <- responsaveis[1]
    executores <- pf_campo(cd, r$campo_executores)
    if (is.na(executores) && length(responsaveis) > 1) executores <- paste(responsaveis[-1], collapse = "; ")
    data.frame(
      card_id = cd$id, projeto = cd$title %||% "",
      data_inicio = inicio, data_encerramento = fim, tipo_encerramento = tipo,
      gerente = gerente, executores = executores, fase_atual = pf_fase_atual(cd),
      stringsAsFactors = FALSE)
  }))
}
