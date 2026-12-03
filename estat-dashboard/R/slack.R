# Aviso imediato no Slack ----------------------------------------------------------
# Quando uma demanda e criada no painel (ou muda de responsavel), o responsavel
# recebe uma mensagem direta do app "Painel ESTAT" com nome, descricao, prazo,
# prioridade e plano. Usa o mesmo token do Apps Script: coloque no .Renviron
#   SLACK_TOKEN=xoxb-...
# Os lembretes diarios continuam no Apps Script da planilha de bases.

PAINEL_URL <- Sys.getenv("ESTAT_PAINEL_URL", "https://seu-usuario.shinyapps.io/estat-dashboard/")

slack_ativo <- function() nzchar(Sys.getenv("SLACK_TOKEN"))

slack_api <- function(metodo, query = NULL, corpo = NULL) {
  req <- httr2::request(paste0(Sys.getenv("SLACK_API_URL", "https://slack.com/api/"), metodo)) |>
    httr2::req_auth_bearer_token(Sys.getenv("SLACK_TOKEN")) |>
    httr2::req_timeout(15)
  if (!is.null(query)) req <- httr2::req_url_query(req, !!!query)
  if (!is.null(corpo)) req <- httr2::req_body_json(req, corpo)
  r <- httr2::resp_body_json(httr2::req_perform(req))
  if (!isTRUE(r$ok)) stop("Slack (", metodo, "): ", r$error %||% "erro desconhecido")
  r
}

# Pessoa da aba "pessoas" correspondente ao nome do responsavel.
pessoa_da_demanda <- function(responsavel, pessoas) {
  if (is.null(pessoas) || nrow(pessoas) == 0) return(NULL)
  k <- which(chave_nome(pessoas$nome) == chave_nome(responsavel))
  if (!length(k)) return(NULL)
  as.list(pessoas[k[1], , drop = FALSE])
}

texto_nova_demanda <- function(d, planos, reatribuida = FALSE) {
  primeiro <- strsplit(trimws(d$responsavel), " ")[[1]][1]
  prazo <- suppressWarnings(as.Date(d$prazo))
  quando <- if (is.na(prazo)) "sem prazo definido" else {
    dias <- as.integer(prazo - Sys.Date())
    paste0(format(prazo, "%d/%m/%Y"), " (",
           if (dias < 0) paste(-dias, if (dias == -1) "dia atrás" else "dias atrás")
           else if (dias == 0) "hoje" else if (dias == 1) "amanhã" else paste("em", dias, "dias"), ")")
  }
  plano <- if (nzchar(d$plano_id %||% "")) {
    nome <- planos$nome[match(d$plano_id, planos$id)]
    paste0(d$plano_id, if (!is.na(nome)) paste0(" · ", nome) else "")
  } else "Demanda pontual"
  linhas <- c(
    if (reatribuida) paste0("Oi, ", primeiro, "! Uma demanda do Painel ESTAT passou para você:")
    else paste0("Oi, ", primeiro, "! Você tem uma nova demanda no Painel ESTAT:"),
    "",
    paste0("*", d$nome, "*"),
    if (nzchar(trimws(d$descricao %||% ""))) paste0(">", gsub("\n", "\n>", trimws(d$descricao))),
    "",
    paste0("• *Prazo:* ", quando),
    paste0("• *Prioridade:* ", d$prioridade),
    paste0("• *Plano de ação:* ", plano),
    paste0("• *Diretoria:* ", d$diretoria),
    paste0("• *Status:* ", d$status),
    "",
    paste0("Você vai receber lembretes perto do prazo. Para atualizar o status: <", PAINEL_URL, "|Abrir o Painel ESTAT>"))
  paste(linhas, collapse = "\n")
}

# Manda o aviso. Devolve list(ok, msg) para o painel mostrar o resultado.
avisar_demanda_slack <- function(d, pessoas, planos, reatribuida = FALSE) {
  if (!slack_ativo()) return(list(ok = FALSE, msg = "o aviso no Slack não saiu: falta SLACK_TOKEN no .Renviron."))
  p <- pessoa_da_demanda(d$responsavel, pessoas)
  if (is.null(p)) return(list(ok = FALSE, msg = paste0("o aviso no Slack não saiu: ", d$responsavel, " não está na aba pessoas.")))
  res <- tryCatch({
    canal <- if (nzchar(p$slack_id %||% "")) p$slack_id else
      slack_api("users.lookupByEmail", query = list(email = p$email))$user$id
    slack_api("chat.postMessage", corpo = list(channel = canal, text = texto_nova_demanda(d, planos, reatribuida),
                                               unfurl_links = FALSE))
    NULL
  }, error = function(e) conditionMessage(e))
  registrar_envio_slack(p, if (is.null(res)) "nova demanda: enviado" else paste("nova demanda: erro:", res))
  if (is.null(res)) list(ok = TRUE, msg = paste0("Aviso enviado para ", p$nome, " no Slack."))
  else list(ok = FALSE, msg = paste0("o aviso no Slack para ", p$nome, " não saiu (", res, ")."))
}

# Mesma aba de registro do Apps Script. O status comeca com "nova demanda", entao
# nao conta como o lembrete diario daquela pessoa.
registrar_envio_slack <- function(p, status) {
  if (ARMAZENAMENTO != "gsheets") return(invisible(FALSE))
  agora <- as.POSIXct(Sys.time(), tz = "America/Sao_Paulo")
  linha <- data.frame(data = format(agora, "%Y-%m-%d", tz = "America/Sao_Paulo"),
                      hora = format(agora, "%H:%M", tz = "America/Sao_Paulo"),
                      pessoa = p$nome, email = p$email %||% "", demandas = 1, status = status)
  tryCatch({
    if ("envios_slack" %in% googlesheets4::sheet_names(PLANILHA_ID))
      googlesheets4::sheet_append(PLANILHA_ID, linha, sheet = "envios_slack")
  }, error = function(e) message("Falha ao registrar envio no Slack: ", conditionMessage(e)))
  invisible(TRUE)
}
