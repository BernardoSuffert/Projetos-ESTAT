# Calculo dos indicadores -------------------------------------------------------
# Todas as funcoes recebem os dados brutos e o periodo (vetor de 2 datas).

data_referencia <- function(periodo) min(periodo[2], Sys.Date())

nps_de <- function(notas) {
  notas <- notas[!is.na(notas)]
  if (length(notas) == 0) return(NA_real_)
  100 * (mean(notas >= 9) - mean(notas <= 6))
}

# Contratos fechados, a partir da planilha de vendas: tira a mensalidade recorrente
# (cliente recorrente, um contrato so, que nao conta como fechamento todo mes), os termos
# aditivos (complementam um contrato que ja existe) e conta cada codigo de projeto
# uma vez, na data da primeira venda dele.
contratos_vendas <- function(v) {
  if (is.null(v) || nrow(v) == 0) return(v)
  k <- v[!v$recorrente & !(tolower(v$termo_aditivo) %in% c("sim", "s")), , drop = FALSE]
  k <- k[order(k$data), , drop = FALSE]
  cod <- ifelse(is.na(k$codigo_projeto), "", k$codigo_projeto)
  k[!nzchar(cod) | !duplicated(cod), , drop = FALSE]
}

calc_vendas <- function(v, periodo, metas) {
  vp <- v[no_periodo(v$data, periodo), ]
  meses <- meses_do_periodo(periodo)
  por_mes <- vapply(meses, function(m) sum(vp$valor[lubridate::floor_date(vp$data, "month") == m]), numeric(1))
  meta_mensal <- metas[["meta_faturamento_anual"]] / 12
  meta_periodo <- meta_faturamento_periodo(metas, periodo)
  total <- sum(vp$valor)
  k <- contratos_vendas(v)
  n_contratos <- sum(no_periodo(k$data, periodo))
  novas <- vp[!vp$recorrente, ]
  aditivos <- vp[!vp$recorrente & tolower(vp$termo_aditivo) %in% c("sim", "s"), ]
  list(
    total = total,
    n_vendas = n_contratos,
    n_aditivos = nrow(aditivos),
    ticket = seguro_div(sum(novas$valor), n_contratos),
    recorrente = sum(vp$valor[vp$recorrente]),
    colaborativo = sum(vp$valor[vp$colaborativo %in% TRUE]),
    meta_anual = metas[["meta_faturamento_anual"]],
    meta_periodo = meta_periodo,
    falta = max(meta_periodo - total, 0),
    atingimento = seguro_div(total, meta_periodo),
    meses = meses,
    por_mes = por_mes,
    acumulado = cumsum(por_mes),
    meta_mensal = rep(meta_mensal, length(meses)),
    meta_acumulada = cumsum(rep(meta_mensal, length(meses)))
  )
}

# Funil: Lead, Diagnostico e Proposta vem do Pipefy, por coorte (leads criados no
# periodo e quantos deles PASSARAM por cada etapa, em qualquer data; quem chegou a
# uma etapa posterior conta como tendo passado pelas anteriores).
# Contrato vem da planilha de vendas (contratos_vendas), pela data da venda no periodo.
calc_negocios <- function(n, periodo, contratos = NULL) {
  meses <- meses_do_periodo(periodo)
  conta_mes <- function(datas) vapply(meses, function(m) sum(lubridate::floor_date(datas, "month") == m, na.rm = TRUE), numeric(1))
  col <- function(nome) if (nome %in% names(n)) n[[nome]] else rep(as.Date(NA), nrow(n))
  fech <- !is.na(col("data_fechamento"))
  prop <- !is.na(col("data_proposta")) | fech
  diag <- !is.na(col("data_diagnostico")) | prop
  perd <- !is.na(col("data_perda")) & !fech
  coorte <- no_periodo(n$data_criacao, periodo)
  d_ok <- col("data_diagnostico")[no_periodo(col("data_diagnostico"), periodo)]
  p_ok <- col("data_proposta")[no_periodo(col("data_proposta"), periodo)]
  if (is.null(contratos)) {
    f_datas <- col("data_fechamento")
    n_contr <- sum(coorte & fech, na.rm = TRUE)
  } else {
    f_datas <- contratos$data
    n_contr <- sum(no_periodo(f_datas, periodo), na.rm = TRUE)
  }
  f_ok <- f_datas[no_periodo(f_datas, periodo)]
  leads_mes <- conta_mes(n$data_criacao[coorte])
  contr_mes <- conta_mes(f_ok)
  list(
    leads = sum(coorte, na.rm = TRUE),
    diagnosticos = sum(coorte & diag, na.rm = TRUE),
    propostas = sum(coorte & prop, na.rm = TRUE),
    contratos = n_contr,
    fechados_pipefy = sum(coorte & fech, na.rm = TRUE),
    so_planilha = if ("origem" %in% names(n)) sum(coorte & n$origem %in% "Só na planilha", na.rm = TRUE) else 0,
    ligados = if ("origem" %in% names(n)) sum(coorte & n$origem %in% "Pipefy e planilha", na.rm = TRUE) else 0,
    perdidos = sum(coorte & perd, na.rm = TRUE),
    em_aberto = sum(coorte & !fech & !perd, na.rm = TRUE),
    conversao = seguro_div(n_contr, sum(coorte, na.rm = TRUE)),
    meses = meses,
    leads_mes = leads_mes,
    diag_mes = conta_mes(d_ok), prop_mes = conta_mes(p_ok), contr_mes = contr_mes,
    conversao_mes = ifelse(leads_mes > 0, contr_mes / leads_mes, NA_real_)
  )
}

# Filtro de pessoa ----------------------------------------------------------------
normalizar_nome <- function(x) tolower(gsub("\\s+", " ", trimws(x)))

# Chave para comparar nomes: minusculas, sem acento, so letras e espacos.
chave_nome <- function(x) {
  x <- tolower(ifelse(is.na(x), "", x))
  x <- chartr("áàâãäéèêëíìîïóòôõöúùûüçñ", "aaaaaeeeeiiiiooooouuuucn", x)
  trimws(gsub("\\s+", " ", gsub("[^a-z ]", " ", x)))
}

# Junta as formas diferentes do mesmo nome (planilha x Pipefy, com ou sem
# sobrenome do meio, acento, espaco duplo). Duas formas sao a mesma pessoa quando:
# a chave e igual; ou primeiro e ultimo nome batem; ou todos os nomes da forma
# curta aparecem na longa (com pelo menos 2 nomes). Um nome so ("Ana") vira a
# forma completa apenas se houver uma unica pessoa com esse primeiro nome.
# Devolve um vetor nomeado: chave -> nome exibido (a forma mais completa).
mapa_pessoas <- function(...) {
  brutos <- unlist(lapply(list(...), pessoas_de))
  brutos <- gsub("\\s+", " ", trimws(brutos))
  brutos <- brutos[nzchar(brutos) & grepl("[[:alpha:]]{2,}", brutos) & !tolower(brutos) %in% c("sim", "não", "nao")]
  if (length(brutos) == 0) return(character())
  ch <- chave_nome(brutos)
  ok <- nzchar(ch) & !duplicated(ch)
  brutos <- brutos[ok]; ch <- ch[ok]
  tokens <- strsplit(ch, " ")
  grupo <- seq_along(ch)
  raiz <- function(i) { while (grupo[i] != i) i <- grupo[i]; i }
  unir <- function(i, j) { a <- raiz(i); b <- raiz(j); if (a != b) grupo[max(a, b)] <<- min(a, b) }
  mesma <- function(a, b) {
    if (length(a) < 2 || length(b) < 2) return(FALSE)
    if (a[1] == b[1] && a[length(a)] == b[length(b)]) return(TRUE)
    curto <- if (length(a) <= length(b)) a else b
    longo <- if (length(a) <= length(b)) b else a
    all(curto %in% longo)
  }
  for (i in seq_along(ch)) for (j in seq_along(ch)) if (i < j && mesma(tokens[[i]], tokens[[j]])) unir(i, j)
  # Nome unico: liga so se o primeiro nome for de uma pessoa so.
  for (i in which(lengths(tokens) == 1)) {
    cand <- which(lengths(tokens) >= 2 & vapply(tokens, `[`, "", 1) == tokens[[i]][1])
    raizes <- unique(vapply(cand, raiz, 1))
    if (length(raizes) == 1) unir(i, raizes)
  }
  g <- vapply(seq_along(ch), raiz, 1)
  exibido <- tapply(seq_along(ch), g, function(ix) {
    ix <- ix[order(-lengths(tokens[ix]), -nchar(brutos[ix]))]
    tools::toTitleCase(brutos[ix[1]])
  })
  stats::setNames(as.character(exibido[as.character(g)]), ch)
}

# Nome exibido de cada nome bruto, segundo o mapa.
pessoa_canonica <- function(x, mapa) {
  k <- chave_nome(x)
  ifelse(k %in% names(mapa), mapa[k], gsub("\\s+", " ", trimws(x)))
}

lista_pessoas <- function(...) sort(unique(unname(mapa_pessoas(...))))

# Mantem as linhas em que a pessoa aparece em alguma das colunas (listas separadas
# por ";"). Com mapa, reconhece as outras formas do mesmo nome.
filtrar_pessoa <- function(df, colunas, pessoa, mapa = NULL) {
  if (is.null(pessoa) || !nzchar(pessoa) || is.null(df) || nrow(df) == 0) return(df)
  alvo <- chave_nome(if (is.null(mapa)) pessoa else pessoa_canonica(pessoa, mapa))
  tem <- rep(FALSE, nrow(df))
  for (cl in intersect(colunas, names(df))) {
    tem <- tem | vapply(strsplit(ifelse(is.na(df[[cl]]), "", df[[cl]]), ";"), function(x) {
      x <- trimws(x)
      if (!is.null(mapa)) x <- pessoa_canonica(x, mapa)
      alvo %in% chave_nome(x)
    }, logical(1))
  }
  df[tem, , drop = FALSE]
}

# Liga os contratos da planilha de vendas aos leads do Pipefy ------------------------
# Para cada contrato (contratos_vendas), procura um card do Pipefy do mesmo cliente,
# criado ate 30 dias depois da venda (o mais proximo antes dela). Se achar, o card
# passa a contar como fechado na data da venda e o lead vai para o assessor da
# planilha. Se nao achar, entra um lead novo "so da planilha", criado na data da venda.
mesmo_cliente <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(FALSE)
  if (a == b) return(TRUE)
  if (min(nchar(a), nchar(b)) >= 6 && (grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE))) return(TRUE)
  utils::adist(a, b) / max(nchar(a), nchar(b)) <= 0.12
}

combinar_leads <- function(n, vendas) {
  if (is.null(n)) n <- data.frame()
  if (!"origem" %in% names(n)) n$origem <- rep("Pipefy", nrow(n))
  if (!"codigo_projeto" %in% names(n)) n$codigo_projeto <- rep(NA_character_, nrow(n))
  for (cl in c("data_criacao", "data_diagnostico", "data_proposta", "data_fechamento", "data_perda"))
    if (!cl %in% names(n)) n[[cl]] <- rep(as.Date(NA), nrow(n))
  if (!"responsavel" %in% names(n)) n$responsavel <- rep(NA_character_, nrow(n))
  k <- contratos_vendas(vendas)
  if (is.null(k) || nrow(k) == 0) return(n)
  # Vendas de antes do Pipefy existir nao viram lead (senao a conversao desses anos seria 100%).
  inicio_pipefy <- suppressWarnings(min(n$data_criacao, na.rm = TRUE))
  if (is.finite(inicio_pipefy)) k <- k[k$data >= inicio_pipefy, , drop = FALSE]
  if (nrow(k) == 0) return(n)
  ch_card <- chave_nome(n$cliente)
  usado <- rep(FALSE, nrow(n))
  novos <- list()
  for (i in seq_len(nrow(k))) {
    ck <- chave_nome(k$cliente[i])
    cand <- which(!usado & !is.na(n$data_criacao) & n$data_criacao <= k$data[i] + 30)
    cand <- cand[vapply(cand, function(j) mesmo_cliente(ck, ch_card[j]), logical(1))]
    assessor <- k$assessor[i]
    tem_assessor <- !is.na(assessor) && nzchar(assessor)
    if (length(cand)) {
      j <- cand[which.max(n$data_criacao[cand])]
      usado[j] <- TRUE
      n$data_fechamento[j] <- k$data[i]
      n$data_perda[j] <- as.Date(NA)
      n$origem[j] <- "Pipefy e planilha"
      n$codigo_projeto[j] <- k$codigo_projeto[i]
      if (tem_assessor) n$responsavel[j] <- assessor
    } else {
      novos[[length(novos) + 1]] <- data.frame(
        card_id = paste0("planilha-", k$codigo_projeto[i] %||% i), cliente = k$cliente[i],
        data_criacao = k$data[i], data_diagnostico = k$data[i], data_proposta = k$data[i],
        data_fechamento = k$data[i], data_perda = as.Date(NA), fase_atual = "Venda na planilha",
        responsavel = if (tem_assessor) assessor else NA_character_, origem = "Só na planilha",
        codigo_projeto = k$codigo_projeto[i], stringsAsFactors = FALSE)
    }
  }
  if (length(novos)) {
    extra <- do.call(rbind, novos)
    for (cl in setdiff(names(n), names(extra))) extra[[cl]] <- NA
    n <- rbind(n, extra[, names(n)])
  }
  n
}

pessoas_de <- function(texto) {
  x <- trimws(unlist(strsplit(paste(texto[!is.na(texto)], collapse = ";"), ";")))
  x[nzchar(x)]
}

calc_projetos <- function(p, periodo) {
  ref <- data_referencia(periodo)
  ativo_em <- function(d) p$data_inicio <= d & (is.na(p$data_encerramento) | p$data_encerramento > d)
  ativos_ref <- p[ativo_em(ref), ]
  no_p <- function(datas) no_periodo(datas, periodo)
  ativos_periodo <- p[p$data_inicio <= periodo[2] & (is.na(p$data_encerramento) | p$data_encerramento >= periodo[1]), ]
  meses <- meses_do_periodo(periodo)
  por_mes <- function(filtro_datas) vapply(meses, function(m) sum(lubridate::floor_date(filtro_datas, "month") == m, na.rm = TRUE), numeric(1))
  enc <- p$tipo_encerramento
  list(
    em_andamento = nrow(ativos_ref),
    concluidos = sum(enc %in% "concluido" & no_p(p$data_encerramento)),
    iniciados = sum(no_p(p$data_inicio)),
    cancelados = sum(enc %in% "cancelado" & no_p(p$data_encerramento)),
    rescisoes = sum(enc %in% "rescisao" & no_p(p$data_encerramento)),
    gerentes_agora = length(unique(ativos_ref$gerente[!is.na(ativos_ref$gerente)])),
    executores_agora = length(unique(pessoas_de(ativos_ref$executores))),
    aloc_gerentes = sum(!is.na(ativos_periodo$gerente)),
    aloc_executores = length(pessoas_de(ativos_periodo$executores)),
    meses = meses,
    iniciados_mes = por_mes(p$data_inicio[no_p(p$data_inicio)]),
    concluidos_mes = por_mes(p$data_encerramento[enc %in% "concluido" & no_p(p$data_encerramento)]),
    cancelados_mes = por_mes(p$data_encerramento[enc %in% c("cancelado", "rescisao") & no_p(p$data_encerramento)]),
    andamento_mes = vapply(meses, function(m) {
      fim_mes <- min(lubridate::ceiling_date(m, "month") - 1, Sys.Date())
      sum(ativo_em(fim_mes))
    }, numeric(1))
  )
}

calc_qualidade <- function(q, p, periodo) {
  qp <- q[no_periodo(q$data_resposta, periodo), ]
  concl <- p$card_id[p$tipo_encerramento %in% "concluido" & no_periodo(p$data_encerramento, periodo)]
  meses <- meses_do_periodo(periodo)
  mes_q <- lubridate::floor_date(qp$data_resposta, "month")
  list(
    csat = if (nrow(qp)) mean(qp$csat, na.rm = TRUE) else NA,
    nps = nps_de(qp$nps),
    n_resp = nrow(qp),
    elegiveis = length(concl),
    com_csat = sum(concl %in% q$card_id),
    cobertura = seguro_div(sum(concl %in% q$card_id), length(concl)),
    meses = meses,
    csat_mes = vapply(meses, function(m) { x <- qp$csat[mes_q == m]; if (length(x)) mean(x) else NA }, numeric(1)),
    nps_mes = vapply(meses, function(m) nps_de(qp$nps[mes_q == m]), numeric(1))
  )
}

calc_gestao <- function(clima, divers, periodo) {
  meses <- meses_do_periodo(periodo)
  cp <- clima[clima$mes %in% meses, ]
  dp <- divers[divers$mes %in% meses, ]
  ult <- if (nrow(dp)) dp[which.max(dp$mes), ] else NULL
  list(
    clima = if (nrow(cp)) mean(cp$nota_clima) else NA,
    clima_meses = cp$mes, clima_vals = cp$nota_clima,
    div_atual = if (!is.null(ult)) ult$membros_diversidade else NA,
    div_meta = if (!is.null(ult)) ult$meta else NA,
    div_meses = dp$mes, div_vals = dp$membros_diversidade, div_metas = dp$meta
  )
}

# Demandas: status exibido (Atrasada e derivado do prazo) e texto do Slack.
preparar_demandas <- function(d, planos, hoje = Sys.Date()) {
  # Tambem roda com zero demandas (aba vazia na planilha): as colunas calculadas
  # precisam existir para os cartoes, filtros e tabela funcionarem.
  d[] <- lapply(d, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  prazo <- as.Date(ifelse(d$prazo == "", NA_character_, d$prazo))
  concl <- d$status == "Concluída"
  d$atrasada <- !concl & !is.na(prazo) & prazo < hoje
  d$status_exibido <- ifelse(d$atrasada, "Atrasada", d$status)
  dias <- as.numeric(prazo - hoje)
  d$slack <- ifelse(concl, "Sem lembrete",
             ifelse(d$atrasada, "Cobrança no Slack",
             ifelse(is.na(dias), "Sem prazo",
             ifelse(dias == 0, "Lembrete hoje",
             ifelse(dias <= 7, paste0("Lembrete em ", dias, ifelse(dias == 1, " dia", " dias")), "Lembrete agendado")))))
  d$objetivo_id <- planos$objetivo_id[match(d$plano_id, planos$id)]
  d$objetivo_id[is.na(d$objetivo_id)] <- ""
  d$dias_prazo <- dias
  d
}

# Farol de Alocacao --------------------------------------------------------------------
# Um projeto por linha, a partir do historico de alocacao. A data de referencia do
# projeto e o encerramento no Pipefy de Projetos (ligado pelo codigo ou pelo nome do
# cliente); se nao achar, usa a data de criacao da planilha.
projetos_farol <- function(h, pipefy = NULL) {
  if (is.null(h) || nrow(h) == 0) return(NULL)
  ps <- split(h, factor(h$projeto, levels = unique(h$projeto)))
  pf <- do.call(rbind, lapply(ps, function(x) {
    ger <- unique(x$pessoa[x$funcao %in% "Gerente"]); alo <- unique(x$pessoa[!x$funcao %in% "Gerente"])
    cs <- x$csat[!is.na(x$csat)]
    data.frame(projeto = x$projeto[1], codigo_projeto = x$codigo_projeto[1], cliente = x$cliente[1],
               fase = x$fase[1], criado_em = x$criado_em[1],
               csat = if (length(cs)) cs[1] else NA_real_, sem_resposta = any(x$csat_sem_resposta),
               gerentes = paste(ger, collapse = "; "), alocados = paste(alo, collapse = "; "),
               pessoas = paste(unique(x$pessoa), collapse = "; "), stringsAsFactors = FALSE)
  }))
  rownames(pf) <- NULL
  pf$data_fim <- as.Date(NA)
  if (!is.null(pipefy) && nrow(pipefy)) {
    tit <- chave_nome(pipefy$projeto)
    for (i in seq_len(nrow(pf))) {
      j <- if (nzchar(pf$codigo_projeto[i])) which(grepl(pf$codigo_projeto[i], pipefy$projeto, fixed = TRUE)) else integer()
      if (!length(j)) j <- which(vapply(tit, function(t) mesmo_cliente(chave_nome(pf$cliente[i]), t), logical(1)))
      if (length(j)) pf$data_fim[i] <- suppressWarnings(max(pipefy$data_encerramento[j], na.rm = TRUE))
    }
    pf$data_fim[!is.finite(pf$data_fim)] <- NA
  }
  pf$data_ref <- pf$data_fim
  pf$data_ref[is.na(pf$data_ref)] <- pf$criado_em[is.na(pf$data_ref)]
  pf
}

calc_qualidade_farol <- function(pf, periodo) {
  meses <- meses_do_periodo(periodo)
  if (is.null(pf) || nrow(pf) == 0) return(list(csat = NA, n_resp = 0, elegiveis = 0, com_csat = 0, sem_resposta = 0,
    cobertura = NA, meses = meses, csat_mes = rep(NA_real_, length(meses)), nps = NA))
  no_p <- no_periodo(pf$data_ref, periodo)
  com <- no_p & !is.na(pf$csat)
  concl <- no_p & pf$fase %in% "Concluído"
  mes_r <- lubridate::floor_date(pf$data_ref, "month")
  list(
    csat = if (any(com)) mean(pf$csat[com]) else NA,
    n_resp = sum(com),
    elegiveis = sum(concl),
    com_csat = sum(concl & !is.na(pf$csat)),
    sem_resposta = sum(concl & is.na(pf$csat)),
    cobertura = seguro_div(sum(concl & !is.na(pf$csat)), sum(concl)),
    meses = meses,
    csat_mes = vapply(meses, function(m) { x <- pf$csat[com & mes_r == m]; if (length(x)) mean(x) else NA }, numeric(1)),
    nps = NA
  )
}

calc_farol <- function(membros, respostas, periodo) {
  meses <- meses_do_periodo(periodo)
  niv <- if (is.null(membros)) integer() else membros$nivel
  rp <- if (is.null(respostas)) NULL else respostas[no_periodo(respostas$data, periodo), ]
  mes_r <- if (is.null(rp)) as.Date(character()) else lubridate::floor_date(rp$data, "month")
  por_nivel <- lapply(FAROL_NIVEIS$nivel, function(k) vapply(meses, function(m) {
    tot <- sum(mes_r == m); if (tot == 0) NA else sum(mes_r == m & rp$nivel == k) / tot
  }, numeric(1)))
  names(por_nivel) <- FAROL_NIVEIS$rotulo
  list(
    total = length(niv),
    contagem = vapply(FAROL_NIVEIS$nivel, function(k) sum(niv == k, na.rm = TRUE), numeric(1)),
    disponiveis = sum(niv <= 2, na.rm = TRUE),
    atualizados = if (is.null(membros)) 0 else sum(membros$atualizado),
    meses = meses, por_nivel = por_nivel,
    respostas_mes = vapply(meses, function(m) sum(mes_r == m), numeric(1))
  )
}

# Calendario da equipe ------------------------------------------------------------------
# Transforma as linhas do calendario (dia/mes, com ou sem ano) em datas dentro de [inicio, fim].
datas_calendario <- function(cal, inicio, fim) {
  if (is.null(cal) || nrow(cal) == 0) return(data.frame(data = as.Date(character()), titulo = character(), tipo = character()))
  anos <- seq(as.integer(format(inicio, "%Y")), as.integer(format(fim, "%Y")))
  out <- do.call(rbind, lapply(seq_len(nrow(cal)), function(i) {
    a <- if (is.na(cal$ano[i])) anos else cal$ano[i]
    d <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", a, cal$mes[i], cal$dia[i])))
    d <- d[!is.na(d) & d >= inicio & d <= fim]
    if (!length(d)) return(NULL)
    data.frame(data = d, titulo = cal$titulo[i], tipo = cal$tipo[i], stringsAsFactors = FALSE)
  }))
  if (is.null(out)) return(data.frame(data = as.Date(character()), titulo = character(), tipo = character()))
  out[order(out$data, out$tipo != "Feriado", out$titulo), ]
}

# Carga de provas por dia: soma das prioridades, pessoas com algo no dia e pessoas
# com prova importante (prioridade 4 ou 5).
carga_provas <- function(pv, inicio = NULL, fim = NULL, pessoa = "") {
  if (!is.null(inicio)) pv <- pv[pv$data >= inicio & pv$data <= fim, ]
  if (nzchar(pessoa)) pv <- pv[chave_nome(pv$pessoa) == chave_nome(pessoa), ]
  if (nrow(pv) == 0) return(data.frame(data = as.Date(character()), carga = numeric(), pessoas = integer(),
                                       altas = integer(), detalhe = character()))
  dias <- split(pv, pv$data)
  do.call(rbind, lapply(dias, function(x) {
    x <- x[order(-x$prioridade, x$pessoa), ]
    data.frame(data = x$data[1], carga = sum(x$prioridade), pessoas = length(unique(x$pessoa)),
               altas = length(unique(x$pessoa[x$prioridade >= 4])),
               detalhe = paste0(x$pessoa, ": ", x$avaliacao, " (", x$prioridade, ")", collapse = "<br>"),
               stringsAsFactors = FALSE)
  }))
}

# Semanas (segunda a domingo) com mais pessoas em prova importante.
semanas_carregadas <- function(pv, inicio, fim, n = 5) {
  pv <- pv[pv$data >= inicio & pv$data <= fim & pv$prioridade >= 4, ]
  if (nrow(pv) == 0) return(NULL)
  pv$semana <- lubridate::floor_date(pv$data, "week", week_start = 1)
  s <- do.call(rbind, lapply(split(pv, pv$semana), function(x)
    data.frame(semana = x$semana[1], pessoas = length(unique(x$pessoa)), provas = nrow(x))))
  s <- s[order(-s$pessoas, s$semana), ]
  utils::head(s, n)
}

# Gestao: diretoria de cada pessoa ---------------------------------------------------
# Fonte, nesta ordem: coluna "diretoria" da aba pessoas (se existir), ultima resposta
# do acompanhamento quinzenal, ultima infracao registrada.
mapa_gestao <- function(d) {
  nomes <- c(d$pessoas$nome, d$acompanhamento$nome, d$infracoes$membro)
  m <- mapa_pessoas(nomes)
  chave <- function(x) chave_nome(pessoa_canonica(x, m))
  dir <- character()
  acrescenta <- function(n, dd, datas = NULL) {
    if (!length(n)) return()
    ord <- if (is.null(datas)) seq_along(n) else order(datas)
    for (k in ord) if (nzchar(dd[k] %||% "")) dir[chave(n[k])] <<- dd[k]
  }
  if (!is.null(d$infracoes)) acrescenta(d$infracoes$membro, d$infracoes$diretoria, d$infracoes$criacao)
  if (!is.null(d$acompanhamento)) acrescenta(d$acompanhamento$nome, d$acompanhamento$diretoria, d$acompanhamento$data)
  if ("diretoria" %in% names(d$pessoas)) acrescenta(d$pessoas$nome, d$pessoas$diretoria)
  membros <- d$pessoas$nome[!tolower(d$pessoas$ativo %||% "sim") %in% c("não", "nao", "n")]
  list(mapa = m, diretoria = dir, chave = chave, membros = membros,
       diretoria_de = function(x) { r <- unname(dir[chave(x)]); r[is.na(r)] <- "Sem diretoria"; r })
}

calc_acompanhamento <- function(a, periodo) {
  vazio <- list(n = 0, bem_estar = NA, motivacao = NA, mal = NA, quinzenas = as.Date(character()), resp_ultima = 0,
                ultima = NA, serie = NULL, bom = NULL, desafio = NULL, respondentes = 0)
  if (is.null(a) || nrow(a) == 0) return(vazio)
  ap <- a[no_periodo(a$quinzena, periodo), ]
  if (nrow(ap) == 0) return(vazio)
  qz <- sort(unique(ap$quinzena))
  serie <- do.call(rbind, lapply(qz, function(q) {
    x <- ap[ap$quinzena == q, ]
    cbind(data.frame(quinzena = q, n = nrow(x), bem_estar = mean(x$sentimento, na.rm = TRUE),
                     motivacao = mean(x$motivacao, na.rm = TRUE)),
          as.data.frame(t(vapply(SENTIMENTOS$nota, function(k) mean(x$sentimento == k, na.rm = TRUE), numeric(1))),
                        col.names = SENTIMENTOS$rotulo))
  }))
  names(serie)[5:9] <- SENTIMENTOS$rotulo
  # Ultima quinzena com respostas suficientes (a quinzena aberta costuma ter poucas).
  ok <- serie$n >= max(3, 0.3 * max(serie$n))
  ult <- if (any(ok)) serie[max(which(ok)), ] else serie[nrow(serie), ]
  conta <- function(txt) {
    t <- trimws(unlist(strsplit(txt[nzchar(txt)], ",")))
    t <- sub("^Fala de clareza", "Falta de clareza", t)
    t <- t[nzchar(t)]
    if (!length(t)) return(NULL)
    tb <- sort(table(t), decreasing = TRUE)
    data.frame(item = names(tb), n = as.integer(tb), pct = as.integer(tb) / nrow(ap), stringsAsFactors = FALSE)
  }
  serie <- serie[ok, , drop = FALSE]   # graficos sem as quinzenas com poucas respostas
  list(n = nrow(ap), bem_estar = mean(ap$sentimento, na.rm = TRUE), motivacao = mean(ap$motivacao, na.rm = TRUE),
       mal = mean(ap$sentimento <= 2, na.rm = TRUE), quinzenas = qz, ultima = ult$quinzena, resp_ultima = ult$n,
       ult_bem_estar = ult$bem_estar, ult_mal = sum(ap$quinzena == ult$quinzena & ap$sentimento <= 2, na.rm = TRUE),
       serie = serie, bom = conta(ap$bom), desafio = conta(ap$desafio), respondentes = length(unique(ap$nome)))
}

# Infracoes: ativas na data de referencia (criada ate a data e ainda nao vencida).
calc_infracoes <- function(inf, periodo, chaves_membros, chave) {
  ref <- data_referencia(periodo)
  n_membros <- length(unique(chaves_membros))
  if (is.null(inf) || nrow(inf) == 0) return(list(ativas = 0, pontos = 0, media = NA, sem = n_membros, n_membros = n_membros,
                                                   no_periodo = 0, por_categoria = NULL, por_mes = NULL, meses = meses_do_periodo(periodo)))
  at <- inf[inf$criacao <= ref & (is.na(inf$vencimento) | inf$vencimento > ref), ]
  at$chave <- chave(at$membro)
  at_m <- at[at$chave %in% chaves_membros, ]
  ip <- inf[no_periodo(inf$criacao, periodo), ]
  meses <- meses_do_periodo(periodo)
  grav <- c("Advertência", "Leve", "Média", "Grave")
  por_mes <- lapply(stats::setNames(grav, grav), function(g)
    vapply(meses, function(m) sum(ip$gravidade == g & lubridate::floor_date(ip$criacao, "month") == m), numeric(1)))
  cat <- if (nrow(ip)) sort(table(ip$categoria), decreasing = TRUE) else NULL
  list(ativas = nrow(at), pontos = sum(at$pontos), pontos_membros = sum(at_m$pontos),
       media = seguro_div(sum(at_m$pontos), n_membros), com = length(unique(at_m$chave)),
       sem = n_membros - length(unique(at_m$chave)), n_membros = n_membros, no_periodo = nrow(ip),
       por_categoria = if (is.null(cat)) NULL else data.frame(item = names(cat), n = as.integer(cat), stringsAsFactors = FALSE),
       por_mes = por_mes, meses = meses, ativas_df = at_m)
}

# Fluxo de caixa no periodo. Transferencias entre contas ficam fora das entradas e saidas.
calc_caixa <- function(cx, periodo) {
  meses <- meses_do_periodo(periodo)
  if (is.null(cx) || nrow(cx) == 0) return(NULL)
  cp <- cx[no_periodo(cx$data, periodo) & cx$categoria != "Transferência bancária", ]
  ent <- cp[cp$tipo == "Entrada", ]; sai <- cp[cp$tipo == "Saída", ]
  gasto <- -sum(sai$valor)
  inv <- -sum(sai$valor[sai$investimento == "Sim"])
  nao_cl <- -sum(sai$valor[sai$investimento == "Não classificado"])
  cats <- if (nrow(sai)) {
    g <- stats::aggregate(valor ~ categoria, data = transform(sai, valor = -valor), FUN = sum)
    g$membro <- vapply(g$categoria, function(k) {
      v <- sai$investimento[sai$categoria == k]; if (all(v == "Sim")) "Sim" else if (any(v == "Sim")) "Parte" else if (all(v == "Não classificado")) "Não classificado" else "Não"
    }, "")
    g[order(-g$valor), ]
  } else NULL
  mes <- function(df) vapply(meses, function(m) sum(abs(df$valor[lubridate::floor_date(df$data, "month") == m])), numeric(1))
  list(entradas = sum(ent$valor), saidas = gasto, saldo = sum(ent$valor) - gasto,
       investido = inv, pct_membro = seguro_div(inv, gasto), nao_classificado = nao_cl,
       inferidas = sum(!sai$marcado), linhas_saida = nrow(sai),
       categorias = cats, meses = meses, entradas_mes = mes(ent), saidas_mes = mes(sai),
       membro_mes = mes(sai[sai$investimento == "Sim", ]))
}
