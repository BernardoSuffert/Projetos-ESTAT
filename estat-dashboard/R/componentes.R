# Formatacao ---------------------------------------------------------------------

fmt_num <- function(x, dig = 0) {
  if (length(x) == 0) return("0")
  r <- formatC(x, format = "f", digits = dig, big.mark = ".", decimal.mark = ",")
  r[is.na(x)] <- "0"
  r
}
fmt_moeda <- function(x, dig = 0) paste0("R$ ", fmt_num(x, dig))
fmt_pct <- function(x, dig = 0) paste0(fmt_num(100 * x, dig), "%")
como_data <- function(d) {
  if (inherits(d, "Date")) return(d)
  d <- as.character(d); d[!nzchar(d)] <- NA
  as.Date(d)
}
fmt_data <- function(d) { x <- format(como_data(d), "%d/%m/%Y"); x[is.na(x)] <- ""; x }
fmt_data_curta <- function(d) { x <- format(como_data(d), "%d/%m"); x[is.na(x)] <- ""; x }
seguro_div <- function(a, b) ifelse(is.na(b) | b == 0, 0, a / b)

# Componentes visuais ------------------------------------------------------------

chip_fonte <- function(fonte) {
  f <- FONTES[[fonte]]
  if (is.null(f)) return(NULL)
  classe <- switch(f$situacao,
    a_enviar = "chip-fonte chip-pendente",
    sem_acesso = "chip-fonte chip-reservado",
    simulado = "chip-fonte chip-simulado",
    "chip-fonte")
  rotulo <- switch(f$situacao, a_enviar = "Dados a enviar", sem_acesso = "Aguardando acesso",
                   simulado = "Dados simulados", f$rotulo)
  tags$span(class = classe, title = f$rotulo, rotulo)
}

pill_status <- function(status) {
  classe <- switch(status,
    "Batida" = "pill pill-ok",
    "Concluída" = "pill pill-ok",
    "Atrasada" = "pill pill-alerta",
    "Não iniciada" = "pill pill-neutro",
    "pill")
  tags$span(class = classe, status)
}

barra_progresso <- function(frac, classe = "") {
  frac <- max(0, min(1, ifelse(is.na(frac), 0, frac)))
  tags$div(class = paste("barra", classe),
           tags$div(class = "barra-preench", style = sprintf("width:%.1f%%", 100 * frac)))
}

card_kpi <- function(rotulo, valor, sub = NULL, fonte = NULL, status = NULL,
                     progresso = NULL, alerta = FALSE, ajuda = NULL) {
  reservado <- !is.null(fonte) && identical(FONTES[[fonte]]$situacao, "sem_acesso")
  tags$div(
    class = paste("card-kpi", if (reservado) "card-reservado"),
    tags$div(class = "card-topo",
             tags$span(class = "card-rotulo", rotulo, if (!is.null(ajuda)) tags$span(class = "ajuda", title = ajuda, "?")),
             if (!is.null(status)) pill_status(status)),
    tags$span(class = paste("card-valor", if (isTRUE(alerta)) "valor-alerta", if (reservado) "valor-vazio"),
              if (reservado) "Sem dados" else valor),
    if (!is.null(progresso) && !reservado) barra_progresso(progresso, if (identical(status, "Batida")) "barra-ok"),
    if (!is.null(sub)) tags$span(class = "card-sub", sub),
    chip_fonte(fonte)
  )
}

secao <- function(titulo, nota = NULL, ..., classe_grade = "grade-cards") {
  tags$section(class = "secao",
    tags$div(class = "secao-cab",
             tags$h2(titulo),
             if (!is.null(nota)) tags$span(class = "secao-nota", nota)),
    tags$div(class = classe_grade, ...))
}

card_grafico <- function(titulo, fonte, conteudo, legenda = NULL) {
  tags$section(class = "card-grafico",
    tags$div(class = "card-grafico-cab", tags$h3(titulo), chip_fonte(fonte)),
    conteudo,
    legenda)
}

legenda <- function(itens) {
  tags$div(class = "legenda", lapply(names(itens), function(n) {
    cor <- itens[[n]]
    tags$span(class = "legenda-item", role = "button", tabindex = "0",
              title = "Clique para mostrar ou esconder esta série",
              tags$span(class = if (grepl("^linha:", cor)) "legenda-linha" else "legenda-cor",
                        style = sprintf("background:%s", sub("^linha:", "", cor))), n)
  }))
}

rodape_pagina <- function(ns, linhas_calculo, graficos = TRUE) {
  if (graficos) linhas_calculo <- c(linhas_calculo,
    "Gráficos: clique numa barra ou ponto para filtrar a página por aquele mês (o mês fica destacado e os gráficos continuam mostrando o período inteiro); clique de novo no mesmo mês ou em Voltar ao período para desfazer. Clique num item da legenda para esconder ou mostrar a série.")
  tags$footer(class = "rodape-pagina",
    tags$details(class = "calculo",
      tags$summary("Como os números são calculados"),
      tags$ul(lapply(linhas_calculo, tags$li))),
    actionButton(ns("sugerir"), "Sugerir novo indicador", class = "btn-secundario", icon = icon("plus"))
  )
}

modal_sugestao <- function(ns, diretoria_padrao) {
  modalDialog(
    title = "Sugerir novo indicador",
    textInput(ns("sug_nome"), "Seu nome (opcional)"),
    selectInput(ns("sug_dir"), "Diretoria", choices = c("Geral", DIRETORIAS), selected = diretoria_padrao),
    textInput(ns("sug_indicador"), "Nome do indicador sugerido"),
    textAreaInput(ns("sug_desc"), "Descrição", rows = 3),
    textAreaInput(ns("sug_just"), "Por que ele é importante?", rows = 3),
    footer = tagList(modalButton("Cancelar"), actionButton(ns("sug_enviar"), "Enviar sugestão", class = "btn-principal")),
    easyClose = TRUE
  )
}

# Servidor comum do botao "Sugerir novo indicador".
servidor_sugestao <- function(input, session, diretoria_padrao) {
  ns <- session$ns
  observeEvent(input$sugerir, showModal(modal_sugestao(ns, diretoria_padrao)))
  observeEvent(input$sug_enviar, {
    if (!nzchar(trimws(input$sug_indicador))) {
      showNotification("Dê um nome ao indicador.", type = "warning"); return()
    }
    s <- ler_tabela("sugestoes")
    if (is.null(s)) s <- data.frame(data = character(), nome = character(), diretoria = character(),
                                    indicador = character(), descricao = character(), justificativa = character())
    novo <- data.frame(data = as.character(Sys.Date()), nome = input$sug_nome, diretoria = input$sug_dir,
                       indicador = input$sug_indicador, descricao = input$sug_desc, justificativa = input$sug_just)
    if (!salvar_com_aviso("sugestoes", rbind(s, novo))) return()
    removeModal()
    showNotification("Sugestão enviada. Obrigado!", type = "message")
  })
}

# Aviso no topo da pagina quando o Pipefy nao foi lido e os numeros sao simulados.
aviso_fonte_simulada <- function(fontes) {
  sim <- Filter(function(f) identical(FONTES[[f]]$situacao, "simulado"), fontes)
  if (length(sim) == 0) return(NULL)
  tags$div(class = "aviso-simulado",
    tags$strong("Atenção: os números do Pipefy nesta página são simulados."),
    lapply(sim, function(f) tags$div(paste0(FONTES[[f]]$rotulo, ": ", FONTES[[f]]$erro %||% "motivo desconhecido."))),
    tags$div("Depois de corrigir, clique em Atualizar dados no menu."))
}

`%|NA|%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a) || !nzchar(a)) b else a

# "1 contrato", "3 contratos"
plural <- function(n, singular, plural = paste0(singular, "s")) paste(n, if (isTRUE(n == 1)) singular else plural)

# Grava e avisa: se a planilha recusar a gravacao, mostra o erro e devolve FALSE
# (o formulario continua aberto para a pessoa nao perder o que digitou).
salvar_com_aviso <- function(nome, df) {
  tryCatch({ salvar_tabela(nome, df); TRUE }, error = function(e) {
    showNotification(paste0("Não foi possível gravar na planilha (", nome, "): ", conditionMessage(e)),
                     type = "error", duration = NULL)
    FALSE
  })
}

# Onde as edicoes do dashboard estao sendo gravadas.
aviso_armazenamento <- function() {
  url <- paste0("https://docs.google.com/spreadsheets/d/", PLANILHA_ID, "/edit")
  if (identical(ARMAZENAMENTO, "gsheets")) {
    return(tags$div(class = "aviso-gravacao aviso-ok",
      icon("circle-check"), "Demandas, planos e sugestões são gravados na planilha ",
      tags$a(href = url, target = "_blank", "Painel ESTAT · Bases"), "."))
  }
  tags$div(class = "aviso-simulado",
    tags$strong("Atenção: as edições desta página não estão indo para a planilha."),
    tags$div("Demandas, planos e sugestões estão sendo gravados só nos arquivos da pasta data/ deste computador, e a planilha ",
             tags$a(href = url, target = "_blank", "Painel ESTAT · Bases"), " não recebe nada."),
    tags$div(paste0("Motivo: ", ARMAZENAMENTO_INFO$motivo %||% "desconhecido.")),
    tags$div("Depois de corrigir, reinicie o app. Para levar para a planilha o que já foi gravado aqui, rode source(\"scripts/enviar_csv_para_planilha.R\")."))
}

# Valor do cartao: "Sem dados" quando a fonte ainda nao tem linhas.
ou_sem_dados <- function(x, texto) if (length(x) == 0 || is.na(x)) "Sem dados" else texto

# Dia da semana em portugues, sem depender do idioma do computador.
dia_semana <- function(x, curto = FALSE) {
  nomes <- if (curto) c("seg", "ter", "qua", "qui", "sex", "sáb", "dom")
           else c("segunda", "terça", "quarta", "quinta", "sexta", "sábado", "domingo")
  nomes[as.integer(format(x, "%u"))]
}

# Lista com barras horizontais (ranking simples, mais legivel que um grafico).
barras_html <- function(itens, valores, textos = NULL, cores = NULL, maximo = NULL) {
  if (!length(itens)) return(tags$p(class = "card-sub", "Sem dados no período."))
  maximo <- maximo %||% max(valores, na.rm = TRUE)
  tags$div(class = "lista-semanas",
    lapply(seq_along(itens), function(i) tags$div(class = "semana-linha barra-linha",
      tags$span(class = "semana-rotulo", itens[i]),
      tags$div(class = "semana-barra", tags$div(style = sprintf("width:%.0f%%;%s", 100 * seguro_div(valores[i], maximo),
                                                               if (!is.null(cores)) paste0("background:", cores[i]) else ""))),
      tags$span(class = "semana-valor", (textos %||% fmt_num(valores))[i]))))
}
