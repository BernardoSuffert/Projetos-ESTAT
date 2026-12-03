# Pagina: Diretoria Executiva -------------------------------------------------------
# Objetivos estrategicos -> planos de acao -> demandas.
# Demandas ficam em data/demandas.csv (ou no Google Sheets, ver config.R).

executiva_ui <- function(id) {
  ns <- NS(id)
  tagList(
    aviso_armazenamento(),
    uiOutput(ns("kpis")),
    tags$section(class = "secao",
      tags$div(class = "secao-cab",
        tags$h2("Objetivos estratégicos e planos de ação"),
        tags$span(class = "secao-nota", "Clique em um objetivo ou plano para filtrar as demandas")),
      uiOutput(ns("objetivos"))),
    tags$section(class = "card-bloco",
      tags$div(class = "bloco-cab",
        tags$div(tags$h2("Demandas"),
                 tags$span(class = "secao-nota", "Lembrete automático no Slack quando o prazo se aproxima")),
        actionButton(ns("nova"), "Nova demanda", class = "btn-principal", icon = icon("plus"))),
      tags$div(class = "filtro-pessoa-demandas",
        selectizeInput(ns("resp"), "Responsável", choices = c("Todas as pessoas" = TODOS), selected = TODOS)),
      uiOutput(ns("filtros")),
      uiOutput(ns("tabela"))),
    uiOutput(ns("premissas")),
    rodape_pagina(ns, c(
      "Demandas: cadastradas no próprio dashboard. Cada uma é ligada a um plano de ação ou marcada como pontual.",
      "Atrasada: prazo já passou e a demanda não está concluída.",
      "Planos de ação e objetivos: percentual das demandas ligadas a eles que estão concluídas.",
      "Planos novos ou editados aqui são gravados na aba planos da planilha de bases e aparecem na hora nos filtros e no formulário de demanda.",
      "Concluídas no período: demandas com data de conclusão dentro do período selecionado.",
      "Slack: a coluna mostra o que a automação deve fazer (lembrete ou cobrança); o envio é feito pelo Apps Script da planilha de bases, lendo esta mesma tabela (todo dia, por volta das 9h). Ao criar uma demanda, o responsável recebe um aviso na hora."), graficos = FALSE)
  )
}

js_evento <- function(input_id, valor) {
  sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", input_id, jsonlite::toJSON(valor, auto_unbox = TRUE))
}

chip_filtro <- function(ns, rotulo, ativo, tipo, valor) {
  tags$button(type = "button", class = paste("chip", if (ativo) "chip-ativo"),
              `aria-pressed` = tolower(as.character(ativo)),
              onclick = js_evento(ns("filtro"), list(tipo = tipo, valor = valor)), rotulo)
}

executiva_server <- function(id, dados, periodo) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    servidor_sugestao(input, session, "Vice-Presidência")

    demandas <- reactiveVal(carregar_demandas())
    filtro <- reactiveValues(obj = "all", plano = "all", dir = "Todas")
    editando <- reactiveVal(NULL)

    # Planos ficam num reactiveVal para que um plano novo apareca na hora nos
    # cartoes, nos filtros e no formulario de demanda.
    planos <- reactiveVal(NULL)
    observeEvent(dados(), planos(dados()$planos), ignoreNULL = FALSE)
    editando_plano <- reactiveVal(NULL)

    mapa_resp <- reactive(mapa_pessoas(demandas()$responsavel))
    resp <- reactive(if (is.null(input$resp) || input$resp == TODOS) "" else input$resp)
    observe({
      pessoas <- sort(unique(unname(mapa_resp())))
      atual <- isolate(input$resp)
      updateSelectizeInput(session, "resp", choices = c("Todas as pessoas" = TODOS, pessoas),
                           selected = if (is.null(atual) || !atual %in% pessoas) TODOS else atual)
    })
    objetivos <- reactive(dados()$objetivos)
    dem <- reactive(preparar_demandas(demandas(), planos()))

    observeEvent(input$filtro, {
      f <- input$filtro
      if (f$tipo == "obj") { filtro$obj <- f$valor; filtro$plano <- "all" }
      if (f$tipo == "obj_toggle") { filtro$obj <- if (filtro$obj == f$valor) "all" else f$valor; filtro$plano <- "all" }
      if (f$tipo == "plano") {
        if (filtro$plano == f$valor) filtro$plano <- "all" else {
          filtro$plano <- f$valor
          filtro$obj <- planos()$objetivo_id[planos()$id == f$valor]
        }
      }
      if (f$tipo == "dir") filtro$dir <- f$valor
      if (f$tipo == "limpar") {
        filtro$obj <- "all"; filtro$plano <- "all"; filtro$dir <- "Todas"
        updateSelectizeInput(session, "resp", selected = TODOS)
      }
    })

    # ---- Indicadores ----
    output$kpis <- renderUI({
      d <- dem(); per <- periodo()
      aberta <- d$status != "Concluída"
      concl_per <- d$status == "Concluída" & no_periodo(as.Date(ifelse(d$data_conclusao == "", NA, d$data_conclusao)), per)
      secao("Demandas em números", "Todas as diretorias",
        card_kpi("Demandas abertas", fmt_num(sum(aberta)), "Não iniciadas e em andamento", "dashboard"),
        card_kpi("Demandas atrasadas", fmt_num(sum(d$atrasada)), "Cobradas automaticamente no Slack", "dashboard",
                 alerta = sum(d$atrasada) > 0),
        card_kpi("Vencem em 7 dias", fmt_num(sum(aberta & !d$atrasada & !is.na(d$dias_prazo) & d$dias_prazo <= 7)),
                 "Com lembrete agendado", "dashboard"),
        card_kpi("Concluídas no período", fmt_num(sum(concl_per, na.rm = TRUE)), "Período selecionado", "dashboard"))
    })

    # ---- Objetivos e planos ----
    output$objetivos <- renderUI({
      d <- dem(); ob <- objetivos(); pl <- planos()
      progresso <- function(x) {
        tot <- nrow(x); feitos <- sum(x$status == "Concluída")
        list(tot = tot, feitos = feitos, frac = seguro_div(feitos, tot))
      }
      tags$div(class = "grade-objetivos", lapply(seq_len(nrow(ob)), function(i) {
        o <- ob[i, ]
        pr <- progresso(d[d$objetivo_id == o$id, ])
        sel <- filtro$obj == o$id
        meus_planos <- pl[pl$objetivo_id == o$id, ]
        tags$div(class = paste("card-objetivo", if (sel) "objetivo-ativo"),
          tags$button(type = "button", class = "objetivo-botao", `aria-pressed` = tolower(as.character(sel)),
                      onclick = js_evento(ns("filtro"), list(tipo = "obj_toggle", valor = o$id)),
            tags$span(class = "tag-objetivo", paste("Objetivo", o$id)),
            tags$span(class = "objetivo-titulo", o$titulo),
            tags$span(class = "card-sub", o$descricao),
            tags$span(class = "objetivo-progresso", barra_progresso(pr$frac), tags$strong(fmt_pct(pr$frac))),
            tags$span(class = "card-sub", paste(pr$feitos, "de", pr$tot, "demandas concluídas"))),
          tags$div(class = "planos",
            tags$span(class = "rotulo-pequeno", "Planos de ação"),
            lapply(seq_len(nrow(meus_planos)), function(j) {
              p <- meus_planos[j, ]
              pp <- progresso(d[d$plano_id == p$id, ])
              on <- filtro$plano == p$id
              situacao <- if ("situacao" %in% names(p) && !is.na(p$situacao) && nzchar(p$situacao)) paste0(" · ", p$situacao) else ""
              tags$div(class = "plano-linha",
                tags$button(type = "button", class = paste("plano", if (on) "plano-ativo"),
                            `aria-pressed` = tolower(as.character(on)),
                            onclick = js_evento(ns("filtro"), list(tipo = "plano", valor = p$id)),
                  tags$span(class = "plano-texto",
                    tags$span(class = "plano-nome", p$nome),
                    tags$span(class = "card-sub", paste0(p$diretoria, " · ", pp$feitos, " de ", pp$tot, " demandas", situacao))),
                  tags$strong(fmt_pct(pp$frac))),
                tags$button(type = "button", class = "btn-icone btn-icone-plano", `aria-label` = paste("Editar", p$nome),
                            onclick = js_evento(ns("editar_plano"), p$id), icon("pen")))
            }),
            tags$button(type = "button", class = "link-pagina adicionar-plano",
                        onclick = js_evento(ns("novo_plano"), o$id), icon("plus"), "Adicionar plano de ação"))
        )
      }))
    })

    # ---- Filtros ----
    dem_filtradas <- reactive({
      d <- dem()
      if (filtro$obj == "none") d <- d[d$plano_id == "", ]
      else if (filtro$obj != "all") d <- d[d$objetivo_id == filtro$obj, ]
      if (filtro$plano != "all") d <- d[d$plano_id == filtro$plano, ]
      if (filtro$dir != "Todas") d <- d[d$diretoria == filtro$dir, ]
      if (nzchar(resp())) d <- filtrar_pessoa(d, "responsavel", resp(), mapa_resp())
      prazo <- as.Date(ifelse(d$prazo == "", NA, d$prazo))
      d[order(d$status == "Concluída", !d$atrasada, prazo, na.last = TRUE), ]
    })

    output$filtros <- renderUI({
      ob <- objetivos(); pl <- planos()
      linha <- function(rotulo, ...) tags$div(class = "filtro-linha", role = "group", `aria-label` = rotulo,
                                             tags$span(class = "rotulo-pequeno filtro-rotulo", rotulo), ...)
      tem_plano <- !filtro$obj %in% c("all", "none")
      n <- nrow(dem_filtradas())
      tags$div(class = "filtros",
        linha("Objetivo",
          chip_filtro(ns, "Todos", filtro$obj == "all", "obj", "all"),
          lapply(ob$id, function(i) chip_filtro(ns, paste("Objetivo", i), filtro$obj == i, "obj", i)),
          chip_filtro(ns, "Demandas pontuais", filtro$obj == "none", "obj", "none")),
        if (tem_plano) linha("Plano de ação",
          chip_filtro(ns, "Todos os planos", filtro$plano == "all", "plano_todos", "all"),
          lapply(which(pl$objetivo_id == filtro$obj), function(j)
            chip_filtro(ns, paste0("Plano ", pl$id[j], " · ", pl$diretoria[j]), filtro$plano == pl$id[j], "plano", pl$id[j]))),
        linha("Diretoria",
          lapply(c("Todas", DIRETORIAS), function(dd) chip_filtro(ns, dd, filtro$dir == dd, "dir", dd))),
        tags$div(class = "filtro-resumo",
          tags$span(paste(n, if (n == 1) "demanda" else "demandas")),
          if (filtro$obj != "all" || filtro$plano != "all" || filtro$dir != "Todas" || nzchar(resp()))
            tags$button(type = "button", class = "link-pagina", onclick = js_evento(ns("filtro"), list(tipo = "limpar", valor = "")), "Limpar filtros"))
      )
    })
    observeEvent(input$filtro, { if (input$filtro$tipo == "plano_todos") filtro$plano <- "all" })

    # ---- Tabela ----
    output$tabela <- renderUI({
      d <- dem_filtradas(); pl <- planos()
      cab <- tags$div(class = "tabela-linha tabela-cab", role = "row",
        lapply(c("Demanda", "Plano de ação", "Diretoria", "Responsável", "Prazo", "Status", "Slack", ""), function(x) tags$span(role = "columnheader", x)))
      linhas <- lapply(seq_len(nrow(d)), function(i) {
        r <- d[i, ]
        nome_plano <- if (r$plano_id == "") "Demanda pontual" else pl$nome[match(r$plano_id, pl$id)]
        tags$div(class = "tabela-linha", role = "row",
          tags$span(role = "cell", class = "celula-nome", r$nome,
                    if (nzchar(r$descricao)) tags$span(class = "card-sub", r$descricao)),
          tags$span(role = "cell", class = "celula-plano",
                    tags$span(class = if (r$plano_id == "") "texto-suave", nome_plano),
                    if (r$plano_id != "") tags$span(class = "tag-mini", paste("Objetivo", r$objetivo_id))),
          tags$span(role = "cell", r$diretoria),
          tags$span(role = "cell", r$responsavel),
          tags$span(role = "cell", class = if (r$atrasada) "texto-alerta", fmt_data_curta(r$prazo)),
          tags$span(role = "cell", pill_status(r$status_exibido)),
          tags$span(role = "cell", class = "texto-suave", r$slack),
          tags$span(role = "cell",
            tags$button(type = "button", class = "btn-icone", `aria-label` = paste("Editar", r$nome),
                        onclick = js_evento(ns("editar"), r$id), icon("pen"))))
      })
      tags$div(class = "tabela-rolagem",
        tags$div(class = "tabela", role = "table", `aria-label` = "Demandas", cab,
          if (nrow(d) == 0) tags$div(class = "tabela-vazia", "Nenhuma demanda com esses filtros.") else linhas))
    })

    # ---- Formulario (nova / editar) ----
    escolhas_plano <- reactive({
      pl <- planos()
      c("Demanda pontual (sem plano)" = "", stats::setNames(pl$id, paste0(pl$nome, " · Objetivo ", pl$objetivo_id, " · ", pl$diretoria)))
    })

    # Responsavel: so pessoas da aba "pessoas" (ativas), para o Apps Script achar cada uma no
    # Slack pelo e-mail. Uma demanda antiga com nome fora da lista continua aparecendo.
    escolhas_resp <- function(atual = "") {
      p <- dados()$pessoas
      nomes <- p$nome[!tolower(p$ativo) %in% c("não", "nao", "n")]
      if (nzchar(atual) && !atual %in% nomes) nomes <- c(nomes, atual)
      c("Escolha uma pessoa" = "", sort(nomes))
    }

    modal_demanda <- function(r = NULL) {
      novo <- is.null(r)
      val <- function(campo, padrao = "") if (novo) padrao else r[[campo]]
      modalDialog(
        title = if (novo) "Nova demanda" else "Editar demanda",
        textInput(ns("f_nome"), "Nome da demanda", val("nome")),
        textAreaInput(ns("f_desc"), "Descrição", val("descricao"), rows = 2),
        tags$div(class = "form-duplo",
          selectInput(ns("f_plano"), "Plano de ação", escolhas_plano(), selected = val("plano_id")),
          selectInput(ns("f_dir"), "Diretoria", DIRETORIAS, selected = val("diretoria", "Presidência"))),
        tags$div(class = "form-duplo",
          selectizeInput(ns("f_resp"), "Responsável", escolhas_resp(val("responsavel")), selected = val("responsavel"),
                         options = list(placeholder = "Escolha uma pessoa")),
          dateInput(ns("f_prazo"), "Prazo", value = if (novo || r$prazo == "") Sys.Date() + 7 else as.Date(r$prazo),
                    format = "dd/mm/yyyy", language = "pt-BR", weekstart = 0)),
        tags$div(class = "form-duplo",
          selectInput(ns("f_status"), "Status", STATUS_DEMANDA, selected = val("status", "Não iniciada")),
          selectInput(ns("f_prio"), "Prioridade", PRIORIDADES, selected = val("prioridade", "Média"))),
        tags$div(class = "form-slack",
          checkboxInput(ns("f_avisar"),
                        if (novo) "Avisar o responsável no Slack agora" else "Avisar no Slack se o responsável mudar",
                        value = TRUE)),
        footer = tagList(
          if (!novo) actionButton(ns("excluir"), "Excluir", class = "btn-perigo"),
          modalButton("Cancelar"),
          actionButton(ns("salvar"), "Salvar", class = "btn-principal")),
        easyClose = TRUE
      )
    }

    observeEvent(input$nova, { editando(NULL); showModal(modal_demanda()) })

    observeEvent(input$editar, {
      d <- demandas(); r <- d[d$id == as.character(input$editar), ]
      if (nrow(r) == 1) { editando(r$id); showModal(modal_demanda(r)) }
    })

    # Quando o plano muda, sugere a diretoria do plano.
    observeEvent(input$f_plano, {
      pl <- planos()
      if (nzchar(input$f_plano)) updateSelectInput(session, "f_dir", selected = pl$diretoria[pl$id == input$f_plano])
    }, ignoreInit = TRUE)

    observeEvent(input$salvar, {
      if (!nzchar(trimws(input$f_nome))) { showNotification("Dê um nome à demanda.", type = "warning"); return() }
      if (!nzchar(input$f_resp %||% "")) { showNotification("Escolha o responsável pela demanda.", type = "warning"); return() }
      d <- carregar_demandas()   # le de novo para nao sobrescrever edicoes de outras pessoas
      hoje <- as.character(Sys.Date())
      linha <- list(nome = trimws(input$f_nome), descricao = trimws(input$f_desc), diretoria = input$f_dir,
                    plano_id = input$f_plano, responsavel = trimws(input$f_resp),
                    prazo = as.character(input$f_prazo), status = input$f_status, prioridade = input$f_prio)
      id_ed <- editando()
      resp_antes <- if (is.null(id_ed)) "" else d$responsavel[d$id == id_ed][1] %||% ""
      if (is.null(id_ed)) {
        ids <- suppressWarnings(as.integer(d$id))
        novo_id <- as.character(if (length(ids) && any(!is.na(ids))) max(ids, na.rm = TRUE) + 1 else 1)
        nova <- c(list(id = novo_id), linha, list(criado_em = hoje,
                  data_conclusao = if (input$f_status == "Concluída") hoje else ""))
        d <- rbind(d, as.data.frame(nova[COLUNAS_DEMANDAS], stringsAsFactors = FALSE))
      } else {
        k <- which(d$id == id_ed)
        if (!length(k)) { showNotification("Essa demanda foi removida por outra pessoa.", type = "error"); removeModal(); return() }
        concl_antes <- d$data_conclusao[k]
        for (campo in names(linha)) d[k, campo] <- linha[[campo]]
        d$data_conclusao[k] <- if (input$f_status == "Concluída") (if (nzchar(concl_antes)) concl_antes else hoje) else ""
      }
      if (!salvar_com_aviso("demandas", d)) return()
      demandas(d)
      removeModal()
      showNotification("Demanda salva.", type = "message")
      # Aviso no Slack: demanda nova, ou demanda que passou para outra pessoa.
      mudou <- !is.null(id_ed) && chave_nome(resp_antes) != chave_nome(linha$responsavel)
      if (isTRUE(input$f_avisar) && (is.null(id_ed) || mudou) && linha$status != "Concluída") {
        salva <- as.list(d[d$id == (id_ed %||% novo_id), , drop = FALSE][1, ])
        r <- avisar_demanda_slack(salva, dados()$pessoas, planos(), reatribuida = mudou)
        if (r$ok) showNotification(r$msg, type = "message")
        else showNotification(paste("A demanda foi salva, mas", r$msg), type = "warning", duration = 10)
      }
    })

    observeEvent(input$excluir, {
      d <- carregar_demandas()
      d <- d[d$id != editando(), ]
      if (!salvar_com_aviso("demandas", d)) return()
      demandas(d)
      removeModal()
      showNotification("Demanda excluída.", type = "message")
    })

    # ---- Planos de acao (novo / editar / excluir) ----
    SITUACOES_PLANO <- c("Não iniciado", "Em andamento", "Concluído", "Cancelado")

    modal_plano <- function(objetivo_id, p = NULL) {
      novo <- is.null(p)
      val <- function(campo, padrao = "") {
        if (novo || !campo %in% names(p) || is.na(p[[campo]])) padrao else p[[campo]]
      }
      ob <- objetivos()
      modalDialog(
        title = if (novo) "Novo plano de ação" else paste("Editar plano", p$id),
        textInput(ns("p_nome"), "Nome do plano", val("nome")),
        tags$div(class = "form-duplo",
          selectInput(ns("p_obj"), "Objetivo", stats::setNames(ob$id, paste("Objetivo", ob$id, "·", ob$titulo)),
                      selected = if (novo) objetivo_id else p$objetivo_id),
          selectInput(ns("p_dir"), "Diretoria responsável", DIRETORIAS, selected = val("diretoria", "Presidência"))),
        textInput(ns("p_meta"), "Meta (o que precisa estar pronto)", val("meta_pe")),
        tags$div(class = "form-duplo",
          textInput(ns("p_prazo"), "Prazo", val("prazo_pe"), placeholder = "Ex.: Dez/26"),
          selectInput(ns("p_sit"), "Situação", SITUACOES_PLANO, selected = val("situacao", "Não iniciado"))),
        footer = tagList(
          if (!novo) actionButton(ns("excluir_plano"), "Excluir", class = "btn-perigo"),
          modalButton("Cancelar"),
          actionButton(ns("salvar_plano"), "Salvar", class = "btn-principal")),
        easyClose = TRUE)
    }

    observeEvent(input$novo_plano, {
      editando_plano(NULL)
      showModal(modal_plano(as.character(input$novo_plano)))
    })

    observeEvent(input$editar_plano, {
      pl <- planos(); p <- pl[pl$id == as.character(input$editar_plano), ]
      if (nrow(p) == 1) { editando_plano(p$id); showModal(modal_plano(p$objetivo_id, p)) }
    })

    proximo_id_plano <- function(pl, objetivo_id) {
      sufixos <- suppressWarnings(as.integer(sub("^[^.]*\\.", "", pl$id[pl$objetivo_id == objetivo_id])))
      paste0(objetivo_id, ".", if (length(sufixos) && any(!is.na(sufixos))) max(sufixos, na.rm = TRUE) + 1 else 1)
    }

    observeEvent(input$salvar_plano, {
      if (!nzchar(trimws(input$p_nome))) { showNotification("Dê um nome ao plano.", type = "warning"); return() }
      pl <- as.data.frame(carregar_planos())   # le de novo para nao sobrescrever outra edicao
      pl[is.na(pl)] <- ""
      for (cl in c("meta_pe", "prazo_pe", "situacao", "validado", "observacao")) if (!cl %in% names(pl)) pl[[cl]] <- ""
      campos <- list(objetivo_id = input$p_obj, nome = trimws(input$p_nome), diretoria = input$p_dir,
                     meta_pe = trimws(input$p_meta), prazo_pe = trimws(input$p_prazo), situacao = input$p_sit)
      id_ed <- editando_plano()
      if (is.null(id_ed)) {
        novo <- as.list(stats::setNames(rep("", ncol(pl)), names(pl)))
        novo$id <- proximo_id_plano(pl, input$p_obj)
        novo[names(campos)] <- campos
        novo$validado <- "Sim"
        pl <- rbind(pl, as.data.frame(novo, stringsAsFactors = FALSE)[, names(pl)])
        msg <- paste("Plano", novo$id, "criado.")
      } else {
        k <- which(pl$id == id_ed)
        if (!length(k)) { showNotification("Esse plano foi removido por outra pessoa.", type = "error"); removeModal(); return() }
        for (cl in names(campos)) pl[k, cl] <- campos[[cl]]
        msg <- "Plano atualizado."
      }
      pl <- pl[order(as.integer(pl$objetivo_id), suppressWarnings(as.integer(sub("^[^.]*\\.", "", pl$id)))), ]
      if (!salvar_com_aviso("planos", pl)) return()
      planos(pl)
      removeModal()
      showNotification(msg, type = "message")
    })

    observeEvent(input$excluir_plano, {
      id_ed <- editando_plano()
      ligadas <- sum(demandas()$plano_id == id_ed)
      if (ligadas > 0) {
        showNotification(paste0("Esse plano tem ", ligadas, if (ligadas == 1) " demanda ligada" else " demandas ligadas",
                                ". Mude essas demandas de plano ou marque o plano como Cancelado."), type = "warning", duration = 8)
        return()
      }
      pl <- as.data.frame(carregar_planos()); pl[is.na(pl)] <- ""
      pl <- pl[pl$id != id_ed, ]
      if (!salvar_com_aviso("planos", pl)) return()
      planos(pl)
      if (filtro$plano == id_ed) filtro$plano <- "all"
      removeModal()
      showNotification("Plano excluído.", type = "message")
    })

    # ---- Premissas e pendencias ----
    output$premissas <- renderUI({
      pm <- dados()$premissas
      abertas <- sum(pm$tipo == "Pendência" & pm$status != "resolvida")
      tags$details(class = "card-bloco premissas",
        tags$summary(tags$span("Premissas e pendências da Direx"),
                     tags$span(class = "secao-nota", paste(abertas, if (abertas == 1) "pendência aberta" else "pendências abertas"))),
        tags$div(class = "premissas-lista", lapply(seq_len(nrow(pm)), function(i) {
          tags$div(class = "premissa",
            tags$span(class = if (pm$tipo[i] == "Pendência") "pill pill-alerta" else "pill", pm$tipo[i]),
            tags$span(pm$texto[i]))
        })))
    })
  })
}
