# Pagina: Negocios -------------------------------------------------------------

barra_pessoa <- function(ns, rotulo = "Pessoa") {
  tags$div(class = "barra-filtro",
    selectizeInput(ns("pessoa"), rotulo, choices = c("Toda a diretoria" = TODOS), selected = TODOS),
    uiOutput(ns("aviso_filtro"), class = "aviso-filtro"))
}

negocios_ui <- function(id) {
  ns <- NS(id)
  tagList(
    barra_pessoa(ns, "Assessor ou responsável"),
    uiOutput(ns("cards")),
    tags$div(class = "grade-graficos",
      card_grafico("Funil comercial dos leads do período", "negocios", uiOutput(ns("funil"))),
      card_grafico("Atividade do funil por mês", "negocios",
        plotly::plotlyOutput(ns("g_reunioes"), height = "240px"),
        legenda(c("Leads novos" = "#E5CFCD", "Diagnósticos" = CORES$rosado, "Propostas" = CORES$vermelho, "Contratos" = CORES$escuro))),
      card_grafico("Conversão por mês", "negocios",
        plotly::plotlyOutput(ns("g_conv"), height = "240px"),
        legenda(c("Contratos do mês divididos pelos leads novos do mês" = paste0("linha:", CORES$vermelho)))),
      card_grafico("Faturamento realizado x meta acumulada", "vendas",
        plotly::plotlyOutput(ns("g_acum"), height = "240px"),
        uiOutput(ns("legenda_acum")))
    ),
    secao("Marketing e site", "Espaço reservado: entra quando tivermos acesso aos dados",
      card_kpi("Visitas ao site", "", "Por mês", "marketing"),
      card_kpi("Cliques nos anúncios", "", "Google Ads", "marketing"),
      card_kpi("Leads gerados pelo site", "", "Formulário da landing page", "marketing"),
      card_kpi("Custo por lead", "", "Investimento dividido por leads", "marketing")),
    rodape_pagina(ns, c(
      "Faturamento: planilha de vendas, aba Vendas - Anual, somando a coluna Valor do Contrato (a mesma do total Faturamento 26 da planilha).",
      "Uma venda conta no ano do bloco em que foi lançada na planilha, mesmo que a data seja de outro ano.",
      "Contratos fechados: linhas da planilha de vendas, sem o cliente recorrente (é um contrato só, com mensalidade recorrente) e sem termos aditivos. Cada código de projeto conta uma vez, na data da primeira venda.",
      "Ticket médio: faturamento sem o cliente recorrente dividido pelos contratos fechados (os aditivos somam no valor do contrato).",
      "Meta do período: meta anual dividida por 12, proporcional aos dias.",
      "Funil: Lead, Diagnóstico e Proposta partem dos leads criados no período no Pipefy e contam quantos deles passaram por cada etapa, em qualquer data. Quem chegou a uma etapa posterior conta como tendo passado pelas anteriores.",
      "Contrato no funil: contratos fechados no período pela planilha de vendas. Um contrato do período pode ter vindo de um lead criado antes do período.",
      "Conversão: contratos fechados divididos pelos leads criados no mesmo período (no gráfico, mês a mês).",
      "Atividade por mês: leads novos, diagnósticos e propostas do Pipefy e contratos da planilha que aconteceram em cada mês.",
      "Leads: cards do Pipefy criados no período mais as vendas da planilha que não têm card no Pipefy (entram como lead criado na data da venda, já passando por todas as etapas).",
      "Planilha e Pipefy são ligados pelo nome do cliente: o card mais recente do mesmo cliente, criado até 30 dias depois da venda. O card ligado conta como fechado e passa a ser do assessor da planilha.",
      "Filtro de pessoa: junta as formas diferentes do mesmo nome na planilha e no Pipefy (com ou sem sobrenome do meio, com ou sem acento). Usa o assessor da planilha nas vendas e o responsável do card no Pipefy.",
      "Faturamento colaborativo: Portal BJ."))
  )
}

negocios_server <- function(id, dados, periodo, graficos) {
  moduleServer(id, function(input, output, session) {
    servidor_sugestao(input, session, "Negócios")

    # Um filtro so para a planilha e o Pipefy: as formas diferentes do mesmo nome
    # viram uma pessoa (mapa_pessoas).
    mapa <- reactive(mapa_pessoas(dados()$leads$responsavel, dados()$vendas$assessor))
    observe({
      d <- dados(); m <- mapa()
      recentes <- c(d$vendas$assessor[d$vendas$data >= Sys.Date() - 730],
                    d$leads$responsavel[!is.na(d$leads$data_criacao) & d$leads$data_criacao >= Sys.Date() - 730])
      pessoas <- sort(unique(pessoa_canonica(pessoas_de(recentes), m)))
      pessoas <- pessoas[grepl("[[:alpha:]]{2,}", pessoas)]
      atual <- isolate(input$pessoa)
      updateSelectizeInput(session, "pessoa", choices = c("Toda a diretoria" = TODOS, pessoas),
                           selected = if (is.null(atual) || !atual %in% pessoas) TODOS else atual)
    })
    pessoa <- reactive(if (is.null(input$pessoa) || input$pessoa == TODOS) "" else input$pessoa)
    filtrado <- reactive(nzchar(pessoa()))

    vendas_p <- reactive(filtrar_pessoa(dados()$vendas, "assessor", pessoa(), mapa()))
    v_emp <- reactive(calc_vendas(dados()$vendas, periodo(), dados()$metas))
    v <- reactive(calc_vendas(vendas_p(), periodo(), dados()$metas))
    contratos <- reactive(contratos_vendas(vendas_p()))
    leads_p <- reactive(filtrar_pessoa(dados()$leads, "responsavel", pessoa(), mapa()))
    n <- reactive(calc_negocios(leads_p(), periodo(), contratos()))
    # Graficos: sempre o periodo do calendario, com o mes clicado em destaque.
    n_g <- reactive(calc_negocios(leads_p(), graficos()$periodo, contratos()))
    v_g <- reactive(calc_vendas(vendas_p(), graficos()$periodo, dados()$metas))

    output$aviso_filtro <- renderUI({
      if (filtrado()) tagList("Mostrando só ", tags$strong(pessoa()), ". As metas e o Portal BJ continuam sendo da empresa toda.")
      else "Escolha uma pessoa para ver o faturamento e o funil dela."
    })

    output$cards <- renderUI({
      vv <- v(); nn <- n()
      colab <- dados()$portal[dados()$portal$indicador == "Faturamento colaborativo", ]
      faturamento <- if (filtrado()) {
        secao("Faturamento", "Vendas em que a pessoa é o assessor",
          card_kpi("Faturamento no período", fmt_moeda(vv$total), plural(vv$n_vendas, "contrato fechado", "contratos fechados"), "vendas"),
          card_kpi("Participação no faturamento", fmt_pct(seguro_div(vv$total, v_emp()$total), 1),
                   paste("De", fmt_moeda(v_emp()$total), "da empresa no período"), "vendas",
                   progresso = seguro_div(vv$total, v_emp()$total)),
          card_kpi("Ticket médio", fmt_moeda(vv$ticket), "Faturamento por contrato", "vendas"))
      } else {
        secao("Faturamento", "Dados da planilha de vendas",
          card_kpi("Faturamento no período", fmt_moeda(vv$total), paste0(plural(vv$n_vendas, "contrato"), if (vv$n_aditivos) paste0(", ", vv$n_aditivos, " aditivo", if (vv$n_aditivos > 1) "s") else "", " + ", fmt_moeda(vv$recorrente), " recorrente"), "vendas"),
          card_kpi("Meta do período", fmt_moeda(vv$meta_periodo), paste("Meta anual", fmt_moeda(vv$meta_anual)), "portal"),
          card_kpi("Falta para a meta", fmt_moeda(vv$falta), "Meta do período menos o realizado", "vendas", alerta = vv$falta > 0),
          card_kpi("Atingimento da meta", fmt_pct(vv$atingimento, 1), "Realizado sobre a meta do período", "vendas", progresso = vv$atingimento),
          card_kpi("Ticket médio", fmt_moeda(vv$ticket), "Faturamento por contrato, sem o cliente recorrente", "vendas"),
          if (nrow(colab)) card_kpi("Faturamento colaborativo", fmt_moeda(colab$alcancado), paste("Meta", fmt_moeda(colab$meta)), "portal",
                                    status = if (colab$alcancado >= colab$meta) "Batida" else "Em aberto",
                                    progresso = seguro_div(colab$alcancado, colab$meta)))
      }
      tagList(
        aviso_fonte_simulada("negocios"),
        faturamento,
        secao("Funil comercial", "Leads do Pipefy criados no período e contratos da planilha de vendas",
          card_kpi("Leads no período", fmt_num(nn$leads),
                   paste0(if (filtrado()) "Pipefy e vendas da pessoa" else "Meta do PE: 550 no ano",
                          if (nn$so_planilha > 0) paste0(" · ", nn$so_planilha, " só na planilha") else ""), "negocios"),
          card_kpi("Chegaram ao diagnóstico", fmt_num(nn$diagnosticos), paste(fmt_pct(seguro_div(nn$diagnosticos, nn$leads)), "dos leads"), "negocios"),
          card_kpi("Chegaram à proposta", fmt_num(nn$propostas), paste(fmt_pct(seguro_div(nn$propostas, nn$leads)), "dos leads"), "negocios"),
          card_kpi("Contratos fechados", fmt_num(nn$contratos), "Planilha de vendas · sem recorrente e sem termos aditivos", "vendas"),
          card_kpi("Taxa de conversão", fmt_pct(nn$conversao, 1), "Contratos sobre leads do período · meta do PE: 15%", "negocios",
                   progresso = seguro_div(nn$conversao, 0.15)))
      )
    })

    output$funil <- renderUI({
      nn <- n()
      tagList(
        funil_html(c("Lead", "Diagnóstico", "Proposta", "Contrato"), c(nn$leads, nn$diagnosticos, nn$propostas, nn$contratos)),
        tags$p(class = "card-sub", paste0(plural(nn$contratos, "contrato fechado", "contratos fechados"), " no período, pela planilha de vendas. Dos ",
                                          nn$leads, " leads do período, ", nn$perdidos, " foram perdidos e ",
                                          nn$em_aberto, " ainda estão em aberto.",
                                          if (nn$so_planilha > 0) paste0(" Entre os leads, ", nn$so_planilha,
                                            if (nn$so_planilha == 1) " é uma venda que não tem card no Pipefy e foi somada a partir da planilha." else " são vendas que não têm card no Pipefy e foram somadas a partir da planilha."))),
        vendas_sem_card())
    })

    vendas_sem_card <- function() {
      l <- leads_p()
      l <- l[l$origem %in% "Só na planilha" & no_periodo(l$data_criacao, periodo()), ]
      if (nrow(l) == 0) return(NULL)
      l <- l[order(l$data_criacao), ]
      tags$details(class = "lista-sem-card",
        tags$summary(if (nrow(l) == 1) "Ver a venda sem card no Pipefy" else paste0("Ver as ", nrow(l), " vendas sem card no Pipefy")),
        tags$table(class = "tabela-simples",
          tags$thead(tags$tr(tags$th("Data"), tags$th("Código"), tags$th("Cliente"), tags$th("Assessor"))),
          tags$tbody(lapply(seq_len(nrow(l)), function(i) tags$tr(
            tags$td(fmt_data(l$data_criacao[i])), tags$td(l$codigo_projeto[i] %||% ""),
            tags$td(l$cliente[i]), tags$td(l$responsavel[i] %|NA|% "Sem assessor"))))))
    }

    output$g_reunioes <- plotly::renderPlotly({
      nn <- n_g()
      grafico_barras_agrupadas(rotulo_mes(nn$meses, graficos()$mes),
        list("Leads novos" = nn$leads_mes, "Diagnósticos" = nn$diag_mes, "Propostas" = nn$prop_mes, "Contratos" = nn$contr_mes),
        list("Leads novos" = "#E5CFCD", "Diagnósticos" = CORES$rosado, "Propostas" = CORES$vermelho, "Contratos" = CORES$escuro))
    })

    output$g_conv <- plotly::renderPlotly({
      nn <- n_g()
      grafico_linhas(rotulo_mes(nn$meses, graficos()$mes), list("Conversão" = nn$conversao_mes),
                     list("Conversão" = CORES$vermelho), formato = ".0%", formato_hover = "%{y:.1%}")
    })

    output$legenda_acum <- renderUI({
      if (filtrado()) legenda(c("Realizado acumulado" = paste0("linha:", CORES$vermelho)))
      else legenda(c("Realizado acumulado" = paste0("linha:", CORES$vermelho), "Meta acumulada" = paste0("linha:", CORES$escuro)))
    })

    output$g_acum <- plotly::renderPlotly({
      vv <- v_g()
      series <- list("Realizado acumulado" = vv$acumulado)
      if (!filtrado()) series[["Meta acumulada"]] <- vv$meta_acumulada
      grafico_linhas(rotulo_mes(vv$meses, graficos()$mes), series,
        list("Realizado acumulado" = CORES$vermelho, "Meta acumulada" = CORES$escuro),
        tracejado = "Meta acumulada", formato_hover = "R$ %{y:,.0f}")
    })
  })
}
