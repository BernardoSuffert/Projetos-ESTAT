# Pagina: Projetos ---------------------------------------------------------------

projetos_ui <- function(id) {
  ns <- NS(id)
  cores_farol <- stats::setNames(FAROL_NIVEIS$cor, FAROL_NIVEIS$rotulo)
  tagList(
    barra_pessoa(ns, "Gerente ou executor"),
    uiOutput(ns("cards")),
    tags$div(class = "grade-graficos",
      card_grafico("Projetos iniciados, concluídos e cancelados por mês", "projetos",
        plotly::plotlyOutput(ns("g_fluxo"), height = "240px"),
        legenda(c("Iniciados" = CORES$escuro, "Concluídos" = CORES$vermelho, "Cancelados e rescisões" = CORES$rosado))),
      card_grafico("Projetos em andamento no fim de cada mês", "projetos",
        plotly::plotlyOutput(ns("g_andamento"), height = "240px")),
      card_grafico("CSAT médio por mês", "qualidade",
        plotly::plotlyOutput(ns("g_qualidade"), height = "240px"),
        legenda(c("CSAT médio dos projetos (1 a 5)" = paste0("linha:", CORES$vermelho)))),
      card_grafico("Farol da equipe por mês", "farol",
        plotly::plotlyOutput(ns("g_farol"), height = "240px"),
        legenda(cores_farol))
    ),
    tags$section(class = "secao",
      tags$div(class = "secao-cab",
        tags$h2("Quem pode ser alocado"),
        tags$span(class = "secao-nota", "Farol mais recente de cada membro · Farol de Alocação")),
      tags$div(class = "barra-filtro barra-materia",
        selectizeInput(ns("materia"), "Matéria do projeto", choices = c("Qualquer matéria" = TODOS), selected = TODOS),
        selectizeInput(ns("nivel_max"), "Nível mínimo na matéria",
                       choices = c("Domina" = "1", "Domina ou básico" = "2"), selected = "2")),
      uiOutput(ns("tabela_farol"))),
    rodape_pagina(ns, c(
      "Portfólio e alocação: Pipefy de Projetos.",
      "Em andamento e alocados no momento: posição no último dia do período (ou hoje, se o período ainda não acabou).",
      "Concluídos, iniciados, cancelados e rescisões: encerramentos e inícios que caem no período.",
      "Alocações no período: cada pessoa em cada projeto ativo no período conta uma vez (gerentes e executores).",
      "CSAT: planilha Farol de Alocação, aba Histórico de alocação (uma nota de 1 a 5 por projeto). O mês do CSAT é o encerramento do projeto no Pipefy, ligado pelo código do projeto; sem encerramento no Pipefy, vale a data de criação da planilha.",
      "Cobertura do CSAT: projetos concluídos no período que têm nota, sobre o total de concluídos. Projetos marcados com \"-\" na planilha contam como sem resposta.",
      "NPS: ainda não é coletado na planilha, por isso aparece como Dados a enviar.",
      "Farol: aba Farol (última resposta de cada membro) e aba Respostas (histórico semanal do formulário). 1 = me aloque já, 2 = disponível, 3 = apertando, 4 = só emergência, 5 = indisponível.",
      "Quem pode ser alocado: ordena por farol, depois pelo nível na matéria escolhida (aba Geral: 1 = domina, 2 = básico, 3 = não sabe), depois por menos projetos em execução e pela alocação mais antiga.",
      "Filtro de pessoa: mostra os projetos em que a pessoa aparece como gerente ou executor no Pipefy e, no CSAT, os projetos em que ela aparece no histórico de alocação."))
  )
}

projetos_server <- function(id, dados, periodo, graficos) {
  moduleServer(id, function(input, output, session) {
    servidor_sugestao(input, session, "Projetos")
    mapa <- reactive({
      d <- dados()
      mapa_pessoas(d$projetos$gerente, d$projetos$executores, d$farol$historico$pessoa, d$farol$membros$nome)
    })
    observe({
      d <- dados(); pj <- d$projetos; m <- mapa()
      recentes <- pj[is.na(pj$data_encerramento) | pj$data_encerramento >= Sys.Date() - 730, ]
      pessoas <- sort(unique(pessoa_canonica(pessoas_de(c(recentes$gerente, recentes$executores, d$farol$membros$nome)), m)))
      atual <- isolate(input$pessoa)
      updateSelectizeInput(session, "pessoa", choices = c("Toda a diretoria" = TODOS, pessoas),
                           selected = if (is.null(atual) || !atual %in% pessoas) TODOS else atual)
    })
    observe({
      mt <- dados()$farol$materias
      ops <- if (is.null(mt)) character() else sub("^mat_", "", grep("^mat_", names(mt), value = TRUE))
      atual <- isolate(input$materia)
      updateSelectizeInput(session, "materia", choices = c("Qualquer matéria" = TODOS, sort(ops)),
                           selected = if (is.null(atual) || !atual %in% ops) TODOS else atual)
    })
    pessoa <- reactive(if (is.null(input$pessoa) || input$pessoa == TODOS) "" else input$pessoa)
    filtrado <- reactive(nzchar(pessoa()))
    proj <- reactive(filtrar_pessoa(dados()$projetos, c("gerente", "executores"), pessoa(), mapa()))
    pf <- reactive(filtrar_pessoa(dados()$projetos_farol, "pessoas", pessoa(), mapa()))

    pr <- reactive(calc_projetos(proj(), periodo()))
    q <- reactive(calc_qualidade_farol(pf(), periodo()))
    fa <- reactive(calc_farol(dados()$farol$membros, dados()$farol$respostas, periodo()))
    pr_g <- reactive(calc_projetos(proj(), graficos()$periodo))
    q_g <- reactive(calc_qualidade_farol(pf(), graficos()$periodo))
    fa_g <- reactive(calc_farol(dados()$farol$membros, dados()$farol$respostas, graficos()$periodo))

    output$aviso_filtro <- renderUI({
      if (filtrado()) tagList("Mostrando só os projetos em que ", tags$strong(pessoa()), " é gerente ou executor.")
      else "Escolha uma pessoa para ver os projetos dela."
    })

    output$cards <- renderUI({
      p <- pr(); qq <- q(); ff <- fa()
      pj <- proj()
      ativo <- function(d) pj$data_inicio <= d & (is.na(pj$data_encerramento) | pj$data_encerramento > d)
      no_per <- pj$data_inicio <= periodo()[2] & (is.na(pj$data_encerramento) | pj$data_encerramento >= periodo()[1])
      como_ger <- no_per & chave_nome(pessoa_canonica(pj$gerente, mapa())) == chave_nome(pessoa())
      alocacao <- if (filtrado()) tagList(
          card_kpi("Projetos como gerente", fmt_num(sum(como_ger, na.rm = TRUE)), "Ativos em algum momento do período", "projetos"),
          card_kpi("Projetos como executor", fmt_num(sum(no_per & !como_ger, na.rm = TRUE)), "Ativos em algum momento do período", "projetos"),
          card_kpi("Alocado agora", fmt_num(sum(ativo(data_referencia(periodo())), na.rm = TRUE)),
                   paste("Projetos em andamento em", fmt_data(data_referencia(periodo()))), "projetos"))
        else tagList(
          card_kpi("Alocados no momento", fmt_num(p$gerentes_agora + p$executores_agora),
                   paste("Gerentes", p$gerentes_agora, "· executores", p$executores_agora), "projetos"),
          card_kpi("Alocações no período", fmt_num(p$aloc_gerentes + p$aloc_executores),
                   paste("Gerentes", p$aloc_gerentes, "· executores", p$aloc_executores), "projetos"))
      csat_txt <- if (is.na(qq$csat)) "Sem notas" else fmt_num(qq$csat, 2)
      farol_cards <- if (ff$total > 0) {
        n <- ff$contagem
        secao("Disponibilidade da equipe", "Farol mais recente de cada membro",
          card_kpi("Disponíveis para alocar", paste(ff$disponiveis, "de", ff$total),
                   paste(n[1], "querem ser alocados já ·", n[2], "disponíveis"), "farol",
                   progresso = seguro_div(ff$disponiveis, ff$total)),
          card_kpi("Começando a apertar", fmt_num(n[3]), "Evitar como primeira opção", "farol"),
          card_kpi("Só emergência ou indisponível", fmt_num(n[4] + n[5]), paste(n[4], "só emergência ·", n[5], "indisponíveis"),
                   "farol", alerta = (n[4] + n[5]) > 0),
          card_kpi("Farol atualizado", paste(ff$atualizados, "de", ff$total), "Membros que responderam o formulário da semana",
                   "farol", progresso = seguro_div(ff$atualizados, ff$total)))
      }
      tagList(
        aviso_fonte_simulada("projetos"),
        secao("Portfólio de projetos", "Dados do Pipefy de Projetos",
          card_kpi("Projetos em andamento", fmt_num(p$em_andamento), paste("Em", fmt_data(data_referencia(periodo()))), "projetos"),
          card_kpi("Projetos concluídos", fmt_num(p$concluidos), "No período", "projetos"),
          card_kpi("Projetos iniciados", fmt_num(p$iniciados), "No período", "projetos"),
          card_kpi("Cancelados · rescisões", paste(p$cancelados, "·", p$rescisoes), "No período", "projetos",
                   alerta = (p$cancelados + p$rescisoes) > 0),
          alocacao),
        secao("Qualidade", "Satisfação dos clientes",
          card_kpi("CSAT médio", csat_txt, paste("Escala de 1 a 5 ·", plural(qq$n_resp, "projeto avaliado", "projetos avaliados")), "qualidade"),
          card_kpi("NPS", "Sem dados", "Ainda não é coletado na planilha", "nps"),
          card_kpi("Cobertura da coleta de CSAT", fmt_pct(qq$cobertura),
                   paste(qq$com_csat, "de", plural(qq$elegiveis, "projeto concluído", "projetos concluídos"), "têm nota"),
                   "qualidade", progresso = qq$cobertura, alerta = isTRUE(qq$cobertura < 0.7))),
        if (!filtrado()) farol_cards
      )
    })

    output$g_fluxo <- plotly::renderPlotly({
      p <- pr_g()
      grafico_barras_agrupadas(rotulo_mes(p$meses, graficos()$mes),
        list("Iniciados" = p$iniciados_mes, "Concluídos" = p$concluidos_mes, "Cancelados" = p$cancelados_mes),
        list("Iniciados" = CORES$escuro, "Concluídos" = CORES$vermelho, "Cancelados" = CORES$rosado))
    })

    output$g_andamento <- plotly::renderPlotly({
      p <- pr_g()
      grafico_barras_meta(rotulo_mes(p$meses, graficos()$mes), p$andamento_mes, nome = "Em andamento")
    })

    output$g_qualidade <- plotly::renderPlotly({
      qq <- q_g()
      if (all(is.na(qq$csat_mes))) return(grafico_vazio("Sem CSAT no período"))
      grafico_linhas(rotulo_mes(qq$meses, graficos()$mes), list("CSAT" = qq$csat_mes),
                     list("CSAT" = CORES$vermelho), formato_hover = "%{y:.2f}") |>
        plotly::layout(yaxis = list(range = c(1, 5.2), rangemode = "normal"))
    })

    output$g_farol <- plotly::renderPlotly({
      ff <- fa_g()
      if (sum(ff$respostas_mes) == 0) return(grafico_vazio("Sem respostas do farol no período"))
      grafico_barras_empilhadas(rotulo_mes(ff$meses, graficos()$mes), ff$por_nivel,
                                stats::setNames(as.list(FAROL_NIVEIS$cor), FAROL_NIVEIS$rotulo))
    })

    output$tabela_farol <- renderUI({
      d <- dados(); mb <- d$farol$membros; mt <- d$farol$materias
      if (is.null(mb) || nrow(mb) == 0) return(tags$p(class = "card-sub", "Sem dados do farol."))
      t <- mb
      if (!is.null(mt)) {
        ix <- match(chave_nome(t$nome), chave_nome(mt$nome))
        t$em_execucao <- mt$em_execucao[ix]; t$ultima_alocacao <- mt$ultima_alocacao[ix]; t$executados <- mt$executados[ix]
        mat <- input$materia %||% TODOS
        t$nivel_mat <- if (mat != TODOS && paste0("mat_", mat) %in% names(mt)) mt[[paste0("mat_", mat)]][ix] else NA_integer_
        if (mat != TODOS) t <- t[!is.na(t$nivel_mat) & t$nivel_mat <= as.integer(input$nivel_max %||% "2"), ]
      } else {
        t$em_execucao <- NA; t$ultima_alocacao <- as.Date(NA); t$executados <- NA; t$nivel_mat <- NA
      }
      if (filtrado()) t <- t[chave_nome(pessoa_canonica(t$nome, mapa())) == chave_nome(pessoa()), ]
      if (nrow(t) == 0) return(tags$p(class = "card-sub", "Ninguém com esse critério no farol."))
      t <- t[order(t$nivel, t$nivel_mat, t$em_execucao, t$ultima_alocacao, na.last = TRUE), ]
      rot_mat <- c("1" = "Domina", "2" = "Básico", "3" = "Não sabe")
      tags$div(class = "tabela-rolagem",
        tags$table(class = "tabela-simples tabela-farol",
          tags$thead(tags$tr(tags$th("Membro"), tags$th("Farol"),
                             if (!all(is.na(t$nivel_mat))) tags$th(input$materia),
                             tags$th("Em execução"), tags$th("Executados"), tags$th("Última alocação"),
                             tags$th("Interesse"), tags$th("Farol da semana"))),
          tags$tbody(lapply(seq_len(nrow(t)), function(i) {
            k <- t$nivel[i]
            tags$tr(
              tags$td(tags$strong(t$nome[i])),
              tags$td(tags$span(class = "farol-pill", style = sprintf("--farol:%s", FAROL_NIVEIS$cor[k]),
                                tags$span(class = "farol-ponto"), FAROL_NIVEIS$rotulo[k])),
              if (!all(is.na(t$nivel_mat))) tags$td(rot_mat[as.character(t$nivel_mat[i])]),
              tags$td(t$em_execucao[i] %|NA|% "-"), tags$td(t$executados[i] %|NA|% "-"),
              tags$td(if (is.na(t$ultima_alocacao[i])) "-" else fmt_data(t$ultima_alocacao[i])),
              tags$td(t$interesse[i] %|NA|% "-"),
              tags$td(if (t$atualizado[i]) "Respondeu" else tags$span(class = "texto-alerta", "Não respondeu")))
          }))))
    })
  })
}
