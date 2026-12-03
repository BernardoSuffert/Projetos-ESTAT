# Pagina: Gestao -----------------------------------------------------------------

gestao_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(class = "barra-filtro",
      selectizeInput(ns("diretoria"), "Diretoria", choices = c("Todas as diretorias" = TODOS), selected = TODOS),
      uiOutput(ns("aviso_filtro"), class = "aviso-filtro")),
    uiOutput(ns("cards_acomp")),
    tags$div(class = "grade-graficos",
      card_grafico("Bem-estar e motivação por quinzena", "acompanhamento",
        plotly::plotlyOutput(ns("g_acomp"), height = "240px"),
        legenda(c("Como se sentiu (1 a 5)" = paste0("linha:", CORES$vermelho), "Motivação (1 a 5)" = paste0("linha:", CORES$escuro)))),
      card_grafico("Como as pessoas se sentiram", "acompanhamento",
        plotly::plotlyOutput(ns("g_sentimento"), height = "240px"),
        legenda(stats::setNames(rev(SENTIMENTOS$cor), rev(SENTIMENTOS$rotulo)))),
      card_grafico("O que foi bom", "acompanhamento", uiOutput(ns("lista_bom"))),
      card_grafico("Maiores desafios", "acompanhamento", uiOutput(ns("lista_desafio")))
    ),
    uiOutput(ns("cards_infracoes")),
    tags$div(class = "grade-graficos grade-3",
      card_grafico("Pontuação média por membro, por diretoria", "infracoes", uiOutput(ns("inf_diretoria"))),
      card_grafico("Motivos das infrações no período", "infracoes", uiOutput(ns("inf_motivos"))),
      card_grafico("Infrações registradas por mês", "infracoes",
        plotly::plotlyOutput(ns("g_infracoes"), height = "240px"),
        legenda(c("Advertência" = "#E5CFCD", "Leve" = CORES$rosado, "Média" = CORES$vermelho, "Grave" = CORES$escuro)))
    ),
    uiOutput(ns("cards_caixa")),
    tags$div(class = "grade-graficos",
      card_grafico("Entradas e saídas por mês", "caixa",
        plotly::plotlyOutput(ns("g_caixa"), height = "240px"),
        legenda(c("Entradas" = "#2E7D4F", "Saídas" = CORES$vermelho, "Investido no membro" = "#D9A92B"))),
      card_grafico("Para onde foi o dinheiro", "caixa", uiOutput(ns("caixa_categorias")),
        tags$div(class = "legenda",
          tags$span(class = "legenda-item", tags$span(class = "legenda-cor", style = "background:#D9A92B"), "Investimento no membro"),
          tags$span(class = "legenda-item", tags$span(class = "legenda-cor", style = "background:#E3B95A80"), "Parte é investimento no membro"),
          tags$span(class = "legenda-item", tags$span(class = "legenda-cor", style = paste0("background:", CORES$vermelho)), "Outros gastos")))
    ),
    uiOutput(ns("cards")),
    uiOutput(ns("cards_calendario")),
    tags$div(class = "grade-calendario",
      card_grafico("Calendário da equipe", "calendario", uiOutput(ns("calendario")),
        tags$div(class = "legenda legenda-cal",
          tags$span(class = "legenda-item", tags$span(class = "cal-chip cal-aniv", icon("cake-candles"), "Aniversário")),
          tags$span(class = "legenda-item", tags$span(class = "cal-chip cal-data", icon("star"), "Data comemorativa")),
          tags$span(class = "legenda-item", tags$span(class = "cal-chip cal-feriado", icon("flag"), "Feriado")),
          tags$span(class = "legenda-item", tags$span(class = "legenda-cor cal-heat-amostra"), "Fundo: pessoas com prova importante no dia"))),
      card_grafico("Próximas datas", "calendario", uiOutput(ns("proximas")))
    ),
    tags$div(class = "grade-graficos",
      card_grafico("Mapa de calor das provas", "provas",
        plotly::plotlyOutput(ns("g_provas"), height = "260px"),
        tags$p(class = "card-sub", "Cada quadrado é um dia. A cor mostra quantas pessoas têm prova ou entrega de prioridade 4 ou 5. Clique num dia para filtrar a página por aquele mês.")),
      card_grafico("Semanas mais carregadas", "provas", uiOutput(ns("semanas")))
    ),
    tags$div(class = "grade-graficos",
      card_grafico("Evolução da nota de clima", "gestao",
        plotly::plotlyOutput(ns("g_clima"), height = "240px"),
        legenda(c("Nota de clima (0 a 10)" = paste0("linha:", CORES$vermelho)))),
      card_grafico("Diversidade: membros x meta", "gestao",
        plotly::plotlyOutput(ns("g_div"), height = "240px"),
        legenda(c("Membros em grupos de diversidade" = CORES$vermelho, "Meta" = paste0("linha:", CORES$escuro))))
    ),
    rodape_pagina(ns, c(
      "Engajamento e tempo de permanência no MEJ: Portal BJ.",
      "Nota de clima: média das notas mensais da pesquisa de clima dentro do período.",
      "Diversidade: valor do último mês do período, comparado com a meta.",
      "Filtro de diretoria: vale para acompanhamento, infrações, provas e aniversários. A diretoria de cada pessoa vem da coluna diretoria da aba pessoas (se existir), senão da última resposta do acompanhamento quinzenal, senão da última infração. O fluxo de caixa é sempre da empresa toda.",
      "Acompanhamento quinzenal: planilha Acompanhamento Quinzenal 26.2. Como se sentiu: Péssimo = 1, Mal = 2, Normal = 3, Bem = 4, Excelente = 5. Motivação: nota de 1 a 5. Médias das respostas das quinzenas que começam no período. O painel mostra só números agregados, nunca respostas individuais nem os textos abertos.",
      "Última quinzena: a mais recente com respostas suficientes (pelo menos 3 e pelo menos 30% do número de respostas da quinzena mais respondida). Os gráficos também deixam de fora as quinzenas com poucas respostas, que ainda estão em andamento. Taxa de resposta: respostas da quinzena sobre os membros ativos da aba pessoas.",
      "Infrações: planilha Infrações 2026, aba Registro. Ativa = criada até a data de referência e com vencimento depois dela. Pontuação média = soma dos pontos ativos dos membros atuais dividida pelo número de membros (com ou sem infração).",
      "Motivos: agrupados pelo texto do motivo (formulários, horas mínimas, falta ou atraso, entrega fora do prazo, meta de prospecção, conduta).",
      "Fluxo de caixa: planilha Fluxo de caixa 2026, aba Registros, pela data do lançamento. Transferências entre contas ficam fora das entradas e saídas.",
      "Investido no membro: saídas marcadas como Sim na coluna Investimento no membro. Linhas sem marcação seguem a categoria (evento interno, evento externo, mimos, capacitação, bonificação, Estatscore, sede, auxílio Uber e produtos contam como investimento; plataforma, terceirização e semestralidade não). Outro sem marcação fica como não classificado. Algumas assinaturas contam sempre como investimento no membro, pela especificação (lista em ESPECIFICACOES_INVESTIMENTO_MEMBRO, R/config.R).",
      "Calendário: aba calendario da planilha de bases (aniversários, datas comemorativas, feriados e eventos). Linhas sem ano se repetem todo ano; para um evento da ESTAT, acrescente uma linha com o tipo Evento ESTAT.",
      "Provas: aba provas da planilha de bases, uma linha por prova ou entrega, com a prioridade de 1 a 5 que cada membro informou. Prioridade em branco conta como 3.",
      "Prova importante: prioridade 4 ou 5. O fundo do calendário e o mapa de calor mostram quantas pessoas diferentes têm prova importante no dia.",
      "Semanas mais carregadas: de segunda a domingo, dentro do período, pelo número de pessoas com prova importante."))
  )
}

gestao_server <- function(id, dados, periodo, graficos) {
  moduleServer(id, function(input, output, session) {
    servidor_sugestao(input, session, "Gestão")
    g <- reactive(calc_gestao(dados()$clima, dados()$diversidade, periodo()))
    g_graf <- reactive(calc_gestao(dados()$clima, dados()$diversidade, graficos()$periodo))

    output$cards <- renderUI({
      gg <- g(); pb <- dados()$portal
      falta <- max(gg$div_meta - gg$div_atual, 0)
      card_portal <- function(nome) {
        r <- pb[pb$indicador == nome, ]
        if (!nrow(r)) return(NULL)
        card_kpi(nome, fmt_num(r$alcancado), paste0("Meta ", fmt_num(r$meta), " · gap ", fmt_num(max(r$meta - r$alcancado, 0))),
                 "portal", status = if (r$alcancado >= r$meta) "Batida" else "Em aberto", progresso = seguro_div(r$alcancado, r$meta))
      }
      tagList(
        secao("Clima e diversidade", NULL,
          card_kpi("Nota de clima", ou_sem_dados(gg$clima, fmt_num(gg$clima, 2)), "Média do período, de 0 a 10", "gestao"),
          card_kpi("Membros em grupos de diversidade", ou_sem_dados(gg$div_atual, fmt_num(gg$div_atual)), "Último mês do período", "gestao"),
          card_kpi("Falta para a meta de diversidade", ou_sem_dados(gg$div_meta, fmt_num(falta)), paste("Meta", ou_sem_dados(gg$div_meta, fmt_num(gg$div_meta))), "gestao", alerta = falta > 0),
          card_kpi("Atingimento da meta de diversidade", ou_sem_dados(gg$div_meta, fmt_pct(seguro_div(gg$div_atual, gg$div_meta), 1)), "Último mês do período",
                   "gestao", progresso = seguro_div(gg$div_atual, gg$div_meta))),
        secao("Movimento Empresa Júnior", "Atualização manual a partir do Portal",
          card_portal("Engajamento com o MEJ"), card_portal("Tempo de permanência no MEJ"))
      )
    })

    # ---- Filtro de diretoria ----
    mg <- reactive(mapa_gestao(dados()))
    observe({
      m <- mg()
      dirs <- sort(setdiff(unique(c(m$diretoria_de(m$membros), dados()$acompanhamento$diretoria)), c("Sem diretoria", "")))
      atual <- isolate(input$diretoria)
      updateSelectizeInput(session, "diretoria", choices = c("Todas as diretorias" = TODOS, dirs),
                           selected = if (is.null(atual) || !atual %in% dirs) TODOS else atual)
    })
    dir_sel <- reactive(if (is.null(input$diretoria) || input$diretoria == TODOS) "" else input$diretoria)
    output$aviso_filtro <- renderUI({
      if (nzchar(dir_sel())) tagList("Mostrando ", tags$strong(dir_sel()), " no acompanhamento, nas infrações, nas provas e nos aniversários. O fluxo de caixa é sempre da empresa toda.")
      else "Escolha uma diretoria para ver só as pessoas dela."
    })
    # Dados com provas e aniversarios filtrados pela diretoria.
    dg <- reactive({
      d <- dados(); s <- dir_sel()
      if (!nzchar(s)) return(d)
      m <- mg()
      if (!is.null(d$provas) && nrow(d$provas)) d$provas <- d$provas[m$diretoria_de(d$provas$pessoa) == s, ]
      if (!is.null(d$calendario) && nrow(d$calendario)) {
        aniv <- d$calendario$tipo == "Aniversário"
        quem <- sub("^Aniversário de ", "", d$calendario$titulo)
        d$calendario <- d$calendario[!aniv | m$diretoria_de(quem) == s, ]
      }
      d
    })

    # ---- Acompanhamento quinzenal ----
    acomp <- reactive({
      a <- dados()$acompanhamento
      if (!is.null(a) && nzchar(dir_sel())) a <- a[a$diretoria == dir_sel(), ]
      a
    })
    ac <- reactive(calc_acompanhamento(acomp(), periodo()))
    ac_g <- reactive(calc_acompanhamento(acomp(), graficos()$periodo))
    membros_sel <- reactive({
      m <- mg(); mb <- m$membros
      if (nzchar(dir_sel())) mb <- mb[m$diretoria_de(mb) == dir_sel()]
      mb
    })

    output$cards_acomp <- renderUI({
      a <- ac(); n_m <- length(membros_sel())
      rot <- function(x) if (is.na(x)) "" else SENTIMENTOS$rotulo[max(1, min(5, round(x)))]
      if (a$n == 0) return(secao("Acompanhamento quinzenal", "Sem respostas no período",
        card_kpi("Como a equipe se sentiu", "Sem dados", NULL, "acompanhamento")))
      secao("Acompanhamento quinzenal", paste0("Respostas de ", fmt_num(a$respondentes), " pessoas no período · como se sentiram nos últimos 15 dias"),
        card_kpi("Como a equipe se sentiu", fmt_num(a$bem_estar, 2), paste0("De 1 a 5 · em média \"", rot(a$bem_estar), "\" no período"),
                 "acompanhamento", progresso = (a$bem_estar - 1) / 4),
        card_kpi("Motivação para as prioridades", fmt_num(a$motivacao, 2), "De 1 a 5 · média do período", "acompanhamento",
                 progresso = (a$motivacao - 1) / 4),
        card_kpi("Na última quinzena", fmt_num(a$ult_bem_estar, 2),
                 paste0("Quinzena de ", format(a$ultima, "%d/%m"), " · ", plural(a$ult_mal, "pessoa se sentiu", "pessoas se sentiram"), " mal ou péssimo"),
                 "acompanhamento", alerta = a$ult_mal >= 3),
        card_kpi("Taxa de resposta", fmt_pct(seguro_div(a$resp_ultima, n_m)),
                 paste(a$resp_ultima, "de", n_m, "membros na última quinzena"), "acompanhamento",
                 progresso = seguro_div(a$resp_ultima, n_m), alerta = isTRUE(seguro_div(a$resp_ultima, n_m) < 0.7)))
    })

    rotulos_quinzena <- function(q) {
      r <- format(q, "%d/%m")
      attr(r, "meses") <- as.character(lubridate::floor_date(q, "month"))
      attr(r, "destaque") <- if (!is.null(graficos()$mes)) as.character(graficos()$mes) else NULL
      r
    }

    output$g_acomp <- plotly::renderPlotly({
      a <- ac_g()
      if (is.null(a$serie)) return(grafico_vazio("Sem respostas no período"))
      grafico_linhas(rotulos_quinzena(a$serie$quinzena),
                     list("Como se sentiu" = a$serie$bem_estar, "Motivação" = a$serie$motivacao),
                     list("Como se sentiu" = CORES$vermelho, "Motivação" = CORES$escuro), tracejado = "Motivação",
                     formato_hover = "%{y:.2f}") |>
        plotly::layout(yaxis = list(range = c(1, 5.2), rangemode = "normal"))
    })

    output$g_sentimento <- plotly::renderPlotly({
      a <- ac_g()
      if (is.null(a$serie)) return(grafico_vazio("Sem respostas no período"))
      series <- lapply(rev(SENTIMENTOS$rotulo), function(k) a$serie[[k]]); names(series) <- rev(SENTIMENTOS$rotulo)
      grafico_barras_empilhadas(rotulos_quinzena(a$serie$quinzena), series,
                                stats::setNames(as.list(rev(SENTIMENTOS$cor)), rev(SENTIMENTOS$rotulo)))
    })

    output$lista_bom <- renderUI({
      b <- ac()$bom; if (is.null(b)) return(tags$p(class = "card-sub", "Sem respostas no período."))
      b <- utils::head(b, 7)
      tagList(barras_html(b$item, b$pct, fmt_pct(b$pct), cores = rep("#2E7D4F", nrow(b)), maximo = 1),
              tags$p(class = "card-sub", "Percentual das respostas que marcaram cada item."))
    })
    output$lista_desafio <- renderUI({
      b <- ac()$desafio; if (is.null(b)) return(tags$p(class = "card-sub", "Sem respostas no período."))
      b <- utils::head(b, 7)
      tagList(barras_html(b$item, b$pct, fmt_pct(b$pct), maximo = 1),
              tags$p(class = "card-sub", "Percentual das respostas que marcaram cada item."))
    })

    # ---- Infracoes ----
    infr <- reactive({
      i <- dados()$infracoes
      if (!is.null(i) && nzchar(dir_sel())) i <- i[mg()$diretoria_de(i$membro) == dir_sel(), ]
      i
    })
    inf <- reactive(calc_infracoes(infr(), periodo(), mg()$chave(membros_sel()), mg()$chave))
    inf_g <- reactive(calc_infracoes(infr(), graficos()$periodo, mg()$chave(membros_sel()), mg()$chave))

    output$cards_infracoes <- renderUI({
      r <- inf()
      secao("Infrações", paste("Situação em", fmt_data(data_referencia(periodo()))),
        card_kpi("Pontuação média por membro", fmt_num(r$media, 1),
                 paste0(fmt_num(r$pontos_membros), " pontos ativos em ", r$n_membros, " membros"), "infracoes"),
        card_kpi("Infrações ativas", fmt_num(r$ativas), "Ainda não venceram", "infracoes", alerta = r$ativas > 0),
        card_kpi("Membros sem infração ativa", paste(r$sem, "de", r$n_membros), "Membros atuais", "infracoes",
                 progresso = seguro_div(r$sem, r$n_membros)),
        card_kpi("Infrações registradas no período", fmt_num(r$no_periodo),
                 if (!is.null(r$por_categoria)) paste0("Motivo mais comum: ", tolower(r$por_categoria$item[1])) else NULL, "infracoes"))
    })

    output$inf_diretoria <- renderUI({
      m <- mg(); i <- dados()$infracoes
      if (is.null(i)) return(tags$p(class = "card-sub", "Sem dados."))
      dirs <- sort(setdiff(unique(m$diretoria_de(m$membros)), "Sem diretoria"))
      if (nzchar(dir_sel())) dirs <- dir_sel()
      med <- vapply(dirs, function(dd) {
        mb <- m$membros[m$diretoria_de(m$membros) == dd]
        calc_infracoes(i[m$diretoria_de(i$membro) == dd, ], periodo(), m$chave(mb), m$chave)$media
      }, numeric(1))
      o <- order(-med)
      n_mb <- vapply(dirs, function(dd) sum(m$diretoria_de(m$membros) == dd), numeric(1))
      tagList(barras_html(paste0(dirs[o], " (", n_mb[o], ")"), med[o], fmt_num(med[o], 1)),
              tags$p(class = "card-sub", "Pontos ativos por membro. Entre parênteses, quantos membros a diretoria tem."))
    })

    output$inf_motivos <- renderUI({
      r <- inf(); c <- r$por_categoria
      if (is.null(c)) return(tags$p(class = "card-sub", "Nenhuma infração registrada no período."))
      barras_html(c$item, c$n, plural(c$n, "infração", "infrações"))
    })

    output$g_infracoes <- plotly::renderPlotly({
      r <- inf_g()
      if (is.null(r$por_mes) || sum(unlist(r$por_mes)) == 0) return(grafico_vazio("Nenhuma infração registrada no período"))
      grafico_barras_empilhadas(rotulo_mes(r$meses, graficos()$mes), r$por_mes,
        list("Advertência" = "#E5CFCD", "Leve" = CORES$rosado, "Média" = CORES$vermelho, "Grave" = CORES$escuro),
        formato = "", formato_hover = "%{y}")
    })

    # ---- Fluxo de caixa ----
    cx <- reactive(calc_caixa(dados()$caixa, periodo()))
    cx_g <- reactive(calc_caixa(dados()$caixa, graficos()$periodo))

    output$cards_caixa <- renderUI({
      c <- cx()
      if (is.null(c)) return(NULL)
      secao("Fluxo de caixa", "Empresa toda · lançamentos do período, sem transferências entre contas",
        card_kpi("Entradas no período", fmt_moeda(c$entradas), "Dinheiro que entrou na conta", "caixa"),
        card_kpi("Saídas no período", fmt_moeda(c$saidas), paste(c$linhas_saida, "lançamentos"), "caixa"),
        card_kpi("Resultado do período", fmt_moeda(c$saldo), "Entradas menos saídas", "caixa", alerta = c$saldo < 0),
        card_kpi("Investido no membro", fmt_pct(c$pct_membro, 1),
                 paste0(fmt_moeda(c$investido), " das saídas", if (c$nao_classificado > 0) paste0(" · ", fmt_moeda(c$nao_classificado), " sem classificação") else ""),
                 "caixa", progresso = c$pct_membro))
    })

    output$g_caixa <- plotly::renderPlotly({
      c <- cx_g()
      if (is.null(c) || sum(c$entradas_mes + c$saidas_mes) == 0) return(grafico_vazio("Sem lançamentos no período"))
      grafico_barras_agrupadas(rotulo_mes(c$meses, graficos()$mes),
        list("Entradas" = c$entradas_mes, "Saídas" = c$saidas_mes, "Investido no membro" = c$membro_mes),
        list("Entradas" = "#2E7D4F", "Saídas" = CORES$vermelho, "Investido no membro" = "#D9A92B")) |>
        plotly::layout(yaxis = list(tickprefix = "R$ ", separatethousands = TRUE))
    })

    output$caixa_categorias <- renderUI({
      c <- cx()
      if (is.null(c) || is.null(c$categorias)) return(tags$p(class = "card-sub", "Sem saídas no período."))
      g <- utils::head(c$categorias, 10)
      cor <- ifelse(g$membro == "Sim", "#D9A92B", ifelse(g$membro == "Parte", "#E3B95A80", CORES$vermelho))
      barras_html(g$categoria, g$valor, paste0(fmt_moeda(g$valor), " · ", fmt_pct(g$valor / c$saidas)), cores = cor)
    })

    # ---- Calendario da equipe ----
    mes_cal <- reactiveVal(lubridate::floor_date(Sys.Date(), "month"))
    observeEvent(graficos()$mes, if (!is.null(graficos()$mes)) mes_cal(graficos()$mes), ignoreNULL = FALSE)
    observeEvent(input$cal_ant, mes_cal(seq(mes_cal(), by = "-1 month", length.out = 2)[2]))
    observeEvent(input$cal_prox, mes_cal(seq(mes_cal(), by = "1 month", length.out = 2)[2]))
    observeEvent(input$cal_hoje, mes_cal(lubridate::floor_date(Sys.Date(), "month")))

    output$cards_calendario <- renderUI({
      d <- dg(); hoje <- Sys.Date()
      prox <- datas_calendario(d$calendario, hoje, hoje + 365)
      aniv <- prox[prox$tipo == "Aniversário", ][1, ]
      datas30 <- prox[prox$data <= hoje + 30 & prox$tipo != "Aniversário", ]
      k7 <- carga_provas(d$provas, hoje, hoje + 6)
      pessoas7 <- if (nrow(k7)) length(unique(d$provas$pessoa[d$provas$data >= hoje & d$provas$data <= hoje + 6 & d$provas$prioridade >= 4])) else 0
      pior <- if (nrow(k7)) k7[which.max(k7$altas), ] else NULL
      quando <- function(x) if (x == hoje) "hoje" else if (x == hoje + 1) "amanhã" else format(x, "%d/%m")
      secao("Calendário da equipe", "Aniversários, datas para post e evento e semanas de prova",
        card_kpi("Próximo aniversário",
                 if (is.na(aniv$data)) "Nenhum" else sub("^Aniversário de ", "", aniv$titulo),
                 if (is.na(aniv$data)) NULL else paste(quando(aniv$data), "·", dia_semana(aniv$data)), "calendario"),
        card_kpi("Datas nos próximos 30 dias", fmt_num(nrow(datas30)),
                 if (nrow(datas30)) paste0("Próxima: ", datas30$titulo[1], ", ", quando(datas30$data[1])) else "Nenhuma data comemorativa", "calendario"),
        card_kpi("Pessoas com prova importante nos próximos 7 dias", fmt_num(pessoas7),
                 if (!is.null(pior) && pior$altas > 0) paste0("Dia mais pesado: ", format(pior$data, "%d/%m"), " (", pior$altas, " pessoas)") else "Semana tranquila",
                 "provas", alerta = pessoas7 >= 10))
    })

    output$calendario <- renderUI({
      d <- dg(); m <- mes_cal()
      ini <- m; fim <- lubridate::ceiling_date(m, "month") - 1
      ev <- datas_calendario(d$calendario, ini, fim)
      k <- carga_provas(d$provas, ini, fim)
      max_altas <- max(c(1, carga_provas(d$provas)$altas))
      grade_ini <- ini - (as.integer(format(ini, "%u")) - 1)
      grade_fim <- fim + (7 - as.integer(format(fim, "%u")))
      dias <- seq(grade_ini, grade_fim, by = "day")
      chip <- function(tipo, texto) {
        cl <- switch(tipo, "Aniversário" = "cal-aniv", "Feriado" = "cal-feriado", "Evento ESTAT" = "cal-evento", "cal-data")
        ic <- switch(tipo, "Aniversário" = "cake-candles", "Feriado" = "flag", "Evento ESTAT" = "calendar-check", "star")
        tags$span(class = paste("cal-chip", cl), title = texto, icon(ic), sub("^Aniversário de ", "", texto))
      }
      celulas <- lapply(dias, function(dd) {
        fora <- dd < ini || dd > fim
        e <- ev[ev$data == dd, ]
        kk <- k[k$data == dd, ]
        altas <- if (nrow(kk)) kk$altas else 0
        alpha <- if (altas > 0) 0.08 + 0.5 * min(altas / max_altas, 1) else 0
        tags$div(class = paste("cal-dia", if (fora) "cal-fora", if (dd == Sys.Date()) "cal-hoje"),
          style = if (alpha > 0 && !fora) sprintf("background: rgba(105,16,19,%.2f)", alpha),
          title = if (nrow(kk)) gsub("<br>", "\n", kk$detalhe) else NULL,
          tags$span(class = "cal-num", format(dd, "%d")),
          if (!fora) lapply(seq_len(nrow(e)), function(i) chip(e$tipo[i], e$titulo[i])),
          if (!fora && altas > 0) tags$span(class = "cal-provas", plural(altas, "pessoa", "pessoas"), " em prova"))
      })
      tags$div(class = "cal",
        tags$div(class = "cal-cab",
          actionButton(session$ns("cal_ant"), NULL, icon = icon("chevron-left"), class = "btn-icone", `aria-label` = "Mês anterior"),
          tags$strong(paste(MESES_COMPLETOS[as.integer(format(m, "%m"))], format(m, "%Y"))),
          actionButton(session$ns("cal_prox"), NULL, icon = icon("chevron-right"), class = "btn-icone", `aria-label` = "Próximo mês"),
          actionLink(session$ns("cal_hoje"), "Hoje", class = "cal-link-hoje")),
        tags$div(class = "cal-grade",
          lapply(c("Seg", "Ter", "Qua", "Qui", "Sex", "Sáb", "Dom"), function(x) tags$div(class = "cal-sem", x)),
          celulas))
    })

    output$proximas <- renderUI({
      d <- dg(); hoje <- Sys.Date()
      ev <- datas_calendario(d$calendario, hoje, hoje + 45)
      if (nrow(ev) == 0) return(tags$p(class = "card-sub", "Nenhuma data nos próximos 45 dias."))
      tags$ul(class = "lista-datas", lapply(seq_len(nrow(ev)), function(i) {
        dd <- ev$data[i]; faltam <- as.integer(dd - hoje)
        tags$li(
          tags$span(class = "lista-datas-dia", format(dd, "%d/%m"), tags$small(dia_semana(dd, TRUE))),
          tags$span(class = "lista-datas-titulo", ev$titulo[i], tags$small(ev$tipo[i])),
          tags$span(class = "lista-datas-faltam", if (faltam == 0) "hoje" else if (faltam == 1) "amanhã" else paste("em", faltam, "dias")))
      }))
    })

    output$g_provas <- plotly::renderPlotly({
      d <- dg(); per <- graficos()$periodo
      pv <- d$provas[d$provas$data >= per[1] & d$provas$data <= per[2], ]
      if (nrow(pv) == 0) return(grafico_vazio("Sem provas cadastradas no período"))
      ini <- lubridate::floor_date(min(pv$data), "week", week_start = 1)
      fim <- max(pv$data)
      dias <- seq(ini, fim + (7 - as.integer(format(fim, "%u"))), by = "day")
      k <- carga_provas(pv)
      semanas <- unique(lubridate::floor_date(dias, "week", week_start = 1))
      z <- matrix(NA_real_, 7, length(semanas)); txt <- matrix("", 7, length(semanas)); cd <- matrix("", 7, length(semanas))
      for (dd in as.list(dias)) {
        j <- match(lubridate::floor_date(dd, "week", week_start = 1), semanas); i <- as.integer(format(dd, "%u"))
        kk <- k[k$data == dd, ]
        z[i, j] <- if (nrow(kk)) kk$altas else 0
        txt[i, j] <- paste0("<b>", paste0(format(dd, "%d/%m"), " (", dia_semana(dd, TRUE), ")"), "</b><br>",
                            if (nrow(kk)) paste0(kk$altas, " com prova importante · ", kk$pessoas, " com alguma prova<br><br>",
                                                 paste(utils::head(strsplit(kk$detalhe, "<br>")[[1]], 8), collapse = "<br>"),
                                                 if (kk$pessoas > 8) "<br>..." else "") else "Sem provas")
        cd[i, j] <- as.character(lubridate::floor_date(dd, "month"))
      }
      x <- format(semanas, "%d/%m")
      p <- plotly::plot_ly(x = x, y = c("Seg", "Ter", "Qua", "Qui", "Sex", "Sáb", "Dom"), z = z, type = "heatmap",
                           text = txt, customdata = cd, hovertemplate = "%{text}<extra></extra>", xgap = 3, ygap = 3,
                           colorscale = list(c(0, "#F3EEE6"), c(0.0001, "#EBC9C5"), c(0.5, "#B5524F"), c(1, CORES$vermelho)),
                           showscale = FALSE)
      p <- layout_estat(p)
      p <- plotly::layout(p, yaxis = list(autorange = "reversed", type = "category", gridcolor = "rgba(0,0,0,0)"),
                          xaxis = list(type = "category", tickangle = 0, nticks = 12), hovermode = "closest")
      htmlwidgets::onRender(p, "function(el) { if (window.estatLigarGrafico) estatLigarGrafico(el); }")
    })

    output$semanas <- renderUI({
      d <- dg(); per <- graficos()$periodo
      s <- semanas_carregadas(d$provas, per[1], per[2])
      if (is.null(s)) return(tags$p(class = "card-sub", "Sem provas importantes no período."))
      maxp <- max(s$pessoas)
      tags$div(class = "lista-semanas",
        lapply(seq_len(nrow(s)), function(i) {
          ini <- s$semana[i]
          tags$div(class = "semana-linha",
            tags$span(class = "semana-rotulo", paste0(format(ini, "%d/%m"), " a ", format(ini + 6, "%d/%m"))),
            tags$div(class = "semana-barra", tags$div(style = sprintf("width:%.0f%%", 100 * s$pessoas[i] / maxp))),
            tags$span(class = "semana-valor", plural(s$pessoas[i], "pessoa", "pessoas")))
        }),
        tags$p(class = "card-sub", "Evite marcar evento, assembleia ou prazo de projeto nessas semanas."))
    })

    output$g_clima <- plotly::renderPlotly({
      gg <- g_graf()
      grafico_linhas(rotulo_mes(gg$clima_meses, graficos()$mes), list("Clima" = gg$clima_vals), list("Clima" = CORES$vermelho),
                     formato_hover = "%{y:.2f}") |>
        plotly::layout(yaxis = list(range = c(0, 10), rangemode = "normal"))
    })

    output$g_div <- plotly::renderPlotly({
      gg <- g_graf()
      grafico_barras_meta(rotulo_mes(gg$div_meses, graficos()$mes), gg$div_vals, gg$div_metas, nome = "Membros")
    })
  })
}
