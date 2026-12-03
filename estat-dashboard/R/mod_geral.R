# Pagina: Visao Geral -------------------------------------------------------------

geral_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("portal")),
    uiOutput(ns("faturamento")),
    tags$div(class = "grade-graficos",
      card_grafico("Faturamento mensal x meta", "vendas",
        plotly::plotlyOutput(ns("g_fat"), height = "240px"),
        legenda(c("Realizado" = CORES$vermelho, "Meta mensal" = paste0("linha:", CORES$escuro))))),
    uiOutput(ns("resumo")),
    rodape_pagina(ns, c(
      "Metas do Portal BJ: copiadas do acompanhamento da Brasil Júnior e atualizadas manualmente na aba portal_bj da planilha de bases.",
      "Exceções calculadas pelo painel, sempre no ano atual (as metas do Portal são as do ciclo vigente e não seguem o filtro de período): Faturamento vem da planilha de vendas (Valor do Contrato) e CSAT é a média das notas dos projetos no Farol de Alocação. Por isso podem diferir do número que aparece no Portal.",
      "Faturamento: soma das vendas da planilha de vendas dentro do período.",
      "Meta do período: meta anual dividida por 12, proporcional aos dias do período.",
      "Atingimento: faturamento do período dividido pela meta do período."))
  )
}

geral_server <- function(id, dados, periodo, graficos) {
  moduleServer(id, function(input, output, session) {
    servidor_sugestao(input, session, "Geral")

    # Metas do Portal BJ. Faturamento e CSAT nao vem do Portal: o realizado e
    # calculado no proprio painel, sempre no ano atual: as metas do Portal sao as
    # do ciclo vigente, entao nao seguem o filtro de periodo.
    # Faturamento: planilha de vendas. CSAT: Farol de Alocacao.
    portal_calculado <- reactive({
      d <- dados(); pb <- d$portal
      ano <- as.integer(format(Sys.Date(), "%Y"))
      ano_todo <- as.Date(paste0(ano, c("-01-01", "-12-31")))
      pb$fonte <- "portal"; pb$nota <- ""
      i <- which(pb$indicador == "Faturamento")
      if (length(i)) {
        v <- calc_vendas(d$vendas, ano_todo, d$metas)
        pb$alcancado[i] <- v$total; pb$fonte[i] <- "vendas"
        pb$nota[i] <- paste("Ano", ano, "· planilha de vendas")
      }
      i <- which(pb$indicador == "CSAT")
      if (length(i)) {
        q <- calc_qualidade_farol(d$projetos_farol, ano_todo)
        pb$alcancado[i] <- if (is.na(q$csat)) NA else q$csat
        pb$fonte[i] <- "qualidade"
        pb$nota[i] <- paste0("Ano ", ano, " · ", plural(q$n_resp, "projeto avaliado", "projetos avaliados"), " no Farol")
      }
      pb
    })

    output$portal <- renderUI({
      pb <- portal_calculado()
      card_portal <- function(i) {
        r <- pb[i, ]
        dig <- if (r$indicador == "CSAT") 2 else 0
        fmt <- if (r$unidade == "moeda") fmt_moeda else function(x) fmt_num(x, dig)
        sem_valor <- is.na(r$alcancado)
        batida <- !sem_valor && r$alcancado >= r$meta
        card_kpi(r$indicador, if (sem_valor) "Sem dados" else fmt(r$alcancado),
                 sub = paste0("Meta ", fmt(r$meta),
                              if (!sem_valor) paste0(" · gap ", fmt(max(r$meta - r$alcancado, 0))),
                              if (nzchar(r$nota)) paste0(" · ", r$nota)),
                 fonte = r$fonte, status = if (sem_valor) NULL else if (batida) "Batida" else "Em aberto",
                 progresso = if (sem_valor) NULL else seguro_div(r$alcancado, r$meta))
      }
      manuais <- pb$fonte == "portal"
      atual <- if (any(manuais)) paste("Atualizado em", fmt_data(max(pb$atualizado_em[manuais]))) else NULL
      tagList(
        secao("Metas do Portal BJ · essenciais", paste("EJ Protagonista ·", atual),
              lapply(which(pb$tipo == "essencial"), card_portal)),
        secao("Metas do Portal BJ · complementares", NULL,
              lapply(which(pb$tipo == "complementar"), card_portal))
      )
    })

    vendas <- reactive(calc_vendas(dados()$vendas, periodo(), dados()$metas))

    output$faturamento <- renderUI({
      v <- vendas()
      secao("Faturamento", "Vendas registradas no período selecionado",
        card_kpi("Faturamento no período", fmt_moeda(v$total), paste0(plural(v$n_vendas, "contrato"), " + ", fmt_moeda(v$recorrente), " recorrente"), "vendas"),
        card_kpi("Meta do período", fmt_moeda(v$meta_periodo), paste("Meta anual", fmt_moeda(v$meta_anual), "(Portal BJ)"), "portal"),
        card_kpi("Falta para a meta", fmt_moeda(v$falta), "Meta do período menos o realizado", "vendas", alerta = v$falta > 0),
        card_kpi("Atingimento da meta", fmt_pct(v$atingimento, 1), "Realizado sobre a meta do período", "vendas",
                 progresso = v$atingimento))
    })

    output$g_fat <- plotly::renderPlotly({
      gr <- graficos()
      v <- calc_vendas(dados()$vendas, gr$periodo, dados()$metas)
      grafico_barras_meta(rotulo_mes(v$meses, gr$mes), v$por_mes, v$meta_mensal, prefixo = "R$ ")
    })

    output$resumo <- renderUI({
      d <- dados(); per <- periodo()
      pr <- calc_projetos(d$projetos, per)
      q <- calc_qualidade_farol(d$projetos_farol, per)
      ng <- calc_negocios(d$leads, per, contratos_vendas(d$vendas))
      v <- vendas()
      g <- calc_gestao(d$clima, d$diversidade, per)
      mej <- d$portal[d$portal$indicador == "Engajamento com o MEJ", ]
      bloco <- function(nome, pagina, l1, l2) {
        tags$div(class = "card-resumo",
          tags$div(class = "card-topo",
            tags$h3(nome),
            tags$button(class = "link-pagina", onclick = sprintf("estatIrPara('%s')", pagina), "Ver página", icon("chevron-right"))),
          tags$span(l1), tags$span(class = "card-sub", l2))
      }
      secao("Resumo das diretorias", NULL, classe_grade = "grade-resumo",
        bloco("Projetos", "projetos",
              paste(pr$concluidos, "concluídos ·", pr$em_andamento, "em andamento"),
              paste0("CSAT ", fmt_num(q$csat, 2), " · ", plural(q$n_resp, "resposta"))),
        bloco("Negócios", "negocios",
              paste(plural(ng$contratos, "contrato fechado", "contratos fechados"), "·", plural(ng$leads, "lead")),
              paste0("Conversão ", fmt_pct(ng$conversao, 1), " · ticket médio ", fmt_moeda(v$ticket))),
        bloco("Gestão", "gestao",
              if (nrow(mej)) paste("Engajamento MEJ", fmt_num(mej$alcancado), "de", fmt_num(mej$meta)) else "",
              paste0("Clima ", fmt_num(g$clima, 2), " · diversidade ", fmt_num(g$div_atual), " de ", fmt_num(g$div_meta))))
    })
  })
}
