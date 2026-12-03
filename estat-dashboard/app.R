# Painel ESTAT -------------------------------------------------------------------
# Dashboard de gestão da ESTAT Consultoria Estatística.
# Para rodar:  shiny::runApp()   (a partir desta pasta)

library(shiny)

# Le o .Renviron desta pasta (token do Pipefy, modo de armazenamento), mesmo que o
# RStudio tenha sido aberto em outra pasta.
if (file.exists(".Renviron")) readRenviron(".Renviron")

for (arquivo in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(arquivo, encoding = "UTF-8")

PAGINAS <- list(
  geral     = list(rotulo = "Visão Geral",          kicker = "ESTAT",        sub = "Metas da rede e principais números da empresa"),
  executiva = list(rotulo = "Diretoria Executiva",  kicker = "Planejamento", sub = "Planejamento estratégico e acompanhamento de demandas"),
  gestao    = list(rotulo = "Gestão",               kicker = "Diretoria",    sub = "Clima, diversidade e engajamento"),
  negocios  = list(rotulo = "Negócios",             kicker = "Diretoria",    sub = "Funil comercial e faturamento"),
  projetos  = list(rotulo = "Projetos",             kicker = "Diretoria",    sub = "Portfólio, execução e alocação")
)

carregar_tudo <- function(forcar = FALSE) {
  d <- list(
    portal = carregar_portal(), metas = carregar_metas(), vendas = carregar_vendas(),
    negocios = carregar_negocios(forcar), projetos = carregar_projetos(forcar), qualidade = carregar_qualidade(),
    clima = carregar_clima(), diversidade = carregar_diversidade(),
    objetivos = carregar_objetivos(), planos = carregar_planos(), premissas = carregar_premissas(),
    pessoas = carregar_pessoas(), calendario = carregar_calendario(), provas = carregar_provas(),
    acompanhamento = carregar_acompanhamento(), infracoes = carregar_infracoes(), caixa = carregar_caixa()
  )
  # Leads do Pipefy completados com os contratos da planilha de vendas.
  d$leads <- combinar_leads(d$negocios, d$vendas)
  # Farol de Alocacao: historico (com CSAT), farol dos membros e materias.
  d$farol <- carregar_farol()
  d$projetos_farol <- projetos_farol(d$farol$historico, d$projetos)
  d
}

ano_atual <- as.integer(format(Sys.Date(), "%Y"))

# Primeira carga ao iniciar o app: define quais fontes estao reais ou simuladas
# antes de montar a tela (selo "Dados simulados" e etiquetas).
invisible(carregar_tudo())

ui <- fluidPage(
  title = "Painel ESTAT",
  lang = "pt-BR",
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Montserrat:wght@400;500;600;700;800&display=swap"),
    tags$link(rel = "stylesheet", href = "estat.css"),
    tags$script(src = "estat.js")
  ),
  tags$div(class = "app",
    tags$aside(class = "menu",
      tags$div(class = "menu-marca",
        tags$img(src = "logo-estat-branco.png", alt = "ESTAT"),
        tags$span(class = "menu-sub", "Painel de gestão"),
        if (ha_dados_simulados()) tags$span(class = "selo-simulado", title = "Algumas fontes ainda usam dados simulados", "Dados simulados")),
      tags$nav(class = "menu-nav", `aria-label` = "Páginas do dashboard",
        lapply(names(PAGINAS), function(p) {
          tags$button(type = "button", class = paste("menu-item", if (p == "geral") "ativo"), `data-pagina` = p,
                      onclick = sprintf("estatIrPara('%s')", p), tags$span(class = "menu-ponto"), PAGINAS[[p]]$rotulo)
        })),
      tags$div(class = "menu-rodape",
        tags$strong("Gestão 2026"),
        tags$span("Fontes: Portal BJ, planilha de vendas, Farol de Alocação, Pipefy de Negócios e Pipefy de Projetos"),
        actionLink("recarregar", "Atualizar dados", icon = icon("rotate-right")))
    ),
    tags$main(class = "conteudo",
      tags$header(class = "cabecalho",
        uiOutput("titulo"),
        tags$div(class = "periodo",
          uiOutput("selo_mes", inline = TRUE),
          uiOutput("selo_fixado", inline = TRUE),
          tags$button(type = "button", id = "periodo-botao", class = "periodo-botao", `aria-expanded` = "false",
                      `aria-controls` = "periodo-painel", onclick = "estatAlternarPeriodo()",
                      icon("calendar"), textOutput("periodo_rotulo", inline = TRUE), icon("chevron-down")),
          tags$div(id = "periodo-painel", class = "periodo-painel", role = "dialog", `aria-label` = "Escolher período",
            dateRangeInput("periodo", "Período", start = as.Date(paste0(ano_atual, "-01-01")),
                           end = as.Date(paste0(ano_atual, "-12-31")), format = "dd/mm/yyyy",
                           language = "pt-BR", separator = "até", weekstart = 0),
            tags$p(class = "periodo-dica", "Digite as datas ou clique no campo para abrir o calendário."),
            tags$div(class = "periodo-atalhos",
              lapply(list(c("mes", "Este mês"), c("mes_passado", "Mês passado"), c("30d", "Últimos 30 dias"),
                          c("semestre", "Semestre atual"), c("ano", "Ano atual")), function(a)
                tags$button(type = "button", class = "chip",
                            onclick = sprintf("Shiny.setInputValue('atalho', '%s', {priority: 'event'})", a[1]), a[2]))),
            tags$div(class = "periodo-fixar",
              checkboxInput("fixar", "Manter este período", FALSE),
              tags$span(class = "periodo-dica", "Vale para todas as páginas e continua salvo quando você voltar ao dashboard neste navegador.")),
            tags$button(type = "button", class = "btn-principal btn-largo", onclick = "estatAlternarPeriodo(false)", "Aplicar")
          )
        )
      ),
      tabsetPanel(id = "paginas", type = "hidden",
        tabPanelBody("geral", geral_ui("geral")),
        tabPanelBody("executiva", executiva_ui("executiva")),
        tabPanelBody("gestao", gestao_ui("gestao")),
        tabPanelBody("negocios", negocios_ui("negocios")),
        tabPanelBody("projetos", projetos_ui("projetos"))
      )
    )
  )
)

server <- function(input, output, session) {
  dados <- reactiveVal(carregar_tudo())
  observeEvent(input$recarregar, {
    dados(carregar_tudo(forcar = TRUE))
    showNotification("Dados atualizados.", type = "message")
  })

  pagina <- reactiveVal("geral")
  observeEvent(input$pagina, {
    if (input$pagina %in% names(PAGINAS)) {
      pagina(input$pagina)
      updateTabsetPanel(session, "paginas", selected = input$pagina)
    }
  })

  output$titulo <- renderUI({
    p <- PAGINAS[[pagina()]]
    tags$div(class = "titulo",
      tags$span(class = "kicker", p$kicker), tags$h1(p$rotulo), tags$p(p$sub))
  })

  # ---- Periodo ----
  # periodo_base: o que esta no calendario. Os graficos mostram sempre o periodo_base.
  # periodo: o que os cartoes usam; vira um mes so quando alguem clica num grafico.
  periodo_base <- debounce(reactive({
    req(input$periodo)
    p <- sort(as.Date(input$periodo))
    req(!any(is.na(p)))
    p
  }), 300)
  mes_grafico <- reactiveVal(NULL)
  observeEvent(periodo_base(), mes_grafico(NULL), ignoreInit = TRUE)
  observeEvent(input$grafico_mes, {
    m <- as.Date(input$grafico_mes$mes)
    if (is.na(m)) return()
    if (!is.null(mes_grafico()) && mes_grafico() == m) mes_grafico(NULL) else mes_grafico(m)
  })
  observeEvent(input$limpar_mes, mes_grafico(NULL))
  periodo <- reactive({
    b <- periodo_base(); m <- mes_grafico()
    if (is.null(m)) return(b)
    c(max(m, b[1]), min(lubridate::ceiling_date(m, "month") - 1, b[2]))
  })
  graficos <- reactive(list(periodo = periodo_base(), mes = mes_grafico()))
  output$selo_mes <- renderUI({
    m <- mes_grafico()
    if (is.null(m)) return(NULL)
    tags$span(class = "selo-mes",
      paste("Mês selecionado:", MESES_ABREV[as.integer(format(m, "%m"))], format(m, "%Y")),
      tags$button(type = "button", onclick = "Shiny.setInputValue('limpar_mes', Date.now())",
                  `aria-label` = "Voltar ao período do calendário", "Voltar ao período"))
  })

  output$periodo_rotulo <- renderText({
    p <- periodo_base(); a <- p[1]; b <- p[2]
    if (format(a, "%m-%d") == "01-01" && format(b, "%m-%d") == "12-31" && format(a, "%Y") == format(b, "%Y"))
      return(paste("Ano", format(a, "%Y")))
    mes <- function(d) tolower(MESES_ABREV[as.integer(format(d, "%m"))])
    curto <- function(d) paste(as.integer(format(d, "%d")), mes(d))
    if (a == b) return(paste(curto(a), format(a, "%Y")))
    if (format(a, "%Y") == format(b, "%Y")) return(paste(curto(a), "a", curto(b), format(b, "%Y")))
    paste(curto(a), format(a, "%Y"), "a", curto(b), format(b, "%Y"))
  })

  observeEvent(input$atalho, {
    h <- Sys.Date()
    ini_mes <- lubridate::floor_date(h, "month")
    faixa <- switch(input$atalho,
      mes = c(ini_mes, lubridate::ceiling_date(h, "month") - 1),
      mes_passado = c(ini_mes - months(1), ini_mes - 1),
      `30d` = c(h - 29, h),
      semestre = if (as.integer(format(h, "%m")) <= 6) as.Date(paste0(format(h, "%Y"), c("-01-01", "-06-30")))
                 else as.Date(paste0(format(h, "%Y"), c("-07-01", "-12-31"))),
      ano = as.Date(paste0(format(h, "%Y"), c("-01-01", "-12-31"))))
    updateDateRangeInput(session, "periodo", start = faixa[1], end = faixa[2])
  })

  # Manter periodo: salvo no navegador (localStorage) pelo estat.js.
  observeEvent(input$periodo_salvo, {
    s <- input$periodo_salvo
    updateDateRangeInput(session, "periodo", start = as.Date(s$inicio), end = as.Date(s$fim))
    updateCheckboxInput(session, "fixar", value = TRUE)
  })
  observeEvent(list(input$periodo, input$fixar), {
    if (isTRUE(input$fixar) && length(input$periodo) == 2)
      session$sendCustomMessage("estatSalvarPeriodo", list(inicio = as.character(input$periodo[1]), fim = as.character(input$periodo[2])))
  }, ignoreInit = TRUE)
  observeEvent(input$fixar, {
    if (!isTRUE(input$fixar)) session$sendCustomMessage("estatLimparPeriodo", list())
  }, ignoreInit = TRUE)
  output$selo_fixado <- renderUI({
    if (isTRUE(input$fixar)) tags$span(class = "selo-fixado", icon("thumbtack"), "Período fixado")
  })

  geral_server("geral", dados, periodo, graficos)
  executiva_server("executiva", dados, periodo)
  gestao_server("gestao", dados, periodo, graficos)
  negocios_server("negocios", dados, periodo, graficos)
  projetos_server("projetos", dados, periodo, graficos)
}

shinyApp(ui, server)
