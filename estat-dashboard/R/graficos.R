# Graficos (plotly) no padrao visual da ESTAT ----------------------------------

layout_estat <- function(p, y_titulo = NULL, y_formato = NULL, y2 = NULL) {
  p <- plotly::layout(p,
    font = list(family = "Montserrat, Arial, sans-serif", size = 12, color = CORES$escuro),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    margin = list(l = 48, r = if (is.null(y2)) 12 else 48, t = 8, b = 32),
    showlegend = FALSE, bargap = 0.35, hovermode = "x unified",
    hoverlabel = list(font = list(family = "Montserrat, Arial, sans-serif")),
    xaxis = list(title = "", showgrid = FALSE, zeroline = FALSE, linecolor = CORES$borda,
                 tickfont = list(color = CORES$cinza), fixedrange = TRUE, type = "category"),
    yaxis = list(title = y_titulo %||% "", gridcolor = CORES$linha, zeroline = FALSE,
                 tickfont = list(color = CORES$cinza), tickformat = y_formato %||% "",
                 separatethousands = TRUE, fixedrange = TRUE, rangemode = "tozero"),
    separators = ",."
  )
  if (!is.null(y2)) p <- plotly::layout(p, yaxis2 = c(y2, list(overlaying = "y", side = "right", showgrid = FALSE,
    tickfont = list(color = CORES$cinza), fixedrange = TRUE, zeroline = FALSE)))
  plotly::config(p, displayModeBar = FALSE, locale = "pt-BR")
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# Interatividade ------------------------------------------------------------------
# Clicar numa barra ou ponto filtra o painel inteiro por aquele mes (estat.js manda
# o mes em input$grafico_mes). O mes escolhido fica destacado com uma faixa.
interativo <- function(p, rotulos) {
  meses <- attr(rotulos, "meses")
  destaque <- attr(rotulos, "destaque")
  if (!is.null(destaque) && destaque %in% meses) {
    i <- match(destaque, meses) - 1
    p <- plotly::layout(p, shapes = list(list(type = "rect", xref = "x", yref = "paper",
      x0 = i - 0.5, x1 = i + 0.5, y0 = 0, y1 = 1, layer = "below", line = list(width = 0),
      fillcolor = "rgba(105, 16, 19, 0.08)")))
  }
  htmlwidgets::onRender(p, "function(el) { if (window.estatLigarGrafico) estatLigarGrafico(el); }")
}

# Opacidade das barras: com um mes escolhido, os outros ficam apagados.
opacidade_barras <- function(rotulos) {
  meses <- attr(rotulos, "meses"); destaque <- attr(rotulos, "destaque")
  if (is.null(meses) || is.null(destaque) || !destaque %in% meses) return(rep(1, length(rotulos)))
  ifelse(meses == destaque, 1, 0.35)
}

grafico_vazio <- function(msg = "Sem dados no período") {
  p <- plotly::plot_ly(type = "scatter", mode = "markers")
  p <- plotly::layout(p, xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
    annotations = list(list(text = msg, showarrow = FALSE, font = list(color = CORES$cinza, size = 13))),
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)")
  plotly::config(p, displayModeBar = FALSE)
}

# Barras com linha de meta tracejada.
grafico_barras_meta <- function(rotulos, valores, meta = NULL, nome = "Realizado",
                                formato_hover = "%{y:,.0f}", prefixo = "") {
  if (length(valores) == 0) return(grafico_vazio())
  x <- factor(rotulos, levels = rotulos)
  cd <- attr(rotulos, "meses")
  p <- plotly::add_trace(plotly::plot_ly(), x = x, y = valores, type = "bar", name = nome, customdata = cd,
                         marker = list(color = CORES$vermelho, opacity = opacidade_barras(rotulos)),
                         hovertemplate = paste0("%{x}: ", prefixo, formato_hover, "<extra></extra>"))
  if (!is.null(meta)) {
    p <- plotly::add_trace(p, x = x, y = meta, type = "scatter", mode = "lines", name = "Meta", customdata = cd,
                           line = list(color = CORES$escuro, dash = "dash", width = 2),
                           hovertemplate = paste0("Meta: ", prefixo, formato_hover, "<extra></extra>"))
  }
  interativo(layout_estat(p), rotulos)
}

grafico_barras_agrupadas <- function(rotulos, series, cores) {
  if (length(rotulos) == 0) return(grafico_vazio())
  x <- factor(rotulos, levels = rotulos)
  p <- plotly::plot_ly()
  for (nm in names(series)) {
    p <- plotly::add_trace(p, x = x, y = series[[nm]], type = "bar", name = nm, customdata = attr(rotulos, "meses"),
                           marker = list(color = cores[[nm]], opacity = opacidade_barras(rotulos)),
                           hovertemplate = paste0(nm, ": %{y}<extra></extra>"))
  }
  interativo(layout_estat(plotly::layout(p, barmode = "group")), rotulos)
}

grafico_barras_empilhadas <- function(rotulos, series, cores, formato = ".0%", formato_hover = "%{y:.0%}") {
  if (length(rotulos) == 0) return(grafico_vazio())
  x <- factor(rotulos, levels = rotulos)
  p <- plotly::plot_ly()
  for (nm in names(series)) {
    p <- plotly::add_trace(p, x = x, y = series[[nm]], type = "bar", name = nm, customdata = attr(rotulos, "meses"),
                           marker = list(color = cores[[nm]], opacity = opacidade_barras(rotulos)),
                           hovertemplate = paste0(nm, ": ", formato_hover, "<extra></extra>"))
  }
  interativo(layout_estat(plotly::layout(p, barmode = "stack"), y_formato = formato), rotulos)
}

grafico_linhas <- function(rotulos, series, cores, tracejado = character(), formato = "",
                           eixo2 = character(), y2 = NULL, formato_hover = "%{y}") {
  if (length(rotulos) == 0) return(grafico_vazio())
  x <- factor(rotulos, levels = rotulos)
  p <- plotly::plot_ly()
  for (nm in names(series)) {
    p <- plotly::add_trace(p, x = x, y = series[[nm]], type = "scatter", mode = "lines+markers", name = nm,
                           customdata = attr(rotulos, "meses"), yaxis = if (nm %in% eixo2) "y2" else "y",
                           line = list(color = cores[[nm]], width = 3, dash = if (nm %in% tracejado) "dash" else "solid"),
                           marker = list(color = cores[[nm]], size = 6),
                           hovertemplate = paste0(nm, ": ", formato_hover, "<extra></extra>"))
  }
  interativo(layout_estat(p, y_formato = formato, y2 = y2), rotulos)
}

# Funil em HTML (fica mais legivel que o funil do plotly).
funil_html <- function(etapas, valores) {
  topo <- max(valores[1], 1)
  tags$div(class = "funil", lapply(seq_along(etapas), function(i) {
    frac <- valores[i] / topo
    tags$div(class = "funil-linha",
      tags$span(class = "funil-rotulo", etapas[i]),
      tags$div(class = "funil-trilho",
        tags$div(class = paste("funil-barra", if (i == length(etapas)) "funil-final"),
                 style = sprintf("width:%.1f%%", max(42, 100 * frac)),
                 tags$strong(fmt_num(valores[i])),
                 tags$span(if (i == 1) "100%" else paste0(fmt_pct(frac), " do início · ",
                                                         fmt_pct(seguro_div(valores[i], valores[i - 1])), " da etapa anterior")))))
  }))
}
