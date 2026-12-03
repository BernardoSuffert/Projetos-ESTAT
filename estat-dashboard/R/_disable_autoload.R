# Este arquivo desliga o carregamento automatico da pasta R/ pelo Shiny.
# Sem ele, o Shiny le os arquivos de R/ ANTES do app.R ler o .Renviron, e o app
# fica preso no modo CSV (as edicoes nao vao para a planilha), mesmo com
# ESTAT_ARMAZENAMENTO=gsheets no .Renviron. Quem carrega R/ e o proprio app.R.
