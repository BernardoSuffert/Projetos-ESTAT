# Leva para a planilha Painel ESTAT · Bases o que foi gravado nos CSVs locais
# (data/demandas.csv, data/planos.csv, data/sugestoes.csv) enquanto o app estava
# sem acesso a planilha. Rode no RStudio, a partir da pasta do app:
#
#   source("scripts/enviar_csv_para_planilha.R")
#
# Regras:
#   - So acrescenta linhas cujo id ainda nao existe na planilha (nao apaga nem
#     sobrescreve nada que ja esteja la).
#   - Ignora as demandas de exemplo que vieram com o app ("Demanda exemplo ...").
#   - Planos: acrescenta os planos novos e atualiza os que foram editados no app
#     (mesmo id com nome, diretoria, meta, prazo ou situacao diferentes).

if (file.exists(".Renviron")) readRenviron(".Renviron")
Sys.setenv(ESTAT_ARMAZENAMENTO = "gsheets")
suppressMessages(for (a in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(a, encoding = "UTF-8"))
if (ARMAZENAMENTO != "gsheets") stop("A planilha continua sem acesso: ", ARMAZENAMENTO_INFO$motivo)

local_csv <- function(nome) {
  caminho <- file.path("data", paste0(nome, ".csv"))
  if (!file.exists(caminho)) return(NULL)
  df <- as.data.frame(readr::read_csv(caminho, col_types = readr::cols(.default = "c"), show_col_types = FALSE))
  df[is.na(df)] <- ""
  df
}

alinhar <- function(df, colunas) {
  for (cl in setdiff(colunas, names(df))) df[[cl]] <- ""
  df[, colunas, drop = FALSE]
}

# Demandas ---------------------------------------------------------------------
loc <- local_csv("demandas")
if (!is.null(loc)) {
  loc <- loc[!grepl("^Demanda exemplo", loc$nome), ]
  web <- ler_tabela("demandas"); web[is.na(web)] <- ""
  novas <- loc[!loc$id %in% web$id, ]
  if (nrow(novas)) {
    # Ids da planilha continuam unicos: renumera as novas depois do maior id existente.
    base <- suppressWarnings(max(c(0, as.integer(web$id)), na.rm = TRUE))
    novas$id <- as.character(base + seq_len(nrow(novas)))
    salvar_tabela("demandas", rbind(alinhar(web, COLUNAS_DEMANDAS), alinhar(novas, COLUNAS_DEMANDAS)))
  }
  cat("Demandas enviadas para a planilha:", nrow(novas), "\n")
}

# Planos -----------------------------------------------------------------------
loc <- local_csv("planos")
if (!is.null(loc)) {
  web <- ler_tabela("planos"); web[is.na(web)] <- ""
  colunas <- union(names(web), names(loc))
  web <- alinhar(web, colunas); loc <- alinhar(loc, colunas)
  editaveis <- c("objetivo_id", "nome", "diretoria", "meta_pe", "prazo_pe", "situacao")
  atualizados <- 0
  for (i in which(loc$id %in% web$id)) {
    k <- which(web$id == loc$id[i])
    if (any(web[k, editaveis] != loc[i, editaveis])) { web[k, editaveis] <- loc[i, editaveis]; atualizados <- atualizados + 1 }
  }
  novos <- loc[!loc$id %in% web$id, ]
  if (nrow(novos) || atualizados) {
    pl <- rbind(web, novos)
    pl <- pl[order(as.integer(pl$objetivo_id), suppressWarnings(as.integer(sub("^[^.]*\\.", "", pl$id)))), ]
    salvar_tabela("planos", pl)
  }
  cat("Planos novos:", nrow(novos), "· planos atualizados:", atualizados, "\n")
}

# Sugestoes --------------------------------------------------------------------
loc <- local_csv("sugestoes")
if (!is.null(loc) && nrow(loc)) {
  web <- ler_tabela("sugestoes"); web[is.na(web)] <- ""
  chave <- function(d) paste(d$data, d$nome, d$indicador)
  novas <- loc[!chave(loc) %in% chave(web), ]
  if (nrow(novas)) salvar_tabela("sugestoes", rbind(alinhar(web, names(web)), alinhar(novas, names(web))))
  cat("Sugestões enviadas:", nrow(novas), "\n")
}
