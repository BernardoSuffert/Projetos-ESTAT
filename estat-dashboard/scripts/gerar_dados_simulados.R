# Gera os arquivos de dados SIMULADOS em data/.
# Serve para o app funcionar enquanto as fontes reais nao estao ligadas
# e para mostrar o formato (colunas) que cada fonte precisa ter.
# Rode a partir da pasta do app:  Rscript scripts/gerar_dados_simulados.R
# ATENCAO: sobrescreve os CSVs simulados (nao toca em vendas_planilha, demandas,
# objetivos, planos, premissas, portal_bj e metas, que sao dados reais/editaveis).

set.seed(2026)
dir.create("data", showWarnings = FALSE)
ano <- 2026
hoje <- as.Date("2026-11-06")
datas_ano <- seq(as.Date(paste0(ano, "-01-01")), hoje, by = "day")
dias_uteis <- datas_ano[!format(datas_ano, "%u") %in% c("6", "7")]

nomes <- c("Ana", "Bruno", "Carla", "Diego", "Elisa", "Felipe", "Gabi", "Hugo",
           "Isa", "Joao", "Karen", "Lucas", "Maria", "Nicolas", "Olivia", "Pedro",
           "Rafa", "Sofia", "Thiago", "Vitor", "Laura", "Breno", "Davi", "Renan")
gerentes <- nomes[1:8]

# ---- Pipefy de Negocios: um card por lead que chegou a diagnostico ----------
n_neg <- 120
diag <- sort(sample(dias_uteis, n_neg, replace = TRUE))
tem_prop <- runif(n_neg) < 0.65
prop <- ifelse(tem_prop, diag + sample(3:15, n_neg, TRUE), NA)
fechou <- tem_prop & runif(n_neg) < 0.6
fech <- ifelse(fechou, prop + sample(2:20, n_neg, TRUE), NA)
prop <- as.Date(prop, origin = "1970-01-01"); fech <- as.Date(fech, origin = "1970-01-01")
prop[!is.na(prop) & prop > hoje] <- NA
fech[!is.na(fech) & (fech > hoje | is.na(prop))] <- NA
fase <- ifelse(!is.na(fech), "Fechado", ifelse(!is.na(prop), "Proposta", "Diagnóstico"))
criacao <- diag - sample(1:10, n_neg, TRUE)
# Parte dos leads nunca chega ao diagnostico (so os que nao avancaram depois).
sem_diag <- is.na(prop) & runif(n_neg) < 0.55
diag_final <- diag; diag_final[sem_diag] <- NA
fase[sem_diag] <- "Primeiro contato"
perda <- ifelse(is.na(fech) & runif(n_neg) < 0.6, as.character(criacao + sample(10:40, n_neg, TRUE)), NA)
perda[!is.na(perda) & as.Date(perda) > hoje] <- NA
negocios <- data.frame(
  card_id = sprintf("N%03d", seq_len(n_neg)),
  cliente = sprintf("Cliente %03d", seq_len(n_neg)),
  data_criacao = criacao,
  data_diagnostico = diag_final, data_proposta = prop, data_fechamento = fech,
  data_perda = perda,
  fase_atual = fase,
  responsavel = sample(c("Ana Ribeiro", "Bruno Teixeira", "Carla Moura", "Diego Fontes",
                         "Elisa Prado", "Fábio Nunes"), n_neg, TRUE)
)
readr::write_csv(negocios, "data/pipefy_negocios.csv", na = "")

# ---- Vendas: os projetos simulados partem dos negocios fechados --------------
# (a planilha de vendas real fica em data/vendas_planilha.csv)
vend <- negocios[!is.na(negocios$data_fechamento), ]
vendas <- data.frame(data = vend$data_fechamento)

# ---- Pipefy de Projetos: um card por projeto ---------------------------------
n_proj <- nrow(vendas) + 6
inicio <- sort(c(vendas$data + sample(2:10, nrow(vendas), TRUE),
                 sample(dias_uteis[dias_uteis < as.Date("2026-02-01")], 6)))
inicio[inicio > hoje] <- hoje
dur <- sample(25:90, n_proj, TRUE)
fim <- inicio + dur
encer <- ifelse(fim <= hoje, ifelse(runif(n_proj) < 0.06, sample(c("cancelado", "rescisao"), n_proj, TRUE), "concluido"), "")
fim[encer == ""] <- NA
proj <- data.frame(
  card_id = sprintf("P%03d", seq_len(n_proj)),
  projeto = sprintf("Projeto %03d", seq_len(n_proj)),
  data_inicio = inicio,
  data_encerramento = fim,
  tipo_encerramento = encer,
  gerente = sample(gerentes, n_proj, TRUE),
  executores = vapply(seq_len(n_proj), function(i) paste(sample(nomes[9:24], sample(2:4, 1)), collapse = "; "), ""),
  fase_atual = ifelse(encer == "", "Em execução", ifelse(encer == "concluido", "Concluído", "Encerrado"))
)
readr::write_csv(proj, "data/pipefy_projetos.csv", na = "")

# ---- Qualidade (CSAT e NPS) por projeto concluido: DADOS A ENVIAR ------------
concl <- proj[proj$tipo_encerramento == "concluido", ]
resp <- concl[runif(nrow(concl)) < 0.8, ]
qualidade <- data.frame(
  card_id = resp$card_id,
  data_resposta = resp$data_encerramento + sample(1:10, nrow(resp), TRUE),
  csat = sample(3:5, nrow(resp), TRUE, prob = c(0.1, 0.4, 0.5)),
  nps = sample(6:10, nrow(resp), TRUE, prob = c(0.05, 0.1, 0.2, 0.3, 0.35))
)
qualidade$data_resposta[qualidade$data_resposta > hoje] <- hoje
readr::write_csv(qualidade, "data/projetos_qualidade.csv")

# ---- Gestao: clima e diversidade por mes: DADOS A ENVIAR ---------------------
meses <- seq(as.Date(paste0(ano, "-01-01")), as.Date(format(hoje, "%Y-%m-01")), by = "month")
readr::write_csv(data.frame(mes = meses, nota_clima = round(runif(length(meses), 7.3, 8.9), 2)),
                 "data/gestao_clima.csv")
readr::write_csv(data.frame(mes = meses, membros_diversidade = pmin(18, 10 + cumsum(sample(0:1, length(meses), TRUE))), meta = 18),
                 "data/gestao_diversidade.csv")

cat("Dados simulados gerados em data/\n")
