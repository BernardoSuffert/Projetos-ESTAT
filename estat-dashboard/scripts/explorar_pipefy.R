# Mostra a estrutura dos pipes do Pipefy e confere se as regras de R/pipefy.R
# reconhecem as fases e os campos. Nao imprime dados de clientes.
# Rode a partir da pasta do app:  source("scripts/explorar_pipefy.R")

readRenviron(".Renviron")
source("R/config.R", encoding = "UTF-8")
source("R/pipefy.R", encoding = "UTF-8")
stopifnot("PIPEFY_TOKEN nao encontrado no .Renviron" = pipefy_ativo())

q <- "query($id: ID!) { pipe(id: $id) { name
  phases { name cards_count fields { label } }
  start_form_fields { label } } }"

for (chave in c("PIPEFY_PIPE_LEADS", "PIPEFY_PIPE_PROJETOS")) {
  p <- pipefy_consulta(q, list(id = Sys.getenv(chave)))$pipe
  cat("\n==============================\n", chave, ":", p$name, "\n")
  cat("\nFases (cards em cada uma):\n")
  for (f in p$phases) cat(sprintf("  - %s (%s)\n", f$name, f$cards_count))
  campos <- unique(c(vapply(p$start_form_fields, `[[`, "", "label"),
                     unlist(lapply(p$phases, function(f) vapply(f$fields, `[[`, "", "label")))))
  cat("\nCampos:\n"); cat(paste0("  - ", campos, collapse = "\n"), "\n")
}

cat("\n==============================\nO que o dashboard reconheceu:\n")
n <- pipefy_negocios(forcar = TRUE)
cat("\nNegocios:", nrow(n), "cards\n")
cat("  com data de diagnostico:", sum(!is.na(n$data_diagnostico)), "\n")
cat("  com data de proposta:   ", sum(!is.na(n$data_proposta)), "\n")
cat("  com data de fechamento: ", sum(!is.na(n$data_fechamento)), "\n")
cat("  com data de perda:      ", sum(!is.na(n$data_perda)), "\n")
p <- pipefy_projetos(forcar = TRUE)
cat("\nProjetos:", nrow(p), "cards\n")
print(table(encerramento = ifelse(p$tipo_encerramento == "", "em aberto", p$tipo_encerramento)))
cat("  com gerente:   ", sum(!is.na(p$gerente)), "\n")
cat("  com executores:", sum(!is.na(p$executores)), "\n")
cat("\nSe algum numero acima estiver zerado, ajuste PIPEFY_REGRAS em R/pipefy.R.\n")
