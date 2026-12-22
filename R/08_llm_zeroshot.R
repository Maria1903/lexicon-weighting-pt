# LLM zero-shot local via Ollama (https://ollama.com). Nenhum texto sai do computador.
# Antes: ollama pull qwen2.5:7b-instruct
# Uso:   Rscript R/08_llm_zeroshot.R RePro qwen2.5:7b-instruct
# Retoma do ponto em que parou. Ao final, rode R/06_inferencia.R e R/07_figuras_tabelas.R
source("config.R"); library(httr2)
a <- commandArgs(TRUE); k <- a[1]; modelo <- if (length(a) > 1) a[2] else "qwen2.5:7b-instruct"
stopifnot(k %in% CORPORA)
x <- readRDS(file.path(DIR_PROC, "corpora.rds"))[[k]]
parcial <- file.path(DIR_PROC, sprintf("llm_parcial_%s.csv", k)); final <- file.path(DIR_PRED, sprintf("%s_llm_zeroshot.csv", k))
feitos <- if (file.exists(parcial)) read_csv(parcial, show_col_types = FALSE) else tibble(id = integer(), pred = integer(), valido = logical())
SISTEMA <- paste("Classifique o sentimento do texto em portugues brasileiro.",
                 "Responda somente com uma palavra: negativo, neutro ou positivo.")
perguntar <- function(txt) request("http://localhost:11434/api/chat") |>
  req_body_json(list(model = modelo, stream = FALSE, options = list(temperature = 0, seed = SEMENTE, num_predict = 5L),
    messages = list(list(role = "system", content = SISTEMA), list(role = "user", content = txt)))) |>
  req_timeout(120) |> req_retry(max_tries = 3) |> req_perform() |> resp_body_json() |> (\(r) r$message$content)()
for (i in setdiff(x$id, feitos$id)) {
  r <- str_to_lower(perguntar(x$texto[i])); ok <- str_extract(r, "negativ|neutr|positiv")
  # resposta invalida conta como neutra e fica registrada
  l <- tibble(id = i, pred = if (is.na(ok)) 0L else c(negativ = -1L, neutr = 0L, positiv = 1L)[[ok]], valido = !is.na(ok))
  write_csv(l, parcial, append = file.exists(parcial)); if (i %% 100 == 0) cat(k, i, "/", nrow(x), "\n")
}
z <- read_csv(parcial, show_col_types = FALSE) |> arrange(id); stopifnot(nrow(z) == nrow(x))
write_csv(select(z, id, pred), final); cat("Respostas invalidas:", sum(!z$valido), "\n")
