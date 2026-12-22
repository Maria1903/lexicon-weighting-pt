source("config.R"); source("R/00_funcoes.R")
bruto <- list(
  RePro = read_csv(ARQ$repro, show_col_types = FALSE) |>
    transmute(texto = str_squish(paste(coalesce(review_title, ""), coalesce(review_text, ""))),
              rotulo = c("['NEGATIVO']" = -1L, "['NEUTRO']" = 0L, "['POSITIVO']" = 1L)[polarity]),
  Olist = read_csv(ARQ$olist, show_col_types = FALSE) |>
    transmute(texto = str_squish(paste(coalesce(review_comment_title, ""), coalesce(review_comment_message, ""))),
              rotulo = c(-1L, -1L, 0L, 1L, 1L)[review_score]),
  TweetSentBR = nanoparquet::read_parquet(ARQ$tweet) |>
    transmute(texto = sentence, rotulo = c(Negative = -1L, Neutral = 0L, Positive = 1L)[label]))

aud <- list(); corpora <- list()
for (k in CORPORA) {
  x <- as_tibble(bruto[[k]]); n <- c(originais = nrow(x))
  x <- filter(x, !is.na(rotulo));                       n["sem_rotulo_ternario"] <- n[[1]] - nrow(x); a <- nrow(x)
  x$limpo <- limpar_texto(x$texto); x <- filter(x, limpo != ""); n["sem_texto"] <- a - nrow(x); a <- nrow(x)
  x <- x |> group_by(limpo) |> filter(n_distinct(rotulo) == 1) |> ungroup(); n["conflitantes"] <- a - nrow(x); a <- nrow(x)
  x <- distinct(x, limpo, .keep_all = TRUE);            n["duplicados"] <- a - nrow(x); a <- nrow(x)
  if (k == "Olist") {                                   # balanceamento depois da limpeza
    set.seed(SEMENTE); x <- x |> group_by(rotulo) |> slice_sample(n = min(table(x$rotulo))) |> ungroup()
  }
  n["fora_do_balanceamento"] <- a - nrow(x); n["final"] <- nrow(x)
  # folds estratificados, os mesmos para todos os metodos (inclusive BERTimbau e LLM)
  set.seed(SEMENTE)
  x <- x |> group_by(rotulo) |> mutate(fold = sample(rep_len(1:K_FOLDS, n()))) |> ungroup() |> mutate(id = row_number())
  corpora[[k]] <- select(x, id, texto, limpo, rotulo, fold)
  write_csv(select(x, id, fold, rotulo, texto), file.path(DIR_PROC, paste0(k, "_folds.csv")))
  nt <- str_count(x$limpo, "\\S+")
  aud[[k]] <- tibble(corpus = k, !!!n, neg = sum(x$rotulo == -1), neu = sum(x$rotulo == 0), pos = sum(x$rotulo == 1),
    tokens = sum(nt), vocabulario = n_distinct(unlist(str_split(x$limpo, " "))), media_tokens = mean(nt),
    mediana_tokens = median(nt), min_tokens = min(nt), max_tokens = max(nt), menos_de_5 = mean(nt < 5))
}
saveRDS(corpora, file.path(DIR_PROC, "corpora.rds"))
write_csv(bind_rows(aud), file.path(DIR_TAB, "corpora.csv")); print(t(bind_rows(aud)))
