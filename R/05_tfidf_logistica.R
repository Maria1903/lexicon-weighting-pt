# Uso: Rscript R/05_tfidf_logistica.R corpus -- linha de base supervisionada, mesmos folds
source("config.R"); suppressPackageStartupMessages({library(text2vec); library(glmnet)})
source("R/00_funcoes.R")
cp <- readRDS(file.path(DIR_PROC, "corpora.rds"))
for (k in if (length(a <- commandArgs(TRUE))) a else CORPORA) { x <- cp[[k]]; p <- integer(nrow(x))
  for (f in 1:K_FOLDS) { tr <- x$fold != f; it <- \(i) itoken(x$limpo[i], tokenizer = space_tokenizer, progressbar = FALSE)
    v <- vocab_vectorizer(prune_vocabulary(create_vocabulary(it(tr), c(1L, 2L)), doc_count_min = 3))
    tf <- TfIdf$new(sublinear_tf = TRUE); A <- fit_transform(create_dtm(it(tr), v), tf); B <- transform(create_dtm(it(!tr), v), tf)
    # penalidade escolhida em 15% do proprio treino
    set.seed(SEMENTE + f); y <- factor(x$rotulo[tr], CLASSES); va <- runif(nrow(A)) < .15
    lam <- 10^seq(-1, -4, length.out = 10)
    fit <- \(X, y) glmnet(X, y, family = "multinomial", alpha = 0, lambda = lam, standardize = FALSE, thresh = 1e-5)
    m <- fit(A[!va, ], y[!va]); q <- predict(m, A[va, ], type = "class")
    b <- which.max(apply(q, 2, \(z) metricas(as.integer(as.character(y[va])), as.integer(z))["macro_f1"]))
    p[!tr] <- as.integer(predict(fit(A, y), B, type = "class")[, b]) }
  write_csv(tibble(id = x$id, pred = p), file.path(DIR_PRED, sprintf("%s_tfidf_lr.csv", k)))
  cat(k, "TF-IDF + LR:", round(metricas(x$rotulo, p), 3), "\n") }
