# BERTimbau em R (via reticulate), nos MESMOS 5 folds dos demais metodos.
# Uso: Rscript R/09_bertimbau.R <corpus> <modo> [max_docs]
#   congelado: vetores do BERTimbau pre-treinado + regressao logistica (glmnet). Viavel em CPU.
#              Grava resultados/predicoes/<corpus>_bertimbau_lr.csv
#   ajuste:    ajuste fino do BERTimbau. Na pratica exige GPU (ex.: Google Colab com ambiente R).
#              Grava resultados/predicoes/<corpus>_bertimbau.csv ; retoma do ultimo fold concluido
# max_docs: teste rapido com poucos textos; nada e gravado em resultados/.
# Entrada: dados/processados/<corpus>_folds.csv (gerado por R/02_preparar_corpora.R)
library(reticulate); Sys.setenv(HF_HUB_DISABLE_SYMLINKS_WARNING = "1", TOKENIZERS_PARALLELISM = "true")
a <- commandArgs(TRUE); k <- a[1]; modo <- a[2]; teste <- length(a) > 2
stopifnot(k %in% c("RePro", "Olist", "TweetSentBR"), modo %in% c("congelado", "ajuste"))
SEMENTE <- 20260807L; MODELO <- "neuralmind/bert-base-portuguese-cased"
# mesmos pesos em safetensors (conversao oficial do Hugging Face, PR 5); o .bin original e um pickle antigo que o PyTorch recusa por seguranca
REVISAO <- "4a78cfbf83c9c97533dd6d6694ca4323029ff061"
EPOCAS <- 3L; TAXA <- 2e-5; LOTE <- 32L; MAX_LEN <- 128L

# Python: usa o de RETICULATE_PYTHON, se definido (Colab); senao o reticulate cria um ambiente proprio
if (!nzchar(Sys.getenv("RETICULATE_PYTHON"))) py_require(c("torch", "transformers", "numpy"), python_version = "3.12")
torch <- import("torch"); tf <- import("transformers")
gpu <- torch$cuda$is_available(); dev <- if (gpu) "cuda" else "cpu"; cat("Dispositivo:", dev, "\n")
if (!gpu && modo == "ajuste") cat("AVISO: sem GPU o ajuste fino e muito lento.\n")

d <- read.csv(file.path("dados/processados", paste0(k, "_folds.csv")), encoding = "UTF-8", na.strings = character())
if (teste) { set.seed(SEMENTE); d <- d[sort(sample(nrow(d), as.integer(a[3]))), ] }
tok <- tf$AutoTokenizer$from_pretrained(MODELO, revision = REVISAO, do_lower_case = FALSE)
lotes <- \(ix) split(ix, ceiling(seq_along(ix) / LOTE))
codificar <- \(ix) tok(as.list(d$texto[ix]), padding = TRUE, truncation = TRUE, max_length = MAX_LEN, return_tensors = "pt")$to(dev)
item <- \(e, n) py_get_item(e, n)
macro_f1 <- \(y, p) mean(sapply(c(-1L, 0L, 1L), \(cl) { den <- sum(y == cl) + sum(p == cl); if (den) 2 * sum(y == cl & p == cl) / den else 0 }))
pred <- rep(NA_integer_, nrow(d)); t0 <- Sys.time()

if (modo == "congelado") {
  library(glmnet)
  arq <- file.path("dados/processados", paste0("vetores_bertimbau_", k, ".rds"))
  if (!teste && file.exists(arq)) X <- readRDS(arq) else {
    m <- tf$AutoModel$from_pretrained(MODELO, revision = REVISAO, use_safetensors = TRUE)$to(dev); m$eval(); X <- matrix(NA_real_, nrow(d), 768)
    # textos ordenados por tamanho: menos preenchimento, mais velocidade
    L <- lotes(order(nchar(d$texto)))
    for (i in seq_along(L)) { e <- codificar(L[[i]])
      with(torch$no_grad(), { h <- m(input_ids = item(e, "input_ids"), attention_mask = item(e, "attention_mask"))$last_hidden_state
        w <- item(e, "attention_mask")$unsqueeze(-1L)$to(h$dtype)
        X[L[[i]], ] <- h$mul(w)$sum(1L)$div(w$sum(1L))$cpu()$numpy() })   # media dos tokens
      if (i %% 25 == 0) cat(k, "lote", i, "/", length(L), format(round(Sys.time() - t0, 1)), "\n") }
    stopifnot(!anyNA(X)); if (!teste) saveRDS(X, arq) }
  lam <- 10^seq(1, -3, length.out = 12)
  for (f in sort(unique(d$fold))) { tr <- d$fold != f; y <- factor(d$rotulo[tr]); A <- X[tr, ]
    set.seed(SEMENTE + f); va <- runif(nrow(A)) < .15          # penalidade escolhida so no treino
    fit <- \(X, y) glmnet(X, y, family = "multinomial", alpha = 0, lambda = lam, thresh = 1e-5)
    q <- predict(fit(A[!va, ], y[!va]), A[va, ], s = lam, type = "class")
    b <- which.max(apply(q, 2, \(z) macro_f1(as.integer(as.character(y[va])), as.integer(z))))
    pred[!tr] <- as.integer(predict(fit(A, y), X[!tr, , drop = FALSE], s = lam[b], type = "class"))
    cat(k, "fold", f, "macro-F1", round(macro_f1(d$rotulo[!tr], pred[!tr]), 3), "\n") }
} else {
  for (f in sort(unique(d$fold))) { parcial <- file.path("dados/processados", sprintf("bertimbau_parcial_%s_%d.csv", k, f)); te <- which(d$fold == f); tr <- which(d$fold != f)
    if (!teste && file.exists(parcial)) { z <- read.csv(parcial); stopifnot(identical(z$id, d$id[te])); pred[te] <- z$pred; next }
    set.seed(SEMENTE + f); torch$manual_seed(SEMENTE + f)
    m <- tf$AutoModelForSequenceClassification$from_pretrained(MODELO, revision = REVISAO, use_safetensors = TRUE, num_labels = 3L)$to(dev)
    opt <- torch$optim$AdamW(m$parameters(), lr = TAXA, weight_decay = .01)
    n <- as.integer(EPOCAS * ceiling(length(tr) / LOTE)); sch <- tf$get_linear_schedule_with_warmup(opt, n %/% 10L, n)
    m$train()
    for (ep in seq_len(EPOCAS)) for (j in lotes(sample(tr))) { e <- codificar(j)
      perda <- m(input_ids = item(e, "input_ids"), attention_mask = item(e, "attention_mask"), labels = torch$tensor(as.list(d$rotulo[j] + 1L))$to(dev))$loss
      perda$backward(); torch$nn$utils$clip_grad_norm_(m$parameters(), 1); opt$step(); sch$step(); opt$zero_grad() }
    m$eval()
    for (j in lotes(te)) { e <- codificar(j)
      with(torch$no_grad(), pred[j] <- as.integer(m(input_ids = item(e, "input_ids"), attention_mask = item(e, "attention_mask"))$logits$argmax(-1L)$cpu()$numpy()) - 1L) }
    if (!teste) write.csv(data.frame(id = d$id[te], pred = pred[te]), parcial, row.names = FALSE)
    cat(k, "fold", f, "macro-F1", round(macro_f1(d$rotulo[te], pred[te]), 3), format(round(Sys.time() - t0, 1)), "\n")
    rm(m, opt, sch); gc(); if (gpu) torch$cuda$empty_cache() }
}
stopifnot(!anyNA(pred)); cat(k, modo, "macro-F1 geral:", round(macro_f1(d$rotulo, pred), 3), " tempo:", format(round(Sys.time() - t0, 1)), "\n")
if (!teste) { dir.create("resultados/predicoes", recursive = TRUE, showWarnings = FALSE)
  write.csv(data.frame(id = d$id, pred = pred), sprintf("resultados/predicoes/%s_%s.csv", k, if (modo == "ajuste") "bertimbau" else "bertimbau_lr"), row.names = FALSE) }
