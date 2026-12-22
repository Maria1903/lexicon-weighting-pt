# ---- texto ------------------------------------------------------------------
NEGADORES <- c("não", "nao", "nunca", "jamais", "nem", "sem")
ESCOPO_NEG <- 3L   # tokens afetados apos o negador; interrompido por pontuacao

limpar_texto <- function(x) {
  x |> str_to_lower(locale = "pt") |>
    str_replace_all("https?\\S+|www\\.\\S+", " ") |>
    str_replace_all("\\busername\\b|@\\w+", " ") |>
    str_replace_all("[^\\p{L}]+", " ") |> str_squish()
}

# Tokens alfabeticos + indicador de negacao (usa o texto bruto: a pontuacao delimita o escopo)
tokenizar <- function(id, texto) {
  x <- texto |> str_to_lower(locale = "pt") |>
    str_replace_all("https?\\S+|www\\.\\S+", " ") |>
    str_replace_all("\\busername\\b|@\\w+", " ")
  l <- stri_extract_all_regex(x, "\\p{L}+|[.,;:!?]", omit_no_match = TRUE)
  t <- tibble(id = rep(id, lengths(l)), tok = unlist(l))
  pont <- str_detect(t$tok, "^[.,;:!?]$")
  bloco <- cumsum(pont | c(TRUE, diff(t$id) != 0))
  pos <- seq_len(nrow(t))
  eh_neg <- t$tok %in% NEGADORES
  ult <- ave(ifelse(eh_neg, pos, 0L), bloco, FUN = cummax)
  ult_ant <- ifelse(eh_neg, 0L, ult)      # o proprio negador nao e invertido
  t$negado <- ult_ant > 0 & (pos - ult_ant) <= ESCOPO_NEG
  t[!pont, ]
}

# Casamento com flexao nominal: so tenta a forma reduzida quando a forma exata nao existe no lexico
REGRAS_FLEXAO <- list(c("ões$","ão"), c("ães$","ão"), c("ais$","al"), c("eis$","el"), c("ns$","m"),
                      c("es$",""), c("s$",""), c("as$","o"), c("a$","o"))
casar <- function(palavras, lex, flexao) {
  u <- unique(palavras); p <- lex$polarity[match(u, lex$word)]
  if (flexao) for (r in REGRAS_FLEXAO) {
    i <- which(is.na(p) & nchar(u) >= 5 & str_detect(u, r[1]))
    if (length(i)) p[i] <- lex$polarity[match(str_replace(u[i], r[1], r[2]), lex$word)]
  }
  p[match(palavras, u)]
}

# Matrizes documento x lexico de escore, cobertura e intensidade
pontuar <- function(tokens, n, lexicos, config) {
  comp <- config == "completa"; f <- factor(tokens$id, levels = seq_len(n))
  soma <- function(v) as.numeric(rowsum(v, f, reorder = TRUE)[, 1])
  nt <- tabulate(tokens$id, n); stopifnot(all(nt > 0))
  S <- C <- I <- matrix(0, n, length(lexicos), dimnames = list(NULL, names(lexicos)))
  for (j in names(lexicos)) {
    p <- casar(tokens$tok, lexicos[[j]], comp); ok <- !is.na(p); p[!ok] <- 0
    m <- soma(as.numeric(ok)); sinal <- if (comp) ifelse(tokens$negado, -1, 1) else 1
    d <- pmax(m, 1)
    S[, j] <- soma(p * sinal) / d; I[, j] <- soma(abs(p)) / d; C[, j] <- m / nt
  }
  list(S = S, C = C, I = I)
}
criterios <- function(E, idx = seq_len(nrow(E$S)))
  data.frame(lexico = colnames(E$S), dispersao = apply(E$S[idx, ], 2, sd),
             cobertura = colMeans(E$C[idx, ]), intensidade = colMeans(E$I[idx, ]), row.names = NULL)

# ---- DEA --------------------------------------------------------------------
# rho_orig = SBM (Tone 2001) da DMU original; delta = Super-SBM (Tone 2002);
# rho_proj = eficiencia SBM da projecao Super-SBM (usada na regra rho*delta)
ajustar_dea <- function(crit, remover = NULL) {
  X <- crit; for (v in c("dispersao","cobertura","intensidade")) X[[v]] <- pmax(X[[v]] / max(X[[v]]), 1e-6)
  saidas <- setdiff(c("cobertura", "intensidade"), remover)
  if ("dispersao" %in% remover) X$dispersao <- 1
  d <- deaR::make_deadata(X, dmus = "lexico", inputs = "dispersao", outputs = saidas)
  sb <- deaR::model_sbmeff(d, orientation = "no", rts = "vrs")
  su <- deaR::model_sbmsupereff(d, orientation = "no", rts = "vrs", compute_target = TRUE,
                                compute_rho = TRUE, silent = TRUE)
  g <- function(k) vapply(su$DMU, function(z) as.numeric(z[[k]])[1], 0)
  data.frame(lexico = crit$lexico, rho_orig = as.numeric(deaR::efficiencies(sb)),
             rho_proj = g("rho"), delta = g("delta"), row.names = NULL)
}

# ---- esquemas de ponderacao sem rotulos ----------------------------------------
norm1 <- function(x) x / sum(x)
pesos_sem_rotulo <- function(crit, S) {
  D <- ajustar_dea(crit); J <- nrow(crit)
  X <- as.matrix(crit[, c("dispersao","cobertura","intensidade")])
  # entropia: dispersao e criterio de custo -> inverso
  P <- cbind(1 / X[, 1], X[, 2], X[, 3]); P <- sweep(P, 2, colSums(P), "/")
  H <- -colSums(P * log(P)) / log(J); w_ent <- norm1(1 - H)
  # CRITIC (Diakoulaki et al., 1995)
  mm <- function(v) (v - min(v)) / (max(v) - min(v))
  Z <- cbind(1 - mm(X[, 1]), mm(X[, 2]), mm(X[, 3]))
  w_cri <- norm1(apply(Z, 2, sd) * colSums(1 - cor(Z)))
  # concordancia: correlacao media de cada lexico com os demais
  R <- cor(S); diag(R) <- NA
  L <- list(
    iguais       = rep(1, J),
    cobertura    = crit$cobertura,
    intensidade  = crit$intensidade,
    entropia     = as.numeric(P %*% w_ent),
    critic       = as.numeric(Z %*% w_cri),
    concordancia = pmax(rowMeans(R, na.rm = TRUE), 0),
    sbm          = D$rho_orig,
    super_sbm    = ifelse(D$rho_orig < 1 - 1e-6, D$rho_orig, D$delta),
    produto      = D$rho_proj * D$delta,
    media_rd     = (D$rho_proj + D$delta) / 2,
    geometrica   = sqrt(D$rho_proj * D$delta),
    min_rd       = pmin(D$rho_proj, D$delta))
  W <- sapply(L, norm1); rownames(W) <- crit$lexico; attr(W, "dea") <- D; W
}

# ---- classificacao, metricas e inferencia -----------------------------------------
classificar <- function(s, lim = LIMIAR) ifelse(s > lim, 1L, ifelse(s < -lim, -1L, 0L))
votar <- function(M) {                     # empates -> neutro
  v <- sapply(CLASSES, function(k) rowSums(M == k)); mx <- do.call(pmax, as.data.frame(v))
  ifelse(rowSums(v == mx) > 1, 0L, CLASSES[max.col(v, ties.method = "first")])
}
metricas_cm <- function(cm) {              # cm: real x previsto
  tp <- diag(cm); r <- rowSums(cm); p <- colSums(cm); n <- sum(cm)
  rec <- ifelse(r > 0, tp / r, 0); pre <- ifelse(p > 0, tp / p, 0)
  f1 <- ifelse(rec + pre > 0, 2 * rec * pre / (rec + pre), 0)
  den <- sqrt((n^2 - sum(p^2)) * (n^2 - sum(r^2)))
  c(acuracia = sum(tp) / n, acuracia_bal = mean(rec), macro_prec = mean(pre), macro_f1 = mean(f1),
    mcc = if (den > 0) (sum(tp) * n - sum(p * r)) / den else 0,
    rec_neg = rec[[1]], rec_neu = rec[[2]], rec_pos = rec[[3]])
}
metricas <- function(y, p) metricas_cm(table(factor(y, CLASSES), factor(p, CLASSES)))

# Bootstrap pareado exato por documentos: reamostrar n documentos equivale a uma multinomial
# sobre as 27 celulas (real, metodo A, metodo B).
boot_pareado <- function(y, a, b, B = B_BOOT) {
  cel <- array(table(factor(y, CLASSES), factor(a, CLASSES), factor(b, CLASSES)), c(3, 3, 3))
  k <- c("acuracia", "macro_f1", "mcc")
  dif <- function(z) metricas_cm(apply(z, c(1, 2), sum))[k] - metricas_cm(apply(z, c(1, 3), sum))[k]
  R <- rmultinom(B, sum(cel), as.numeric(cel))
  D <- apply(R, 2, function(v) dif(array(v, c(3, 3, 3)))); obs <- dif(cel)
  data.frame(metrica = k, diferenca = obs, ic_inf = apply(D, 1, quantile, .025),
             ic_sup = apply(D, 1, quantile, .975),
             p = pmin(1, 2 * (pmin(rowSums(D <= 0), rowSums(D >= 0)) + 1) / (B + 1)), row.names = NULL)
}
