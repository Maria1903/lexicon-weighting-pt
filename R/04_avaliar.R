# Uso: Rscript R/04_avaliar.R [corpus]   -- validacao cruzada; pesos estimados sem rotulos no treino
source("config.R"); source("R/00_funcoes.R")
arg <- commandArgs(TRUE); alvo <- if (length(arg)) arg else CORPORA
cp <- readRDS(file.path(DIR_PROC, "corpora.rds")); E <- readRDS(file.path(DIR_PROC, "escores.rds"))
simplex <- function(J, passo = .1) { m <- round(1 / passo)
  g <- as.matrix(expand.grid(rep(list(0:m), J - 1))); g <- g[rowSums(g) <= m, , drop = FALSE]
  t(cbind(g, m - rowSums(g)) / m) }

# Teto supervisionado: pesos no simplex que maximizam macro-F1 nos rotulos de TREINO
oraculo <- function(S, y, G) {
  P <- S %*% G; pos <- P > LIMIAR; neg <- P < -LIMIAR
  f <- function(M, k) { tp <- colSums(M[y == k, , drop = FALSE]); 2 * tp / (colSums(M) + sum(y == k)) }
  G[, which.max(f(neg, -1) + f(!pos & !neg, 0) + f(pos, 1))]
}
# Adaptacao de TriLex (Alharbi et al., 2025): min-max por lexico, unanimidade, senao soma ponderada e
# cortes 0,4/0,5 do artigo. Pesos iguais, pois os originais foram ajustados com rotulos em ingles.
trilex <- function(Str, Ste) {
  lo <- apply(Str, 2, min); hi <- apply(Str, 2, max)
  N <- pmin(pmax(sweep(sweep(Ste, 2, lo), 2, hi - lo, "/"), 0), 1); cs <- rowMeans(N)
  M <- classificar(Ste); un <- rowSums(M == M[, 1]) == ncol(M)
  ifelse(un, M[, 1], ifelse(cs < .4, -1L, ifelse(cs < .5, 0L, 1L)))
}
for (k in alvo) for (g in CONFIGS) {
  y <- cp[[k]]$rotulo; fd <- cp[[k]]$fold; S <- E[[k]][[g]]$S; G <- simplex(ncol(S)); esc <- NULL; W <- list()
  pred <- list()
  for (f in 1:K_FOLDS) { tr <- which(fd != f); te <- which(fd == f)
    w <- pesos_sem_rotulo(criterios(E[[k]][[g]], tr), S[tr, ])
    w <- cbind(w, oraculo = oraculo(S[tr, ], y[tr], G))
    if (is.null(esc)) esc <- matrix(NA_real_, length(y), ncol(w), dimnames = list(NULL, colnames(w)))
    esc[te, ] <- S[te, ] %*% w; pred$trilex_adaptado[te] <- trilex(S[tr, ], S[te, ])
    W[[f]] <- cbind(corpus = k, config = g, fold = f, lexico = colnames(S), as.data.frame(w)) }
  P <- cbind(as.data.frame(lapply(as.data.frame(esc), classificar)), trilex_adaptado = pred$trilex_adaptado,
             votacao = votar(classificar(S)), setNames(as.data.frame(classificar(S)), colnames(S)))
  saveRDS(list(y = y, fold = fd, pred = P, escore = esc), file.path(DIR_PROC, sprintf("oof_%s_%s.rds", k, g)))
  write_csv(bind_rows(W), file.path(DIR_TAB, sprintf("pesos_folds_%s_%s.csv", k, g)))
  # corpus inteiro: pesos, componentes DEA e ablacao de criterios
  cr <- criterios(E[[k]][[g]]); w <- pesos_sem_rotulo(cr, S)
  write_csv(cbind(corpus = k, config = g, attr(w, "dea"), as.data.frame(w)), file.path(DIR_TAB, sprintf("pesos_%s_%s.csv", k, g)))
  ab <- bind_rows(lapply(c("nenhum", "dispersao", "cobertura", "intensidade"), \(r) {
    D <- ajustar_dea(cr, if (r == "nenhum") NULL else r)
    q <- list(super_sbm = ifelse(D$rho_orig < 1 - 1e-6, D$rho_orig, D$delta), produto = D$rho_proj * D$delta)
    bind_rows(lapply(names(q), \(z) tibble(corpus = k, config = g, removido = r, regra = z,
      !!!metricas(y, classificar(S %*% norm1(q[[z]]))))))}))
  write_csv(ab, file.path(DIR_TAB, sprintf("ablacao_%s_%s.csv", k, g)))
  cat("\n", k, g, "\n"); print(round(t(sapply(P, metricas, y = y))[, 1:5], 3))
}
