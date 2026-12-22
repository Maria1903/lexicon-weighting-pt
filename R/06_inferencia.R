source("config.R"); source("R/00_funcoes.R")
E <- readRDS(file.path(DIR_PROC, "escores.rds")); cp <- readRDS(file.path(DIR_PROC, "corpora.rds"))
PRINCIPAIS <- c("cobertura","intensidade","entropia","critic","concordancia","sbm","super_sbm","produto")
COMBINACOES <- c("media_rd","geometrica","min_rd")
set.seed(SEMENTE)
mcnemar_exato <- function(y, a, b) { n10 <- sum(a == y & b != y); n01 <- sum(a != y & b == y)
  c(n10 = n10, n01 = n01, p = if (n10 + n01) binom.test(n10, n10 + n01)$p.value else 1) }
rodar <- function(k) { source("config.R"); source("R/00_funcoes.R"); set.seed(SEMENTE + match(k, CORPORA))
 des <- cmp <- mcn <- lim <- tra <- list()
 for (g in CONFIGS) {
  Wt <- sapply(CORPORA, \(k) read_csv(file.path(DIR_TAB, sprintf("pesos_%s_%s.csv", k, g)), show_col_types = FALSE)$produto)
    o <- readRDS(file.path(DIR_PROC, sprintf("oof_%s_%s.rds", k, g))); y <- o$y; P <- o$pred
    # predicoes externas (TF-IDF, BERTimbau, LLM): entram automaticamente quando o arquivo existe
    ext <- list.files(DIR_PRED, paste0("^", k, "_.*\\.csv$"), full.names = TRUE)
    for (f in ext) { z <- read_csv(f, show_col_types = FALSE); stopifnot(setequal(z$id, seq_along(y)))
      P[[str_remove(tools::file_path_sans_ext(basename(f)), paste0("^", k, "_"))]] <- z$pred[match(seq_along(y), z$id)] }
    externos <- setdiff(names(P), names(o$pred))
    des[[paste(g, k)]] <- bind_rows(lapply(names(P), \(m) tibble(corpus = k, config = g, metodo = m, !!!metricas(y, P[[m]]))))
    par <- rbind(data.frame(fam = "vs_iguais", a = PRINCIPAIS, b = "iguais"),
      data.frame(fam = "combinacoes_vs_iguais", a = COMBINACOES, b = "iguais"),
      data.frame(fam = "produto_vs_outros", a = "produto", b = c("cobertura","intensidade","concordancia","super_sbm","votacao","trilex_adaptado")),
      data.frame(fam = "referencias_vs_iguais", a = c("oraculo", externos), b = "iguais"))
    for (i in seq_len(nrow(par))) { a <- P[[par$a[i]]]; b <- P[[par$b[i]]]; r <- cbind(corpus = k, config = g, par[i, ])
      cmp[[length(cmp) + 1]] <- cbind(r, boot_pareado(y, a, b), row.names = NULL)
      mcn[[length(mcn) + 1]] <- cbind(r, t(mcnemar_exato(y, a, b)), row.names = NULL) }
    for (l in GRADE_LIMIAR) for (m in c("iguais", "cobertura", "concordancia", "super_sbm", "produto"))
      lim[[length(lim) + 1]] <- tibble(corpus = k, config = g, limiar = l, metodo = m, !!!metricas(y, classificar(o$escore[, m], l)))
    S <- E[[k]][[g]]$S; nat <- S %*% Wt[, k]
    for (q in CORPORA) { s <- S %*% Wt[, q]
      tra[[length(tra) + 1]] <- tibble(teste = k, config = g, origem = q, !!!metricas(y, classificar(s)),
        concordancia_classe = mean(classificar(s) == classificar(nat)), correlacao = cor(s, nat)[1]) }
 }
 lapply(list(des = des, cmp = cmp, mcn = mcn, lim = lim, tra = tra), bind_rows)
}
cl <- parallel::makeCluster(length(CORPORA))
parallel::clusterExport(cl, c("E","PRINCIPAIS","COMBINACOES","mcnemar_exato"))
R <- parallel::parLapply(cl, CORPORA, rodar); parallel::stopCluster(cl)
for (v in c("des","cmp","mcn","lim","tra")) assign(v, bind_rows(lapply(R, `[[`, v)))
# efeito do pre-processamento: completa vs basica, mesmo metodo e mesmos documentos
pre <- bind_rows(lapply(CORPORA, \(k) { a <- readRDS(file.path(DIR_PROC, sprintf("oof_%s_completa.rds", k))); b <- readRDS(file.path(DIR_PROC, sprintf("oof_%s_basica.rds", k)))
  bind_rows(lapply(c("iguais", "produto"), \(m) cbind(corpus = k, metodo = m, boot_pareado(a$y, a$pred[[m]], b$pred[[m]])))) }))
holm <- function(d, by) d |> group_by(across(all_of(by))) |> mutate(p_holm = p.adjust(p, "holm")) |> ungroup()
sv <- function(x, n) write_csv(x, file.path(DIR_TAB, n))
sv(bind_rows(des), "desempenho.csv"); sv(holm(bind_rows(cmp), c("corpus","config","fam","metrica")), "bootstrap.csv")
sv(holm(bind_rows(mcn), c("corpus","config","fam")), "mcnemar.csv"); sv(bind_rows(lim), "limiares.csv")
sv(bind_rows(tra), "transferencia.csv"); sv(pre, "efeito_preprocessamento.csv")
for (t in c("ablacao", "pesos")) { f <- list.files(DIR_TAB, sprintf("^%s_(%s)_(completa|basica)\\.csv$", t, paste(CORPORA, collapse = "|")), full.names = TRUE)
  sv(bind_rows(lapply(f, read_csv, show_col_types = FALSE)), paste0(t, ".csv")) }
b <- filter(read_csv(file.path(DIR_TAB, "bootstrap.csv"), show_col_types = FALSE), config == "completa", fam %in% c("vs_iguais", "produto_vs_outros"))
print(as.data.frame(b |> transmute(corpus, a, b, metrica, d = round(diferenca, 4), li = round(ic_inf, 4), ls = round(ic_sup, 4), p = round(p_holm, 3))), row.names = FALSE)
