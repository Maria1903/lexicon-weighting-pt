source("config.R"); suppressPackageStartupMessages({library(ggplot2); library(tidyr)})
le <- \(f) read_csv(file.path(DIR_TAB, f), show_col_types = FALSE)
DIR_TEX <- "resultados/tex"; dir.create(DIR_TEX, showWarnings = FALSE)
ROT <- c(iguais = "Equal weights", cobertura = "Coverage", intensidade = "Intensity", entropia = "Entropy", critic = "CRITIC",
  concordancia = "Agreement", sbm = "SBM", super_sbm = "Super-SBM", produto = "Product $\\rho^{*}\\delta$", votacao = "Majority voting",
  trilex_adaptado = "TriLex (adapted)", oraculo = "Label-tuned weights", tfidf_lr = "TF-IDF + LR", bertimbau = "BERTimbau (fine-tuned)", bertimbau_lr = "BERTimbau (frozen) + LR",
  llm_zeroshot = "Zero-shot LLM", media_rd = "Mean $(\\rho^{*}+\\delta)/2$", geometrica = "Geometric $\\sqrt{\\rho^{*}\\delta}$", min_rd = "Minimum")
rot <- \(x) ifelse(x %in% names(ROT), ROT[x], x); rfig <- \(x) str_replace(rot(x), " \\$.*", " rule")
TINTA <- "#1a1a1a"; CINZA <- "#6b6b6b"; COR <- c("#257de0", "#f47230", "#00b894")
tema <- theme_minimal(base_size = 9) + theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
  panel.grid.major.x = element_line(colour = "#e6e6e6", linewidth = .3), text = element_text(colour = TINTA), axis.text = element_text(colour = TINTA),
  strip.text = element_text(face = "bold", hjust = 0), legend.position = "top", legend.justification = "left", panel.spacing = unit(12, "pt"))
salvar <- \(p, n, w, h) { ggsave(file.path(DIR_FIG, paste0(n, ".pdf")), p, width = w, height = h); ggsave(file.path(DIR_FIG, paste0(n, ".png")), p, width = w, height = h, dpi = 200, bg = "white") }
fc <- \(x) factor(x, CORPORA)
bo <- le("bootstrap.csv"); de <- le("desempenho.csv"); pe <- le("pesos.csv"); cr <- le("criterios.csv")

# Fig. 2: pesos por esquema
ord <- pe |> filter(config == "completa") |> group_by(lexico) |> summarise(m = mean(produto)) |> arrange(m) |> pull(lexico)
f2 <- pe |> filter(config == "completa") |> select(corpus, lexico, concordancia, super_sbm, produto) |> pivot_longer(-(1:2)) |>
  mutate(lexico = factor(lexico, ord), name = factor(rfig(name), rfig(c("concordancia", "super_sbm", "produto"))))
salvar(ggplot(f2, aes(value, lexico, colour = name, shape = name)) + geom_vline(xintercept = 1 / length(ord), linetype = 2, colour = CINZA, linewidth = .4) +
  geom_point(size = 2.2, position = position_dodge(width = .55)) + facet_wrap(~fc(corpus)) + scale_colour_manual(values = COR) + labs(x = "Ensemble weight (dashed line: equal weights)", y = NULL, colour = NULL, shape = NULL) + tema, "fig_pesos", 6.6, 2.7)

# Fig. 3: diferenca de MCC em relacao a pesos iguais
f3 <- bo |> filter(config == "completa", fam == "vs_iguais", metrica == "mcc") |>
  mutate(met = factor(rfig(a), rev(rfig(c("cobertura","intensidade","entropia","critic","concordancia","sbm","super_sbm","produto")))), sig = ifelse(p_holm < .05, "Holm-adjusted p < 0.05", "Not significant"))
salvar(ggplot(f3, aes(diferenca, met)) + geom_vline(xintercept = 0, colour = CINZA, linewidth = .4) + geom_linerange(aes(xmin = ic_inf, xmax = ic_sup), colour = COR[1], linewidth = .7) +
  geom_point(aes(fill = sig), shape = 21, size = 2.4, colour = COR[1], stroke = .8) + scale_fill_manual(values = c(`Holm-adjusted p < 0.05` = COR[1], `Not significant` = "white")) +
  facet_wrap(~fc(corpus)) + labs(x = "MCC difference from equal weights (95% paired bootstrap CI)", y = NULL, fill = NULL) + tema, "fig_diferencas", 6.6, 3)

# Fig. 4: magnitude comparada das decisoes de projeto
ef <- bind_rows(bo |> filter(config == "completa", metrica == "mcc", b == "iguais", a %in% c("produto", "oraculo", "tfidf_lr", "bertimbau_lr", "bertimbau", "llm_zeroshot")) |>
    transmute(corpus, q = c(produto = "Label-free weights (product rule)", oraculo = "Label-tuned weights", tfidf_lr = "Supervised TF-IDF + LR", bertimbau = "Fine-tuned BERTimbau", bertimbau_lr = "Frozen BERTimbau + LR", llm_zeroshot = "Zero-shot LLM")[a], diferenca, ic_inf, ic_sup),
  le("efeito_preprocessamento.csv") |> filter(metodo == "iguais", metrica == "mcc") |> transmute(corpus, q = "Negation and inflection handling", diferenca, ic_inf, ic_sup))
niv <- c("Label-free weights (product rule)", "Label-tuned weights", "Negation and inflection handling", "Supervised TF-IDF + LR", "Zero-shot LLM", "Frozen BERTimbau + LR", "Fine-tuned BERTimbau")
salvar(ggplot(mutate(ef, q = factor(q, rev(niv))), aes(diferenca, q)) + geom_vline(xintercept = 0, colour = CINZA, linewidth = .4) + geom_linerange(aes(xmin = ic_inf, xmax = ic_sup), colour = COR[1], linewidth = .7) +
  geom_point(colour = COR[1], size = 2.2) + facet_wrap(~fc(corpus)) + scale_x_continuous(breaks = seq(0, 1, .1)) + labs(x = "MCC change relative to an equal-weight ensemble (95% CI)", y = NULL) + tema, "fig_magnitude", 6.6, 2.4)

# ---- tabelas LaTeX ----
n3 <- \(x) sub("^-", "$-$", sub("^(-?)0\\.", "\\1.", sub("^-0\\.000$", "0.000", formatC(x, digits = 3, format = "f"))))
tex <- \(l, arq) writeLines(l, file.path(DIR_TEX, arq), useBytes = TRUE)
corpo <- \(d) apply(d, 1, \(r) paste0(paste(trimws(r), collapse = " & "), " \\\\"))
blocos <- \(d) unlist(lapply(CORPORA, \(k) { x <- d[d$corpus == k, ]; x$corpus <- c(k, rep("", nrow(x) - 1)); c(corpo(as.matrix(x)), if (k != tail(CORPORA, 1)) "\\addlinespace") }))
met_ord <- c("iguais","cobertura","intensidade","entropia","critic","concordancia","sbm","super_sbm","produto","votacao","trilex_adaptado","oraculo","llm_zeroshot","tfidf_lr","bertimbau_lr","bertimbau")
desemp <- \(cfg, ms) { d <- de |> filter(config == cfg, metodo %in% ms) |> mutate(o = match(metodo, ms)) |> arrange(fc(corpus), o)
  semr <- !d$metodo %in% c("oraculo", "tfidf_lr", "bertimbau_lr", "bertimbau", "llm_zeroshot")
  v <- c("acuracia","acuracia_bal","macro_prec","macro_f1","mcc","rec_neu"); s <- sapply(v, \(j) n3(d[[j]]))
  for (k in CORPORA) for (j in head(v, 5)) { i <- which(d$corpus == k & semr); h <- i[s[i, j] == max(s[i, j])]; s[h, j] <- paste0("\\textbf{", s[h, j], "}") }
  data.frame(corpus = d$corpus, m = rot(d$metodo), s) }
tex(blocos(desemp("completa", met_ord)), "desempenho.tex")
tex(blocos(desemp("basica", met_ord[!met_ord %in% c("tfidf_lr","bertimbau_lr","bertimbau","llm_zeroshot")])), "desempenho_basica.tex")
tex(blocos(desemp("completa", names(readRDS(file.path(DIR_PROC, "lexicos.rds"))))), "lexicos_individuais.tex")
tex(blocos(cr |> filter(config == "completa") |> transmute(corpus, lexico, n3(dispersao), n3(cobertura), n3(intensidade), paste0(formatC(100 * sem_match, digits = 1, format = "f"), "\\%"))), "criterios.tex")
f2d <- \(x) formatC(x, digits = 2, format = "f")
tex(blocos(pe |> filter(config == "completa") |> arrange(fc(corpus), desc(produto)) |> transmute(corpus, lexico, n3(rho_orig), n3(rho_proj), f2d(delta), n3(cobertura), n3(concordancia), n3(super_sbm), n3(produto))), "pesos.tex")
pv <- \(p) ifelse(p < .001, "$<$.001", n3(p)); ic <- \(d) sprintf("%s [%s, %s]", n3(d$diferenca), n3(d$ic_inf), n3(d$ic_sup))
larg <- \(d) { d$cel <- ic(d); d |> select(corpus, a, b, metrica, cel, p_holm) |> pivot_wider(names_from = metrica, values_from = c(cel, p_holm)) }
x <- larg(filter(bo, config == "completa", fam == "vs_iguais")); tex(blocos(as.data.frame(transmute(x, corpus, rot(a), cel_acuracia, pv(p_holm_acuracia), cel_macro_f1, pv(p_holm_macro_f1), cel_mcc, pv(p_holm_mcc)))), "bootstrap.tex")
x <- larg(filter(bo, config == "completa", fam == "produto_vs_outros")); tex(blocos(as.data.frame(transmute(x, corpus, rot(b), cel_acuracia, pv(p_holm_acuracia), cel_macro_f1, pv(p_holm_macro_f1), cel_mcc, pv(p_holm_mcc)))), "produto_vs_outros.tex")
x <- le("mcnemar.csv") |> filter(config == "completa", fam == "vs_iguais"); tex(blocos(as.data.frame(transmute(x, corpus, rot(a), n10, n01, pv(p_holm)))), "mcnemar.tex")
x <- le("ablacao.csv") |> filter(config == "completa") |> pivot_wider(id_cols = c(corpus, removido), names_from = regra, values_from = c(acuracia, macro_f1, mcc)) |> arrange(fc(corpus), match(removido, c("nenhum","dispersao","cobertura","intensidade"))) |>
  transmute(corpus, c(nenhum = "None", dispersao = "Dispersion", cobertura = "Coverage", intensidade = "Intensity")[removido], n3(acuracia_super_sbm), n3(macro_f1_super_sbm), n3(mcc_super_sbm), n3(acuracia_produto), n3(macro_f1_produto), n3(mcc_produto)); tex(blocos(as.data.frame(x)), "ablacao.tex")
x <- le("transferencia.csv") |> filter(config == "completa") |> transmute(corpus = teste, origem, n3(acuracia), n3(macro_f1), n3(mcc), paste0(formatC(100 * concordancia_classe, digits = 1, format = "f"), "\\%"), formatC(correlacao, digits = 4, format = "f")); tex(blocos(as.data.frame(x)), "transferencia.tex")
x <- le("limiares.csv") |> filter(config == "completa", metodo %in% c("iguais", "produto")) |> pivot_wider(id_cols = c(corpus, limiar), names_from = metodo, values_from = c(macro_f1, mcc, rec_neu)) |>
  transmute(corpus, n3(limiar), n3(macro_f1_iguais), n3(macro_f1_produto), n3(mcc_iguais), n3(mcc_produto), n3(rec_neu_iguais), n3(rec_neu_produto)); tex(blocos(as.data.frame(x)), "limiares.tex")
x <- de |> filter(config == "completa", metodo %in% c("produto", "media_rd", "geometrica", "min_rd")) |> transmute(corpus, rot(metodo), n3(acuracia), n3(macro_f1), n3(mcc)); tex(blocos(as.data.frame(x)), "combinacoes.tex")
cat("figuras e tabelas geradas\n")
