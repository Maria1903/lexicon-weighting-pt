source("config.R"); source("R/00_funcoes.R")
lex <- readRDS(file.path(DIR_PROC, "lexicos.rds")); cp <- readRDS(file.path(DIR_PROC, "corpora.rds"))
E <- list(); cr <- list()
for (k in CORPORA) { tk <- tokenizar(cp[[k]]$id, cp[[k]]$texto)
  for (g in CONFIGS) { E[[k]][[g]] <- pontuar(tk, nrow(cp[[k]]), lex, g)
    cr[[paste(k, g)]] <- cbind(corpus = k, config = g, criterios(E[[k]][[g]]),
      sem_match = colMeans(E[[k]][[g]]$C == 0), sem_nenhum = mean(rowSums(E[[k]][[g]]$C) == 0)) }
  cat(k, "tokens negados:", round(mean(tk$negado), 3), "\n") }
saveRDS(E, file.path(DIR_PROC, "escores.rds"))
cr <- bind_rows(cr); rownames(cr) <- NULL; write_csv(cr, file.path(DIR_TAB, "criterios.csv")); print(cr, digits = 3)
