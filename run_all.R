# Reproduz todo o estudo a partir dos dados brutos. Uso (na raiz do repositorio): Rscript run_all.R
source("config.R")
rs <- file.path(R.home("bin"), "Rscript")
rodar <- \(...) if (system2(rs, c(...)) != 0) stop("Falhou: ", paste(..., collapse = " "))
rodar("testes/validar_dea.R")
for (s in c("01_preparar_lexicos", "02_preparar_corpora", "03_escores")) rodar(sprintf("R/%s.R", s))
cl <- parallel::makeCluster(min(3L, parallel::detectCores() - 1L))
st <- parallel::clusterApplyLB(cl, c(outer(c("R/04_avaliar.R", "R/05_tfidf_logistica.R"), CORPORA, paste)), \(a, rs) system2(rs, strsplit(a, " ")[[1]], stdout = FALSE), rs = rs)
parallel::stopCluster(cl); stopifnot(all(unlist(st) == 0))
# Opcionais, antes da etapa 06: python/bertimbau_cv.py e R/08_llm_zeroshot.R
rodar("R/06_inferencia.R"); rodar("R/07_figuras_tabelas.R")
writeLines(capture.output({for (p in c("deaR","glmnet","text2vec","lexiconPT","nanoparquet","dplyr","tidyr","readr","stringr","stringi","ggplot2")) cat(p, as.character(packageVersion(p)), "\n"); cat(R.version.string, "\n")}), "resultados/versoes.txt")
