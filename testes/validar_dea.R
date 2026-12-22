# Verifica ajustar_dea() contra os escores rho e delta da primeira versao do estudo
source("config.R"); source("R/00_funcoes.R")
ref <- list(RePro = c(1.5172777, 0.9667845, 1.1089515, 0.1739693, 1.2360211), Olist = c(1.4403506, 0.9604718, 1.1541665, 0.1697094, 1.3942552))
crt <- list(
 RePro = data.frame(lexico = c("OpLexicon","VADER-PT","NRC","SentiLex","ANEW"), dispersao = c(0.552062531616891,0.3208003863536766,0.7423854768974869,0.6947886316144287,0.25954280518540007),
   cobertura = c(0.16138510615005605,0.1329365433353549,0.12647643547577914,0.0852790245305582,0.01521820783805633), intensidade = c(0.6378143140824251,0.3703333308142112,0.8999373040752351,0.6777071326444367,0.13413409177986765)),
 Olist = data.frame(lexico = c("OpLexicon","NRC","VADER-PT","SentiLex","ANEW"), dispersao = c(0.561362508663517,0.7228390006870116,0.2981073005463409,0.6187924684617154,0.2138111512354557),
   cobertura = c(0.16089312425843086,0.1218834606094622,0.11143441614084229,0.06824300444443132,0.0129495906558614), intensidade = c(0.5321276550786019,0.7638414571044189,0.2695700295546746,0.4600449431557783,0.08478093414743523)))
for (k in names(crt)) { d <- ajustar_dea(crt[[k]]); print(d); g <- function(l, v) d[[v]][d$lexico == l]
  obt <- c(g("VADER-PT","delta"), g("OpLexicon","rho_proj"), g("OpLexicon","delta"), g("ANEW","rho_proj"), g("ANEW","delta"))
  stopifnot(max(abs(obt - ref[[k]])) < 1e-4) }
# metricas: caso conferivel a mao
m <- metricas(c(-1,-1,0,0,1,1), c(-1,0,0,0,1,-1)); stopifnot(abs(m["acuracia"] - 4/6) < 1e-12, abs(m["acuracia_bal"] - mean(c(.5,1,.5))) < 1e-12)
# negacao e flexao
t <- tokenizar(1:2, c("não gostei, produto bom", "produtos ruins e belas")); stopifnot(identical(t$negado, c(FALSE,TRUE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE)))
l <- tibble(word = c("ruim","belo"), polarity = c(-1,1)); stopifnot(identical(casar(c("ruins","belas","casa"), l, TRUE), c(-1,1,NA)))
cat("OK: todas as verificacoes passaram\n")
