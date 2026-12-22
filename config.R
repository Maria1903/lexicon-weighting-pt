# config.R -- unico arquivo com caminhos e constantes. Execute tudo a partir da raiz do repositorio.
suppressPackageStartupMessages({library(dplyr); library(readr); library(stringr); library(stringi)})

# Pasta com os dados brutos e lexicos (nao distribuidos no repositorio; ver README)
DIR_BRUTO <- Sys.getenv("LEXPT_DADOS", unset = "../DEA_SENTIMENT")
ARQ <- list(
  repro    = file.path(DIR_BRUTO, "dados/RePro.csv"),
  olist    = file.path(DIR_BRUTO, "olist_order_reviews_dataset.csv"),
  tweet    = "dados/tweetsentbr/test.parquet",
  sentilex = file.path(DIR_BRUTO, "lexicos/SentiLex-PT02.txt"),
  vader    = file.path(DIR_BRUTO, "lexicos/VADER.txt"),
  anew     = file.path(DIR_BRUTO, "lexicos/ANEW.csv"),
  nrc      = file.path(DIR_BRUTO, "lexicos/Portuguese-NRC-EmoLex.txt")
)
DIR_PROC <- "dados/processados"; DIR_TAB <- "resultados/tabelas"
DIR_FIG  <- "resultados/figuras"; DIR_PRED <- "resultados/predicoes"
for (d in c(DIR_PROC, DIR_TAB, DIR_FIG, DIR_PRED)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

SEMENTE  <- 20260807L
K_FOLDS  <- 5L
LIMIAR   <- 0.05                          # fixado antes da analise, comum a todos os metodos
GRADE_LIMIAR <- c(0, .025, .05, .075, .10)
B_BOOT   <- 2000L
CORPORA  <- c("RePro", "Olist", "TweetSentBR")
CONFIGS  <- c("completa", "basica")       # completa = negacao + flexao; basica = unigrama exato
CLASSES  <- c(-1L, 0L, 1L)
