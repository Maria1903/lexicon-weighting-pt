# Label-free weighting of Portuguese sentiment lexicons

Code and aggregated results for *When Does Label-Free Weighting Beat Equal Weights? A Controlled Comparison for Portuguese Sentiment Lexicons*.

Five lexicons are combined under eight label-free weighting schemes (coverage, intensity, entropy, CRITIC, agreement, SBM, Super-SBM, and a DEA product rule) and evaluated on RePro, Olist, and TweetSentBR with shared five-fold cross-validation.

## Structure

| Path | Content |
|---|---|
| `config.R` | Paths and constants (seed, folds, threshold) |
| `R/00_funcoes.R` | Tokenization, negation, inflection, DEA, weighting schemes, metrics, bootstrap |
| `R/01`--`R/03` | Lexicons, corpora and folds, document scores and criteria |
| `R/04_avaliar.R` | Cross-validated label-free schemes, voting, adapted TriLex, label-tuned weights, ablation |
| `R/05_tfidf_logistica.R` | Supervised TF-IDF + logistic regression |
| `R/06_inferencia.R` | Paired bootstrap, McNemar, Holm, thresholds, transfer |
| `R/07_figuras_tabelas.R` | Figures and LaTeX tables of the article |
| `R/08_llm_zeroshot.R` | Optional: local zero-shot LLM through Ollama |
| `R/09_bertimbau.R` | Optional: BERTimbau through reticulate, frozen (CPU) or fine-tuned (GPU), same folds |
| `testes/validar_dea.R` | Checks of the DEA components, metrics, negation, and inflection |
| `resultados/` | Aggregated tables, figures, and predictions (no text) |

## Data (not redistributed)

Set the environment variable `LEXPT_DADOS` to a folder containing:

| File | Source |
|---|---|
| `dados/RePro.csv` | https://github.com/lucasnil/repro |
| `olist_order_reviews_dataset.csv` | https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce |
| `lexicos/SentiLex-PT02.txt` | SentiLex-PT 02 (Silva, Carvalho & Sarmento, 2012) |
| `lexicos/Portuguese-NRC-EmoLex.txt` | NRC Word-Emotion Association Lexicon (request from its authors) |
| `lexicos/VADER.txt` | VADER (Hutto & Gilbert, 2014) in its Portuguese adaptation, [LeIA](https://github.com/rafjaa/LeIA) (Almeida, 2018), file `vader_lexicon_ptbr.txt` |
| `lexicos/ANEW.csv` | Subset of ANEW-Br (Kristensen et al., 2011) |

OpLexicon v3.0 comes from the R package `lexiconPT`. The public test partition of TweetSentBR goes to `dados/tweetsentbr/test.parquet` (https://huggingface.co/datasets/eduagarcia/tweetsentbr_fewshot).

More lexicons can be added as CSV files with columns `word,polarity` (polarity in [-1, 1]) in `dados/lexicos_extra/`; each file becomes a new decision-making unit.

## Reproduction

```r
install.packages(c("deaR", "glmnet", "text2vec", "lexiconPT", "nanoparquet", "dplyr", "tidyr",
                   "readr", "stringr", "stringi", "ggplot2", "httr2", "reticulate"))
```
```sh
Rscript run_all.R
```

Optional references, run after `R/02_preparar_corpora.R` and before `R/06_inferencia.R`:

```sh
Rscript R/09_bertimbau.R RePro congelado   # frozen encoder + logistic regression (CPU); also Olist, TweetSentBR
Rscript R/09_bertimbau.R RePro ajuste      # fine-tuning (GPU)
ollama pull qwen2.5:7b-instruct
Rscript R/08_llm_zeroshot.R RePro qwen2.5:7b-instruct
```

Their predictions are included in the tables automatically when present. Package versions are in `resultados/versoes.txt`.

## License

The code is released under the [MIT License](LICENSE). The corpora and lexicons are not included and remain under the terms of their authors.
