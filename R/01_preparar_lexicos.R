source("config.R"); source("R/00_funcoes.R")
fin <- function(w, p) tibble(word = str_to_lower(str_trim(w)), polarity = as.numeric(p)) |>
  filter(!is.na(word), word != "", !is.na(polarity)) |>
  group_by(word) |> summarise(polarity = mean(polarity), .groups = "drop") |>
  mutate(polarity = pmax(-1, pmin(1, polarity)))

e <- new.env(); data("oplexicon_v3.0", package = "lexiconPT", envir = e)
op <- fin(e$oplexicon_v3.0$term, e$oplexicon_v3.0$polarity)

ln <- read_lines(ARQ$sentilex)
se <- fin(str_remove(str_split_i(ln, ";", 1), "\\.PoS=.*"), str_match(ln, ";POL[^=;]*=(-?1|0)")[, 2])

va <- read.delim(ARQ$vader, header = FALSE, quote = "", fill = TRUE, fileEncoding = "UTF-8")
va <- va[!str_detect(str_trim(va[[1]]), "\\s"), ]; va <- fin(va[[1]], suppressWarnings(as.numeric(va[[2]])) / 4)

# O arquivo traz valencias divididas por 100 (ex.: 0.0258 = 2,58 na escala 1-9)
an <- read.csv(ARQ$anew, fileEncoding = "UTF-8"); an <- an[an$palavra != "ANEW", ]
an <- fin(an$palavra, (100 * suppressWarnings(as.numeric(an$valencia_media)) - 5) / 4)

nr <- read_tsv(ARQ$nrc, show_col_types = FALSE) |>
  transmute(word = str_to_lower(str_trim(`Portuguese Word`)), positive, negative) |>
  filter(!is.na(word), word != "") |> group_by(word) |>
  summarise(polarity = max(positive) - max(negative), .groups = "drop") |> filter(polarity != 0)

lexicos <- list(OpLexicon = op, `SentiLex-PT02` = se, `VADER-PT` = va, `ANEW-Br` = an, `NRC EmoLex-PT` = nr)

# Ampliacao opcional: qualquer CSV (word,polarity em [-1,1]) em dados/lexicos_extra vira nova DMU
for (f in list.files("dados/lexicos_extra", "\\.csv$", full.names = TRUE)) {
  z <- read_csv(f, show_col_types = FALSE); stopifnot(all(abs(z$polarity) <= 1))
  lexicos[[tools::file_path_sans_ext(basename(f))]] <- fin(z$word, z$polarity)
}
saveRDS(lexicos, file.path(DIR_PROC, "lexicos.rds"))
aud <- bind_rows(lapply(names(lexicos), \(j) with(lexicos[[j]], tibble(lexico = j, termos = length(word),
  unigramas = sum(!str_detect(word, "[^\\p{L}]")), minimo = min(polarity), maximo = max(polarity)))))
write_csv(aud, file.path(DIR_TAB, "lexicos.csv")); print(aud)

# Redundancia entre recursos: sobreposicao e concordancia de sinal
pr <- combn(names(lexicos), 2, simplify = FALSE)
sob <- bind_rows(lapply(pr, \(p) { m <- inner_join(lexicos[[p[1]]], lexicos[[p[2]]], by = "word")
  m <- filter(m, polarity.x != 0, polarity.y != 0)
  tibble(a = p[1], b = p[2], comuns = nrow(m), concordancia_sinal = mean(sign(m$polarity.x) == sign(m$polarity.y))) }))
write_csv(sob, file.path(DIR_TAB, "sobreposicao_lexicos.csv")); print(sob)
