# ==============================================================================
# 01_text_mining.R
# Sentiment scoring laporan keberlanjutan (Bahasa Indonesia) memakai leksikon
# InSet, frekuensi kata aspirasional, dan perhitungan GW_Score.
#
# Input  : data/reports/*.pdf            (laporan keberlanjutan; tidak disertakan di repo)
#          data/lexicon/positive.tsv, negative.tsv   (InSet, Koto & Rahmaningtyas 2017)
#          data/proper/*.csv             (peringkat PROPER dari KLHK)
#          data/kata_aspirasional_tervalidasi.csv    (hasil validasi manual)
# Output : output/hasil_text_mining.csv
#          output/hasil_greenwashing_score.csv
#          output/fig_heatmap_gw_score.png
#
# Jalankan dari root repo (folder yang berisi R/ dan data/).
# ==============================================================================

source(file.path("R", "utils.R"))
check_packages(c("pdftools", "tidytext", "stopwords", "dplyr", "stringr",
                 "readr", "purrr", "tibble", "ggplot2", "scales"))

library(dplyr)
library(stringr)
library(readr)
library(purrr)
library(tibble)
library(tidytext)
library(ggplot2)

# ---- 0. Konfigurasi ----------------------------------------------------------
PDF_DIR        <- file.path("data", "reports")
LEXICON_DIR    <- file.path("data", "lexicon")
PROPER_DIR     <- file.path("data", "proper")
ASPIRASI_FILE  <- file.path("data", "kata_aspirasional_tervalidasi.csv")
OUT_DIR        <- "output"
TOP_N_KANDIDAT <- 150   # jumlah kandidat kata untuk validasi manual

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ---- 1. Import teks dari PDF -------------------------------------------------
# Nama file PDF menjadi doc_id, format: PT_<KODE>_<TAHUN>.pdf (contoh: PT_ADRO_2021.pdf)
pdf_files <- list.files(PDF_DIR, pattern = "\\.pdf$", full.names = TRUE, recursive = TRUE)
if (length(pdf_files) == 0) stop("Tidak ada file PDF di: ", PDF_DIR)

extract_pdf_text <- function(path) {
  paste(pdftools::pdf_text(path), collapse = " ")
}

reports <- tibble(
  doc_id = basename(pdf_files) |> str_remove("\\.pdf$"),
  text   = map_chr(pdf_files, extract_pdf_text)
)

# ---- 2. Preprocessing --------------------------------------------------------
reports_clean <- reports |>
  mutate(
    text_clean = text |>
      str_to_lower() |>
      str_replace_all("[[:punct:]]", " ") |>
      str_replace_all("[[:digit:]]", " ") |>
      str_squish()
  )

# ---- 3. Tokenisasi & penghapusan stopwords ----------------------------------
stopwords_id <- tibble(word = stopwords::stopwords("id", source = "stopwords-iso"))

tokens_clean <- reports_clean |>
  unnest_tokens(word, text_clean, token = "words") |>
  anti_join(stopwords_id, by = "word") |>
  filter(str_length(word) > 2)

doc_length <- tokens_clean |>
  count(doc_id, name = "total_kata")

# ---- 4. Sentiment scoring dengan leksikon InSet -----------------------------
# Mengasumsikan format InSet asli (baris pertama berupa header).
# Ubah skip = 1 menjadi skip = 0 jika file kamu tidak memiliki header.
lex_pos <- read_tsv(file.path(LEXICON_DIR, "positive.tsv"),
                    col_names = c("word", "weight"), skip = 1, show_col_types = FALSE)
lex_neg <- read_tsv(file.path(LEXICON_DIR, "negative.tsv"),
                    col_names = c("word", "weight"), skip = 1, show_col_types = FALSE)

lexicon_id <- bind_rows(lex_pos, lex_neg) |>
  distinct(word, .keep_all = TRUE)

sentiment_doc <- doc_length |>
  left_join(
    tokens_clean |>
      inner_join(lexicon_id, by = "word") |>
      group_by(doc_id) |>
      summarise(
        skor_total   = sum(weight),
        jml_kata_pos = sum(weight > 0),
        jml_kata_neg = sum(weight < 0),
        .groups      = "drop"
      ),
    by = "doc_id"
  ) |>
  mutate(
    across(c(skor_total, jml_kata_pos, jml_kata_neg), ~ replace_na(.x, 0)),
    skor_ternormalisasi = skor_total / total_kata,
    label_sentimen = case_when(
      skor_total > 0 ~ "Positif",
      skor_total < 0 ~ "Negatif",
      TRUE           ~ "Netral"
    )
  )

# ---- 5. Kata aspirasional: data-driven + validasi manual --------------------
# Tahap A (sekali): buat daftar kandidat dari frekuensi korpus.
# Tahap B (manual): isi kolom 'aspirasional' (TRUE/FALSE) di Excel, simpan sebagai
#                   ASPIRASI_FILE. File hasil validasi sudah disertakan di repo.
if (!file.exists(ASPIRASI_FILE)) {
  kandidat <- tokens_clean |>
    count(word, sort = TRUE, name = "frekuensi") |>
    slice_max(frekuensi, n = TOP_N_KANDIDAT) |>
    mutate(
      jumlah_dokumen_muncul = map_int(word, ~ sum(str_detect(reports_clean$text_clean, fixed(.x)))),
      aspirasional = NA
    )
  write_csv(kandidat, file.path(OUT_DIR, "kandidat_kata_aspirasional.csv"))
  stop("Daftar kandidat dibuat di output/. Lakukan validasi manual, simpan sebagai ",
       ASPIRASI_FILE, ", lalu jalankan ulang script ini.")
}

kata_aspirasional <- read_csv(ASPIRASI_FILE, show_col_types = FALSE) |>
  filter(aspirasional == TRUE) |>
  pull(word)

pola_aspirasi <- paste(kata_aspirasional, collapse = "|")

aspirasi_doc <- reports_clean |>
  mutate(jml_aspirasional = str_count(text_clean, pola_aspirasi)) |>
  select(doc_id, jml_aspirasional)

# ---- 6. Gabung & normalisasi min-max LINTAS SAMPEL --------------------------
# Normalisasi harus dilakukan setelah seluruh perusahaan dan tahun diproses,
# karena nilai min dan max berasal dari seluruh sampel.
mm <- function(x) (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))

hasil <- sentiment_doc |>
  left_join(aspirasi_doc, by = "doc_id") |>
  mutate(
    rasio_aspirasional = jml_aspirasional / total_kata,
    sentimen_norm      = mm(skor_ternormalisasi),
    aspirasional_norm  = mm(rasio_aspirasional),
    skor_narasi        = (sentimen_norm + aspirasional_norm) / 2
  )

write_csv(hasil, file.path(OUT_DIR, "hasil_text_mining.csv"))

# ---- 7. Data PROPER -> skor kinerja aktual (0-1) ----------------------------
# Peringkat boleh berupa angka (1-5) atau teks (Hitam, Merah, Biru, Hijau, Emas).
# Kolom yang diharapkan: doc_id, proper_rating
PROPER_TEXT_MAP <- c(Hitam = 1, Merah = 2, Biru = 3, Hijau = 4, Emas = 5)

data_proper_raw <- list.files(PROPER_DIR, pattern = "\\.csv$", full.names = TRUE) |>
  map(read_csv, show_col_types = FALSE) |>
  bind_rows()

rating         <- data_proper_raw$proper_rating
proper_ordinal <- suppressWarnings(as.numeric(rating))
teks           <- is.na(proper_ordinal)
proper_ordinal[teks] <- unname(PROPER_TEXT_MAP[str_to_title(str_trim(as.character(rating[teks])))])

data_proper <- tibble(
  doc_id              = data_proper_raw$doc_id,
  proper_ordinal      = proper_ordinal,
  skor_kinerja_aktual = (proper_ordinal - 1) / (5 - 1)
)

# ---- 8. GW_Score = |skor narasi - skor kinerja aktual| ----------------------
gw <- hasil |>
  left_join(data_proper, by = "doc_id") |>
  mutate(
    GW_Score = abs(skor_narasi - skor_kinerja_aktual),
    kategori_greenwashing = case_when(
      GW_Score <= 0.20 ~ "Fair disclosure",
      GW_Score <= 0.40 ~ "Indikasi greenwashing ringan",
      GW_Score <= 0.60 ~ "Indikasi greenwashing sedang",
      TRUE             ~ "Indikasi greenwashing kuat"
    )
  )

unmatched <- gw |> filter(is.na(skor_kinerja_aktual)) |> pull(doc_id)
if (length(unmatched) > 0) {
  warning("doc_id berikut tidak cocok dengan data PROPER: ",
          paste(unmatched, collapse = ", "),
          "\nPeriksa penulisan doc_id di kedua sumber data.")
}

write_csv(gw, file.path(OUT_DIR, "hasil_greenwashing_score.csv"))

# ---- 9. Heatmap GW_Score per perusahaan per tahun ---------------------------
plot_data <- gw |>
  mutate(
    PT    = str_extract(doc_id, "(?<=PT_)[A-Z]+"),
    tahun = str_extract(doc_id, "\\d{4}$")
  )

p_heat <- ggplot(plot_data, aes(x = tahun, y = PT, fill = GW_Score)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = round(GW_Score, 2)), size = 3.2, color = "white", fontface = "bold") +
  scale_fill_gradientn(
    colours = c("#2E7D32", "#FDD835", "#E53935"),
    values  = scales::rescale(c(0, 0.2, 0.4, 1)),
    limits  = c(0, 1),
    name    = "GW_Score"
  ) +
  labs(
    title    = "Greenwashing Score per Perusahaan per Tahun",
    subtitle = "0 = tidak ada gap | 1 = gap maksimal antara narasi dan kinerja aktual",
    x        = "Tahun",
    y        = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(), axis.text.y = element_text(face = "bold"))

ggsave(file.path(OUT_DIR, "fig_heatmap_gw_score.png"), p_heat,
       width = 8, height = 5, dpi = 300, bg = "white")

message("Selesai. Hasil tersimpan di folder output/.")
