# Greenwashing Score: Indonesian Mining Firms (2020-2024)

Kode replikasi untuk artikel "[JUDUL ARTIKEL]" (arXiv: [LINK ARXIV]).

Studi ini mengukur Greenwashing Score (GW_Score) perusahaan tambang yang terdaftar di
Bursa Efek Indonesia sebagai selisih absolut antara skor narasi laporan keberlanjutan
(text mining, leksikon InSet) dan skor kinerja lingkungan aktual (peringkat PROPER, KLHK),
lalu menguji determinannya dengan regresi data panel.

## Struktur repo

```
.
├── R/
│   ├── utils.R                  # fungsi bersama: winsorize, load_panel, check_packages
│   ├── 01_text_mining.R         # tokenisasi, sentiment InSet, kata aspirasional, GW_Score
│   ├── 02_panel_regression.R    # uji asumsi, Chow/Hausman, model final (Model 1 & 2)
│   └── 03_figures_model2.R      # figur publikasi 300 dpi untuk Model 2
├── data/                        # lihat bagian "Ketersediaan data"
├── output/                      # dibuat otomatis oleh script
└── README.md
```

## Urutan menjalankan

Jalankan dari root repo (folder yang berisi `R/` dan `data/`), misalnya dengan membuka
`.Rproj` di RStudio.

1. `R/01_text_mining.R` menghasilkan `output/hasil_greenwashing_score.csv`.
   Data panel `data/data_panel_lengkap.csv` harus berisi GW_Score dari langkah ini
   beserta variabel keuangan dan kepemilikan.
2. `R/02_panel_regression.R` untuk Model 2 dengan `WINSORIZE_DER <- TRUE` (default).
   Untuk Model 1, ubah ke `FALSE` lalu jalankan ulang.
3. `R/03_figures_model2.R` membuat figur 1 sampai 6 (membutuhkan hasil Model 2).

## Persyaratan

- R >= 4.2 (menggunakan native pipe `|>`)
- Package: `pdftools`, `tidytext`, `stopwords`, `dplyr`, `stringr`, `readr`, `purrr`,
  `tibble`, `ggplot2`, `scales`, `plm`, `lmtest`, `car`, `tseries`, `sandwich`
- Script akan berhenti dan menampilkan perintah instalasi jika ada package yang belum terpasang.

## Ketersediaan data

| Data | Lokasi | Status |
|---|---|---|
| Laporan keberlanjutan (PDF) | `data/reports/` | Tidak disertakan (hak cipta perusahaan) |
| Leksikon InSet | `data/lexicon/` | Unduh dari https://github.com/fajri91/InSet |
| Peringkat PROPER | `data/proper/` | Sumber: publikasi KLHK |
| Kata aspirasional tervalidasi | `data/kata_aspirasional_tervalidasi.csv` | Disertakan |
| Data panel lengkap | `data/data_panel_lengkap.csv` | [isi sesuai keputusanmu: disertakan / tersedia atas permintaan] |

## Sitasi

Jika menggunakan kode ini, silakan sitasi artikel dan repo ini:

```
[Nama], [Tahun]. [Judul]. arXiv:[ID]. Kode: https://github.com/[USERNAME]/[REPO]
(v1.0.0, DOI: [10.5281/zenodo.XXXXXXX])
```

## Lisensi

[Pilih lisensi, misalnya MIT untuk kode]
