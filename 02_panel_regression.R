# ==============================================================================
# 02_panel_regression.R
# Regresi data panel GW_Score (N = 50; 10 perusahaan x 5 tahun).
#
# Model:
#   GW_Score_it = a + b1*SIZE + b2*ROA + b3*FOREIGN + b4*VIOLATION
#               + b5*DER + b6*SUBSECTOR + e_it
#
# Variabel:
#   Y  : GW_Score   |skor narasi - skor kinerja aktual|
#   X1 : SIZE       Ln(Total Aset)
#   X2 : ROA        Laba bersih / Total Aset
#   X3 : FOREIGN    Kepemilikan asing (% saham beredar)
#   X4 : VIOLATION  Skor ordinal PROPER (1 = Hitam ... 5 = Emas)
#   CV : DER        Debt-to-Equity Ratio (kontrol)
#   CV : SUBSECTOR  Dummy sub-sektor (1 = Batu Bara, 0 = Mineral Logam/Migas)
#
# SWITCH MODEL:
#   WINSORIZE_DER <- FALSE  -> Model 1 (DER asli)
#   WINSORIZE_DER <- TRUE   -> Model 2 (DER di-winsorize persentil 5-95)
#
# Input : data/data_panel_lengkap.csv
# Output: output/<model1|model2>/results.rds, coef_hc1.csv, model_summary.txt
#
# Jalankan dari root repo.
# ==============================================================================

WINSORIZE_DER <- TRUE
WIN_LOWER     <- 0.05
WIN_UPPER     <- 0.95

MODEL_LABEL <- if (WINSORIZE_DER) "model2" else "model1"
DATA_FILE   <- file.path("data", "data_panel_lengkap.csv")
OUT_DIR     <- file.path("output", MODEL_LABEL)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

source(file.path("R", "utils.R"))
check_packages(c("plm", "lmtest", "car", "tseries", "sandwich", "readr", "dplyr", "tibble"))

library(plm)
library(lmtest)
library(car)
library(tseries)
library(sandwich)
library(dplyr)

FORMULA <- GW_Score ~ SIZE + ROA + FOREIGN + VIOLATION + DER + SUBSECTOR

# ---- 1. Data -----------------------------------------------------------------
df <- load_panel(DATA_FILE)

if (WINSORIZE_DER) {
  df <- df |> mutate(DER = winsorize(DER, WIN_LOWER, WIN_UPPER))
}

pdata <- pdata.frame(df, index = c("FIRM", "YEAR"))
pdim(pdata)   # harus balanced: 10 perusahaan x 5 tahun

cat("\nJumlah NA per kolom:\n")
print(colSums(is.na(df)))

# ---- 2. Uji asumsi klasik (dilakukan pada pooled OLS) -----------------------
model_pooled <- plm(FORMULA, data = pdata, model = "pooling")
ols_check    <- lm(FORMULA, data = df)

cat("\n[2a] Normalitas residual (Jarque-Bera), H0: normal\n")
jb <- jarque.bera.test(residuals(model_pooled))
print(jb)

cat("\n[2b] Multikolinearitas (VIF), rule of thumb: < 10\n")
vif_vals <- vif(ols_check)
print(vif_vals)

cat("\n[2c] Heteroskedastisitas (Breusch-Pagan), H0: homoskedastis\n")
bp <- bptest(FORMULA, data = df, studentize = TRUE)
print(bp)

cat("\n[2d] Autokorelasi serial (Breusch-Godfrey panel), H0: tidak ada autokorelasi\n")
bg <- pbgtest(model_pooled)
print(bg)

# ---- 3. Pemilihan model panel ------------------------------------------------
model_common <- plm(FORMULA, data = pdata, model = "pooling")  # CEM
model_fixed  <- plm(FORMULA, data = pdata, model = "within")  # FEM
model_random <- plm(FORMULA, data = pdata, model = "random")  # REM

# Uji Chow: CEM vs FEM
chow <- pFtest(model_fixed, model_common)
print(chow)

# Uji Hausman: FEM vs REM
hausman <- phtest(model_fixed, model_random)
print(hausman)

# Aturan pemilihan mengikuti alur naskah:
#   Chow p > 0.05                    -> CEM (selesai)
#   Chow p <= 0.05 & Hausman p < 0.05 -> FEM
#   Chow p <= 0.05 & Hausman p >= 0.05 -> REM
if (chow$p.value > 0.05) {
  model_final <- model_common
  pilihan     <- "Common Effect Model (CEM)"
} else if (hausman$p.value < 0.05) {
  model_final <- model_fixed
  pilihan     <- "Fixed Effect Model (FEM)"
} else {
  model_final <- model_random
  pilihan     <- "Random Effect Model (REM)"
}

cat("\nModel terpilih:", pilihan, "\n")

if (chow$p.value > 0.05 && hausman$p.value < 0.05) {
  warning(sprintf(
    "Uji Hausman (p = %.4f) menyarankan FEM, sedangkan uji Chow (p = %.4f) memilih CEM. ",
    hausman$p.value, chow$p.value
  ), "Perbedaan hasil uji ini perlu dijelaskan secara eksplisit di naskah.")
}

# ---- 4. Hasil model final ----------------------------------------------------
s       <- summary(model_final)
hc1     <- coeftest(model_final, vcov. = vcovHC(model_final, type = "HC1"))
r2_vals <- s$r.squared   # [1] R-squared, [2] Adjusted R-squared

cat("\nR-squared      :", round(r2_vals[1], 4), "\n")
cat("Adj. R-squared :", round(r2_vals[2], 4), "\n")
cat("\nKoefisien dengan HC1 robust standard error:\n")
print(hc1)

results <- list(
  model_label = MODEL_LABEL,
  pilihan     = pilihan,
  coef_hc1    = hc1,
  r2          = unname(r2_vals[1]),
  adj_r2      = unname(r2_vals[2]),
  df_residual = model_final$df.residual,
  n_obs       = nrow(df),
  p_values    = c(
    jarque_bera = jb$p.value,
    breusch_pagan = bp$p.value,
    breusch_godfrey = bg$p.value,
    chow = chow$p.value,
    hausman = hausman$p.value
  )
)

saveRDS(results, file.path(OUT_DIR, "results.rds"))

hc1_df <- tibble::rownames_to_column(as.data.frame(hc1), "Term")
readr::write_csv(hc1_df, file.path(OUT_DIR, "coef_hc1.csv"))

sink(file.path(OUT_DIR, "model_summary.txt"))
cat("Model:", MODEL_LABEL, "| Pilihan:", pilihan, "\n\n")
print(s)
cat("\nHC1 robust coefficients:\n")
print(hc1)
sink()

message("Selesai. Output tersimpan di ", OUT_DIR, "/")
