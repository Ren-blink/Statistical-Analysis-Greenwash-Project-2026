# ==============================================================================
# 03_figures_model2.R
# Figure publikasi (300 dpi) untuk naskah. Membaca hasil dari 02_panel_regression.R
# (WINSORIZE_DER <- TRUE) sehingga nilai R2, batas winsorization, dan koefisien
# tidak diketik manual.
#
# Output: output/figures/fig1 ... fig6 (.png)
# Jalankan dari root repo setelah 02_panel_regression.R (Model 2) selesai.
# ==============================================================================

source(file.path("R", "utils.R"))
check_packages(c("ggplot2", "dplyr", "tibble", "scales"))

library(ggplot2)
library(dplyr)
library(tibble)

FIG_DIR  <- file.path("output", "figures")
RES_FILE <- file.path("output", "model2", "results.rds")
dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)

if (!file.exists(RES_FILE)) {
  stop("Jalankan 02_panel_regression.R dengan WINSORIZE_DER <- TRUE terlebih dahulu.")
}
res <- readRDS(RES_FILE)

# ---- Data & winsorization ----------------------------------------------------
WIN_LOWER <- 0.05
WIN_UPPER <- 0.95

df_raw  <- load_panel(file.path("data", "data_panel_lengkap.csv"))
der_raw <- df_raw$DER
der_win <- winsorize(der_raw, WIN_LOWER, WIN_UPPER)
df      <- df_raw |> mutate(DER = der_win)

N        <- nrow(df)
bounds   <- quantile(der_raw, c(WIN_LOWER, WIN_UPPER), na.rm = TRUE)
mean_gw  <- mean(df$GW_Score, na.rm = TRUE)

# ---- Tema publikasi ----------------------------------------------------------
theme_pub <- theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 13, color = "#1F4E79", hjust = 0),
    plot.subtitle    = element_text(size = 10, color = "#475569", margin = margin(b = 8)),
    axis.title       = element_text(face = "bold", size = 11, color = "#1E293B"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.5),
    legend.title     = element_text(face = "bold", size = 10)
  )

save_fig <- function(plot, name, w, h) {
  ggsave(file.path(FIG_DIR, name), plot, width = w, height = h, dpi = 300, bg = "white")
}

# ---- Fig 1: DER sebelum vs sesudah winsorization -----------------------------
lbl_before <- "Before Winsorization\n(Raw Data)"
lbl_after  <- "After Winsorization\n(5th-95th Percentile)"

data_der_plot <- tibble(
  DER    = c(der_raw, der_win),
  Status = factor(rep(c(lbl_before, lbl_after), each = N), levels = c(lbl_before, lbl_after))
)

p1 <- ggplot(data_der_plot, aes(x = Status, y = DER, fill = Status)) +
  geom_boxplot(width = 0.5, alpha = 0.8, outlier.color = "#DC2626",
               outlier.size = 2.5, outlier.alpha = 0.85) +
  scale_fill_manual(values = c("#CBD5E1", "#60A5FA")) +
  labs(
    title    = "Debt-to-Equity Ratio (DER): Before vs. After Winsorization",
    subtitle = sprintf("Capping bounds: 5th percentile = %.4f | 95th percentile = %.4f (N = %d)",
                       bounds[1], bounds[2], N),
    x = NULL, y = "Debt-to-Equity Ratio (DER)"
  ) +
  theme_pub +
  theme(legend.position = "none")

save_fig(p1, "fig1_der_winsorization.png", 7, 4.8)

# ---- Fig 2: Distribusi GW_Score ----------------------------------------------
p2 <- ggplot(df, aes(x = GW_Score)) +
  geom_histogram(aes(y = after_stat(density)), bins = 12,
                 fill = "#2E86C1", color = "white", alpha = 0.75) +
  geom_density(color = "#1B4F72", linewidth = 1.1) +
  geom_vline(xintercept = mean_gw, linetype = "dashed", color = "#DC2626", linewidth = 0.9) +
  annotate("text", x = mean_gw + 0.02, y = Inf, vjust = 1.8, hjust = 0,
           label = sprintf("Mean = %.4f", mean_gw),
           color = "#DC2626", fontface = "bold", size = 3.8) +
  labs(
    title    = "Distribution of Greenwashing Score (GW_Score)",
    subtitle = sprintf("Balanced panel of 10 IDX-listed mining firms, 2020-2024 (N = %d)", N),
    x = "GW_Score (|Narrative Score - Actual Performance Score|)",
    y = "Density"
  ) +
  theme_pub

save_fig(p2, "fig2_gw_score_distribution.png", 7.2, 4.8)

# ---- Fig 3: Tren GW_Score per perusahaan -------------------------------------
p3 <- ggplot(df, aes(x = YEAR, y = GW_Score, group = FIRM, color = FIRM)) +
  geom_line(linewidth = 0.9, alpha = 0.9) +
  geom_point(size = 2.2) +
  scale_x_continuous(breaks = sort(unique(df$YEAR))) +
  scale_color_brewer(palette = "Paired") +
  labs(
    title    = "Temporal Trend of Greenwashing Score by Firm (2020-2024)",
    subtitle = "Annual variation across 10 sampled IDX mining companies",
    x = "Year", y = "GW_Score", color = "Firm Ticker"
  ) +
  theme_pub

save_fig(p3, "fig3_gw_score_trend.png", 8.2, 5)

# ---- Fig 4: GW_Score per peringkat PROPER ------------------------------------
p4 <- ggplot(df, aes(x = factor(VIOLATION), y = GW_Score, fill = factor(VIOLATION))) +
  geom_boxplot(width = 0.55, alpha = 0.75, outlier.shape = NA) +
  geom_jitter(width = 0.14, size = 2.2, alpha = 0.75, color = "#1E293B") +
  scale_x_discrete(labels = c("2" = "Red (2)", "3" = "Blue (3)",
                              "4" = "Green (4)", "5" = "Gold (5)")) +
  scale_fill_manual(values = c("2" = "#FCA5A5", "3" = "#93C5FD",
                               "4" = "#86EFAC", "5" = "#FDE047")) +
  labs(
    title    = "Greenwashing Score by PROPER Rating (VIOLATION)",
    subtitle = "Higher PROPER ordinal score reflects stronger environmental compliance",
    x = "PROPER Environmental Rating", y = "GW_Score"
  ) +
  theme_pub +
  theme(legend.position = "none")

save_fig(p4, "fig4_gw_score_by_proper.png", 7.2, 4.8)

# ---- Fig 5: Forest plot koefisien (HC1 95% CI) -------------------------------
hc1   <- res$coef_hc1
t_crit <- qt(0.975, df = res$df_residual)

coef_df <- tibble(
  Term    = rownames(hc1),
  Beta    = hc1[, "Estimate"],
  SE_HC1  = hc1[, "Std. Error"],
  p_val   = hc1[, "Pr(>|t|)"]
) |>
  filter(Term != "(Intercept)") |>
  mutate(
    CI_Low  = Beta - t_crit * SE_HC1,
    CI_High = Beta + t_crit * SE_HC1,
    Sig_Level = case_when(
      p_val < 0.01 ~ "p < 0.01 (***)",
      p_val < 0.05 ~ "p < 0.05 (**)",
      p_val < 0.10 ~ "p < 0.10 (*)",
      TRUE         ~ "Not Significant (ns)"
    ),
    Stars = case_when(
      p_val < 0.01 ~ "***",
      p_val < 0.05 ~ "**",
      p_val < 0.10 ~ "*",
      TRUE         ~ ""
    ),
    Label = case_when(
      Term == "SIZE"      ~ "SIZE (X1: Ln Assets)",
      Term == "ROA"       ~ "ROA (X2: Return on Assets)",
      Term == "FOREIGN"   ~ "FOREIGN (X3: Foreign Own. %)",
      Term == "VIOLATION" ~ "VIOLATION (X4: PROPER Score)",
      Term == "DER"       ~ "DER (CV: Winsorized)",
      grepl("^SUBSECTOR", Term) ~ "SUBSECTOR (CV: Coal = 1)",
      TRUE ~ Term
    ),
    Path_Group = case_when(
      Term %in% c("SIZE", "FOREIGN", "VIOLATION", "DER") ~ "Group A: SIZE, FOREIGN, VIOLATION, DER",
      Term == "ROA" | grepl("^SUBSECTOR", Term)          ~ "Group B: ROA & SUBSECTOR",
      TRUE ~ "Other"
    ),
    Beta_Label = sprintf("\u03B2 = %.4f%s (p = %.3f)", Beta, Stars, p_val)
  )

coef_df$Sig_Level <- factor(
  coef_df$Sig_Level,
  levels = c("p < 0.01 (***)", "p < 0.05 (**)", "p < 0.10 (*)", "Not Significant (ns)")
)

p5 <- ggplot(coef_df, aes(x = Beta, y = reorder(Label, Beta), color = Sig_Level)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.8) +
  geom_linerange(aes(xmin = CI_Low, xmax = CI_High), linewidth = 0.9, orientation = "y") +
  geom_point(size = 3.5) +
  geom_text(aes(label = Beta_Label), vjust = -1.1, size = 3.1,
            fontface = "bold", show.legend = FALSE) +
  facet_grid(Path_Group ~ ., scales = "free_y", space = "free_y") +
  scale_color_manual(
    values = c(
      "p < 0.01 (***)"       = "#B91C1C",
      "p < 0.05 (**)"        = "#1D4ED8",
      "p < 0.10 (*)"         = "#D97706",
      "Not Significant (ns)" = "#64748B"
    ),
    drop = FALSE
  ) +
  labs(
    title    = "Coefficient Forest Plot: Determinants of Greenwashing Score (Model 2)",
    subtitle = sprintf("Pooled OLS (CEM) beta estimates with 95%% HC1 robust CI (N = %d)", N),
    x     = expression(bold("Regression Coefficient (" * beta * ") with 95% HC1 CI")),
    y     = NULL,
    color = "Significance Level"
  ) +
  theme_pub +
  theme(
    legend.position  = "bottom",
    strip.background = element_rect(fill = "#E2E8F0", color = NA),
    strip.text.y     = element_text(face = "bold", size = 9, color = "#1E293B", angle = 0),
    panel.spacing    = unit(1.0, "lines"),
    plot.margin      = margin(12, 18, 12, 12)
  )

save_fig(p5, "fig5_coefficient_forest_plot.png", 9.5, 6.2)

# ---- Fig 6: Dekomposisi varians (R2 dari model, bukan diketik manual) -------
r2_pct <- 100 * res$r2
var_df <- tibble(
  Component = factor(
    c("Explained Variance (R\u00b2)", "Unexplained / Residual Variance (1 \u2212 R\u00b2)"),
    levels = c("Explained Variance (R\u00b2)", "Unexplained / Residual Variance (1 \u2212 R\u00b2)")
  ),
  Share = c(r2_pct, 100 - r2_pct),
  Fill  = c("#1F4E79", "#CBD5E1"),
  Text  = c("#FFFFFF", "#0F172A")
) |>
  mutate(
    End   = cumsum(Share),
    Start = lag(End, default = 0),
    Mid   = (Start + End) / 2,
    Label = sprintf("%.2f%%", Share)
  )

notes_df <- tibble(
  xmin  = c(0.0, 34.5, 68.5),
  xmax  = c(31.5, 65.5, 100.0),
  ymin  = rep(-1.55, 3),
  ymax  = rep(-0.55, 3),
  Title = c("Omitted Firm & Governance Drivers",
            "Measurement & Text-Mining Noise",
            "Macro, Sector & Panel Scope"),
  Body  = c("Board independence, audit quality,\nESG committees, ownership structure",
            "Dictionary/rule-based gap limits,\nPROPER ordinal granularity, N = 50",
            "Commodity price shocks, carbon policy,\nnon-linear/lagged panel dynamics")
)

residual_mid <- var_df$Mid[2]
connectors_df <- tibble(
  x    = residual_mid,
  xend = (notes_df$xmin + notes_df$xmax) / 2,
  y    = 0.55,
  yend = -0.55
)

p6 <- ggplot() +
  geom_rect(data = var_df,
            aes(xmin = Start, xmax = End, ymin = 0.55, ymax = 1.35, fill = Component),
            color = "white", linewidth = 1.2) +
  geom_text(data = var_df,
            aes(x = Mid, y = 0.95, label = paste0(Component, "\n", Label), color = Component),
            fontface = "bold", size = 3.8, lineheight = 1.15, show.legend = FALSE) +
  geom_segment(data = connectors_df,
               aes(x = x, y = y, xend = xend, yend = yend),
               linetype = "dashed", color = "#64748B", linewidth = 0.75) +
  geom_rect(data = notes_df,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = "#F8FAFC", color = "#94A3B8", linewidth = 0.8) +
  geom_text(data = notes_df,
            aes(x = (xmin + xmax) / 2, y = ymax - 0.22, label = Title),
            fontface = "bold", size = 3.2, color = "#1F4E79") +
  geom_text(data = notes_df,
            aes(x = (xmin + xmax) / 2, y = ymin + 0.36, label = Body),
            size = 2.85, color = "#334155", lineheight = 1.15) +
  scale_fill_manual(values = c(
    "Explained Variance (R\u00b2)" = "#1F4E79",
    "Unexplained / Residual Variance (1 \u2212 R\u00b2)" = "#CBD5E1")) +
  scale_color_manual(values = c(
    "Explained Variance (R\u00b2)" = "#FFFFFF",
    "Unexplained / Residual Variance (1 \u2212 R\u00b2)" = "#0F172A")) +
  coord_cartesian(xlim = c(0, 100), ylim = c(-1.75, 1.55), expand = FALSE) +
  labs(
    title    = "Variance Decomposition of Greenwashing Score (Model 2)",
    subtitle = "Explained share (SIZE, ROA, FOREIGN, VIOLATION, winsorized DER, SUBSECTOR) vs. residual variance",
    fill     = NULL,
    caption  = sprintf("Note: Residual share (%.2f%%) reflects unobserved heterogeneity, measurement error, and finite-sample limits (N = %d).",
                       100 - r2_pct, N)
  ) +
  theme_pub +
  theme(
    legend.position = "top",
    plot.caption    = element_text(size = 8.8, color = "#64748B", hjust = 0),
    axis.text       = element_blank(),
    axis.title      = element_blank(),
    axis.ticks      = element_blank(),
    panel.grid      = element_blank()
  )

save_fig(p6, "fig6_variance_decomposition.png", 9.6, 5.4)

message("Selesai. Enam figur tersimpan di ", FIG_DIR, "/")
