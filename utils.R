# ==============================================================================
# utils.R -- fungsi bantu yang dipakai bersama oleh seluruh script
# ==============================================================================

#' Winsorize vektor pada persentil tertentu (nilai di luar batas dipotong ke batas)
winsorize <- function(x, lower = 0.05, upper = 0.95) {
  q <- quantile(x, c(lower, upper), na.rm = TRUE)
  pmax(pmin(x, q[2]), q[1])
}

#' Baca data panel dan atur tipe variabel
load_panel <- function(path) {
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::mutate(
      FIRM      = as.factor(FIRM),
      YEAR      = as.integer(YEAR),
      SUBSECTOR = as.factor(SUBSECTOR),
      VIOLATION = as.integer(VIOLATION)
    )
}

#' Pastikan package yang dibutuhkan sudah terpasang
check_packages <- function(pkgs) {
  ada <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
  if (any(!ada)) {
    stop(
      "Package belum terpasang: ", paste(pkgs[!ada], collapse = ", "), "\n",
      "Pasang dengan: install.packages(c(",
      paste0('"', pkgs[!ada], '"', collapse = ", "), "))"
    )
  }
  invisible(TRUE)
}
