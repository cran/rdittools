#' Estimasi Local Average Treatment Effect (LATE) Non-Parametrik untuk RDiT
#'
#' @param outcome Vektor numerik variabel hasil atau residual dari tahap parametrik.
#' @param running Vektor numerik running variable (default terpusat di 0).
#' @param cutoff Nilai batas cutoff (default 0).
#' @param kernels Vektor jenis kernel yang diuji: `"tri"`, `"uniform"`, `"epa"`.
#' @param conf_level Tingkat kepercayaan interval (default 0.90).
#' @param bwselect Metode pemilihan bandwidth pada `rdrobust` (default `"mserd"`).
#'
#' @return List berisi tabel ringkasan estimasi (`summary_table`) dan objek lengkap `rdrobust` per kernel (`fits`).
#' @export
#' @importFrom rdrobust rdrobust
#' @importFrom stats qnorm
#' @examples
#' set.seed(42)
#' x <- seq(-30, 30, length.out = 100)
#' y <- 2 + 0.05 * x + ifelse(x >= 0, 1.5, 0) + rnorm(100, 0, 0.4)
#' late_res <- estimate_rdit_late(outcome = y, running = x, cutoff = 0)
#' late_res$summary_table
estimate_rdit_late <- function(outcome, running, cutoff = 0,
                               kernels = c("tri", "uniform", "epa"),
                               conf_level = 0.90, bwselect = "mserd") {
  valid_idx <- !is.na(outcome) & !is.na(running)
  y <- as.numeric(outcome[valid_idx])
  x <- as.numeric(running[valid_idx])

  z_val <- stats::qnorm((1 + conf_level) / 2)
  fits <- list()
  summary_rows <- list()

  for (k in kernels) {
    fit <- rdrobust::rdrobust(
      y = y,
      x = x,
      c = cutoff,
      kernel = k,
      bwselect = bwselect
    )
    fits[[k]] <- fit

    est <- fit$coef
    se <- fit$se
    pval <- fit$pv

    summary_rows[[k]] <- data.frame(
      Kernel = k,
      Estimate = est,
      Std_Error = se,
      P_Value = pval,
      CI_Lower = est - z_val * se,
      CI_Upper = est + z_val * se,
      Conf_Level = conf_level,
      stringsAsFactors = FALSE
    )
  }

  list(
    summary_table = do.call(rbind, summary_rows),
    fits = fits
  )
}
