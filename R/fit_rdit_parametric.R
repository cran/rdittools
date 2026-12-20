#' Estimasi Model Parametrik RDiT dan Uji Autokorelasi
#'
#' @param data Data frame hasil dari `prep_rdit_data()`.
#' @param outcome_col Nama kolom outcome (string). Jika NULL, mengambil dari atribut data.
#' @param covariates Vektor string nama kolom kovariat yang akan dimasukkan ke model.
#' @param include_lag Logikal; jika TRUE, menyertakan `outcome_lag` dalam regresi (default TRUE).
#'
#' @return List berisi objek model (`common_slope`, `different_slope`, `quadratic`), tabel perbandingan `AIC`/`BIC`/`DW_test`, dan residual masing-masing model.
#' @export
#' @importFrom stats lm as.formula AIC BIC residuals
#' @importFrom lmtest dwtest
#' @examples
#' set.seed(42)
#' sim_df <- data.frame(
#'   tanggal = seq(as.Date("2020-01-01"), by = "month", length.out = 48),
#'   inflasi = rnorm(48, 3, 0.5) + c(rep(0, 27), rep(1.2, 21)),
#'   suku_bunga = rnorm(48, 5, 0.3)
#' )
#' df_ready <- prep_rdit_data(sim_df, "tanggal", "inflasi", "2022-04-01", "suku_bunga")
#' res_param <- fit_rdit_parametric(df_ready, covariates = "suku_bunga_std")
#' res_param$metrics
fit_rdit_parametric <- function(data, outcome_col = NULL, covariates = NULL, include_lag = TRUE) {
  if (is.null(outcome_col)) {
    outcome_col <- attr(data, "outcome_col")
  }
  if (is.null(outcome_col)) {
    stop("Argumen `outcome_col` harus diisi.")
  }

  rhs_extra <- character(0)
  if (include_lag && "outcome_lag" %in% names(data)) {
    rhs_extra <- c(rhs_extra, "outcome_lag")
  }
  if (!is.null(covariates)) {
    rhs_extra <- c(rhs_extra, covariates)
  }
  extra_str <- if (length(rhs_extra) > 0) paste("+", paste(rhs_extra, collapse = " + ")) else ""

  f_common <- stats::as.formula(paste(outcome_col, "~ treatment + running", extra_str))
  f_diff   <- stats::as.formula(paste(outcome_col, "~ treatment * running", extra_str))
  f_quad   <- stats::as.formula(paste(outcome_col, "~ treatment * poly(running, 2, raw = TRUE)", extra_str))

  m_common <- stats::lm(f_common, data = data)
  m_diff   <- stats::lm(f_diff, data = data)
  m_quad   <- stats::lm(f_quad, data = data)

  models <- list(
    common_slope = m_common,
    different_slope = m_diff,
    quadratic = m_quad
  )

  metrics <- do.call(rbind, lapply(names(models), function(nm) {
    mod <- models[[nm]]
    dw <- lmtest::dwtest(mod)
    data.frame(
      Model = nm,
      AIC = stats::AIC(mod),
      BIC = stats::BIC(mod),
      DW_Statistic = as.numeric(dw$statistic),
      DW_PValue = as.numeric(dw$p.value),
      stringsAsFactors = FALSE
    )
  }))

  extract_res <- function(mod, n_rows) {
    res <- rep(NA_real_, n_rows)
    used_idx <- as.numeric(names(stats::residuals(mod)))
    res[used_idx] <- as.numeric(stats::residuals(mod))
    res
  }

  res_list <- lapply(models, extract_res, n_rows = nrow(data))

  list(
    models = models,
    metrics = metrics,
    residuals = res_list
  )
}
