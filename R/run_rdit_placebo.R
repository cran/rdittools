#' Uji Validitas RDiT: Placebo Cutoff Test dan Keseimbangan Kovariat
#'
#' @param data Data frame hasil dari `prep_rdit_data()`.
#' @param outcome_col Nama kolom outcome (string). Jika NULL, mengambil dari atribut data.
#' @param placebo_dates Vektor tanggal placebo (format Date atau "YYYY-MM-DD").
#' @param covariates Vektor string nama kolom kovariat untuk uji keseimbangan (opsional).
#' @param time_unit Satuan waktu running variable: `"month"` (default) atau `"day"`.
#'
#' @return List berisi tabel hasil uji placebo (`placebo_results`) dan tabel keseimbangan kovariat (`balance_table`).
#' @export
#' @importFrom rdrobust rdrobust
#' @importFrom cobalt bal.tab
#' @importFrom stats as.formula
#' @examples
#' set.seed(42)
#' sim_df <- data.frame(
#'   tanggal = seq(as.Date("2019-01-01"), by = "month", length.out = 60),
#'   inflasi = rnorm(60, 3, 0.5) + c(rep(0, 39), rep(1.2, 21)),
#'   suku_bunga = rnorm(60, 5, 0.3)
#' )
#' df_ready <- prep_rdit_data(sim_df, "tanggal", "inflasi", "2022-04-01", "suku_bunga")
#' val_res <- run_rdit_placebo(df_ready, placebo_dates = c("2021-01-01", "2021-07-01"),
#'                             covariates = "suku_bunga")
#' val_res$placebo_results
run_rdit_placebo <- function(data, outcome_col = NULL, placebo_dates,
                             covariates = NULL, time_unit = c("month", "day")) {
  time_unit <- match.arg(time_unit)
  if (is.null(outcome_col)) outcome_col <- attr(data, "outcome_col")
  date_col <- attr(data, "date_col")
  cutoff_date <- attr(data, "cutoff_date")

  if (is.null(date_col) || is.null(cutoff_date)) {
    stop("Gunakan data yang telah diproses oleh `prep_rdit_data()`.")
  }

  placebo_dates <- as.Date(placebo_dates)
  y <- as.numeric(data[[outcome_col]])
  x <- as.numeric(data$running)

  placebo_list <- lapply(placebo_dates, function(p_date) {
    diff_days <- as.numeric(difftime(p_date, cutoff_date, units = "days"))
    c_val <- if (time_unit == "month") diff_days / 30.4375 else diff_days

    fit <- rdrobust::rdrobust(y = y, x = x, c = c_val)
    data.frame(
      Placebo_Date = p_date,
      Placebo_Cutoff = c_val,
      Estimate = fit$coef,
      Std_Error = fit$se,
      P_Value = fit$pv,
      stringsAsFactors = FALSE
    )
  })

  bal_res <- NULL
  if (!is.null(covariates)) {
    f_bal <- stats::as.formula(paste("treatment ~", paste(covariates, collapse = " + ")))
    bal_res <- cobalt::bal.tab(f_bal, data = data)
  }

  list(
    placebo_results = do.call(rbind, placebo_list),
    balance_table = bal_res
  )
}
