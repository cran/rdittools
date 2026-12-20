#' Persiapan dan Standardisasi Data untuk Analisis RDiT
#'
#' @param data Data frame yang berisi data runtun waktu.
#' @param date_col Nama kolom tanggal (string).
#' @param outcome_col Nama kolom variabel dependen/hasil (string).
#' @param cutoff_date Tanggal kebijakan (format Date atau string "YYYY-MM-DD").
#' @param covariates Vektor string nama kolom variabel kontrol/kovariat (opsional).
#' @param time_unit Satuan waktu running variable: "month" (default) atau "day".
#' @param lag_order Jumlah lag variabel outcome untuk mengatasi autokorelasi (default 1).
#'
#' @return Data frame yang telah diproses dengan kolom tambahan `running`, `treatment`, `outcome_lag`, dan kovariat terstandardisasi.
#' @export
#' @examples
#' set.seed(42)
#' sim_df <- data.frame(
#'   tanggal = seq(as.Date("2020-01-01"), by = "month", length.out = 48),
#'   inflasi = rnorm(48, 3, 0.5) + c(rep(0, 27), rep(1.2, 21)),
#'   suku_bunga = rnorm(48, 5, 0.3)
#' )
#' df_ready <- prep_rdit_data(
#'   data = sim_df,
#'   date_col = "tanggal",
#'   outcome_col = "inflasi",
#'   cutoff_date = "2022-04-01",
#'   covariates = "suku_bunga"
#' )
#' head(df_ready)
prep_rdit_data <- function(data, date_col, outcome_col, cutoff_date,
                           covariates = NULL, time_unit = c("month", "day"),
                           lag_order = 1) {
  time_unit <- match.arg(time_unit)
  df <- as.data.frame(data)
  cutoff_date <- as.Date(cutoff_date)

  df[[date_col]] <- as.Date(df[[date_col]])
  df <- df[order(df[[date_col]]), ]

  diff_days <- as.numeric(difftime(df[[date_col]], cutoff_date, units = "days"))
  df$running <- if (time_unit == "month") diff_days / 30.4375 else diff_days
  df$treatment <- ifelse(df$running >= 0, 1L, 0L)

  y <- df[[outcome_col]]
  n <- length(y)
  if (lag_order > 0 && n > lag_order) {
    df$outcome_lag <- c(rep(NA, lag_order), y[1:(n - lag_order)])
  }

  if (!is.null(covariates)) {
    missing_cols <- setdiff(covariates, names(df))
    if (length(missing_cols) > 0) {
      stop("Kolom kovariat tidak ditemukan: ", paste(missing_cols, collapse = ", "))
    }
    scaled_cov <- as.data.frame(scale(df[, covariates, drop = FALSE]))
    names(scaled_cov) <- paste0(covariates, "_std")
    df <- cbind(df, scaled_cov)
  }

  attr(df, "outcome_col") <- outcome_col
  attr(df, "date_col") <- date_col
  attr(df, "cutoff_date") <- cutoff_date
  return(df)
}
