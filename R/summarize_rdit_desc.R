#' Ringkasan Statistik Deskriptif Sebelum dan Sesudah Kebijakan (RDiT)
#'
#' @param data Data frame hasil dari `prep_rdit_data()`.
#' @param vars Vektor string nama kolom variabel yang akan diringkas. Jika NULL, meringkas `outcome_col` secara otomatis.
#'
#' @return Data frame berisi jumlah observasi (N), Mean, SD, Median, Min, dan Max untuk periode Sebelum (`0`), Sesudah (`1`), dan Keseluruhan (`Total`).
#' @export
#' @importFrom stats sd median
#' @examples
#' set.seed(42)
#' sim_df <- data.frame(
#'   tanggal = seq(as.Date("2020-01-01"), by = "month", length.out = 48),
#'   inflasi = rnorm(48, 3, 0.5) + c(rep(0, 27), rep(1.2, 21)),
#'   suku_bunga = rnorm(48, 5, 0.3)
#' )
#' df_ready <- prep_rdit_data(sim_df, "tanggal", "inflasi", "2022-04-01", "suku_bunga")
#' summarize_rdit_desc(df_ready, vars = c("inflasi", "suku_bunga"))
summarize_rdit_desc <- function(data, vars = NULL) {
  if (is.null(vars)) {
    vars <- attr(data, "outcome_col")
  }
  if (is.null(vars)) {
    stop("Argumen `vars` harus diisi.")
  }

  calc_stats <- function(sub_df, periode_label) {
    do.call(rbind, lapply(vars, function(v) {
      x <- sub_df[[v]]
      x <- x[!is.na(x)]
      data.frame(
        Variabel = v,
        Periode = periode_label,
        N = length(x),
        Mean = mean(x),
        SD = stats::sd(x),
        Median = stats::median(x),
        Min = min(x),
        Max = max(x),
        stringsAsFactors = FALSE
      )
    }))
  }

  res_before <- calc_stats(data[data$treatment == 0, , drop = FALSE], "Sebelum (0)")
  res_after  <- calc_stats(data[data$treatment == 1, , drop = FALSE], "Sesudah (1)")
  res_total  <- calc_stats(data, "Total")

  rbind(res_before, res_after, res_total)
}
