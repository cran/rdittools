#' Visualisasi Regression Discontinuity in Time (RDiT)
#'
#' @param data Data frame hasil dari `prep_rdit_data()`.
#' @param outcome_col Nama kolom outcome (string). Jika NULL, mengambil dari atribut data.
#' @param model_type Jenis garis tren: `"linear"` (different slopes) atau `"quadratic"`.
#' @param title Judul grafik.
#' @param x_label Label sumbu X.
#' @param y_label Label sumbu Y.
#'
#' @return Objek `ggplot`.
#' @export
#' @importFrom ggplot2 ggplot aes geom_point geom_smooth geom_vline labs scale_color_manual theme_minimal
#' @importFrom rlang .data
#' @examples
#' set.seed(42)
#' sim_df <- data.frame(
#'   tanggal = seq(as.Date("2020-01-01"), by = "month", length.out = 48),
#'   inflasi = rnorm(48, 3, 0.5) + c(rep(0, 27), rep(1.2, 21))
#' )
#' df_ready <- prep_rdit_data(sim_df, "tanggal", "inflasi", "2022-04-01")
#' plot_rdit(df_ready, model_type = "linear")
plot_rdit <- function(data, outcome_col = NULL, model_type = c("linear", "quadratic"),
                      title = "Regression Discontinuity in Time (RDiT)",
                      x_label = "Running Variable (Waktu Relatif terhadap Cutoff)",
                      y_label = "Outcome") {
  model_type <- match.arg(model_type)
  if (is.null(outcome_col)) outcome_col <- attr(data, "outcome_col")

  df_plot <- data
  df_plot$group_factor <- factor(
    df_plot$treatment,
    levels = c(0, 1),
    labels = c("Sebelum Kebijakan", "Sesudah Kebijakan")
  )

  if (model_type == "linear") {
    smooth_formula <- y ~ x
  } else {
    smooth_formula <- y ~ poly(x, 2)
  }

  ggplot2::ggplot(
    df_plot,
    ggplot2::aes(x = .data$running, y = .data[[outcome_col]], color = .data$group_factor)
  ) +
    ggplot2::geom_point(alpha = 0.7, size = 2) +
    ggplot2::geom_smooth(method = "lm", formula = smooth_formula, se = TRUE) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "black", linewidth = 0.8) +
    ggplot2::scale_color_manual(name = "Periode", values = c("#2b5c8f", "#cc0055")) +
    ggplot2::labs(title = title, x = x_label, y = y_label) +
    ggplot2::theme_minimal()
}
