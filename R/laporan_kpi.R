#' Menghitung KPI Operasional Stasiun
#'
#' @param data Data frame transaksi.
#'
#' @return List KPI.
#'
#' @export
laporan_kpi <- function(data) {

  stopifnot(all(c(
    "durasi_pakai",
    "durasi_tersedia",
    "energi_kwh",
    "tarif"
  ) %in% names(data)))

  list(
    pemanfaatan = round(
      mean(data$durasi_pakai / data$durasi_tersedia, na.rm = TRUE) * 100,
      2
    ),
    total_konsumsi = round(
      sum(data$energi_kwh, na.rm = TRUE),
      2
    ),
    pendapatan = sum(
      data$tarif * data$energi_kwh,
      na.rm = TRUE
    )
  )
}
