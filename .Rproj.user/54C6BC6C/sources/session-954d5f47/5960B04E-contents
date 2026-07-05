#' Memantau Penggunaan Energi per Stasiun
#'
#' Fungsi ini digunakan oleh Operator Stasiun untuk memantau total
#' penggunaan energi dan rata-rata durasi pengisian pada setiap stasiun.
#'
#' @param data Data frame transaksi pengisian (harus punya kolom
#'   `stasiun`, `energi_kwh`, `durasi_pakai`, `durasi_tersedia`).
#'
#' @return Data frame ringkasan penggunaan energi.
#'
#' @export
monitor_energi <- function(data) {

  stopifnot(all(c(
    "stasiun",
    "energi_kwh",
    "durasi_pakai",
    "durasi_tersedia"
  ) %in% names(data)))

  hasil <- data |>
    dplyr::group_by(stasiun) |>
    dplyr::summarise(
      total_energi_kwh = sum(energi_kwh, na.rm = TRUE),
      rata2_durasi_menit = round(mean(durasi_pakai, na.rm = TRUE), 2),
      tingkat_pemanfaatan = round(mean(durasi_pakai / durasi_tersedia, na.rm = TRUE) * 100, 2),
      jumlah_transaksi = dplyr::n(),
      .groups = "drop"
    )

  return(hasil)
}
