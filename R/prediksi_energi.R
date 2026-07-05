#' Memprediksi Kebutuhan Energi Periode Berikutnya
#'
#' Menggunakan model ARIMA otomatis untuk memprediksi konsumsi energi.
#'
#' @param data Data frame transaksi.
#' @param h Jumlah periode prediksi.
#'
#' @return Objek forecast.
#'
#' @export
prediksi_energi <- function(data, h = 30) {

  stopifnot(all(c(
    "tanggal",
    "energi_kwh"
  ) %in% names(data)))

  tren_harian <- data |>
    dplyr::group_by(tanggal) |>
    dplyr::summarise(
      total_energi = sum(energi_kwh, na.rm = TRUE),
      .groups = "drop"
    )

  ts_energi <- ts(tren_harian$total_energi, frequency = 7)

  model <- forecast::auto.arima(ts_energi)

  hasil <- forecast::forecast(model, h = h)

  return(hasil)
}
