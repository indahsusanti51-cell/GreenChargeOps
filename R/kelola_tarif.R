#' Mengelola Tarif Pengisian Daya
#'
#' @param data Data frame transaksi.
#' @param stasiun_target Nama stasiun yang akan diubah tarifnya.
#' @param tarif_baru Tarif baru (Rp/kWh).
#'
#' @return Data frame dengan tarif yang telah diperbarui.
#'
#' @export
kelola_tarif <- function(data,
                         stasiun_target = NULL,
                         tarif_baru) {

  stopifnot(all(c(
    "stasiun",
    "tarif"
  ) %in% names(data)))

  if (is.null(stasiun_target)) {
    data$tarif <- tarif_baru
  } else {
    data$tarif[data$stasiun == stasiun_target] <- tarif_baru
  }

  return(data)
}
