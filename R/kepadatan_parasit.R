#' Menghitung Kepadatan Parasit Malaria
#'
#' Menghitung kepadatan parasit dari hitungan sediaan darah tebal.
#'
#' @param jumlah_parasit Jumlah parasit yang ditemukan.
#' @param leukosit_dihitung Jumlah leukosit yang dihitung pada sediaan.
#' @param leukosit_per_ul Jumlah leukosit pasien per mikroliter darah.
#'   Gunakan hasil aktual jika tersedia. Jika tidak tersedia,
#'   nilai 8000 dapat dimasukkan sebagai asumsi.
#'
#' @return Nilai kepadatan parasit dalam parasit per mikroliter darah.
#' @export
#'
#' @examples
#' kepadatan_parasit(100, 200, 8000)
#' kepadatan_parasit(100, 200, 6000)
kepadatan_parasit <- function(jumlah_parasit,
                              leukosit_dihitung,
                              leukosit_per_ul) {

  nilai <- list(
    jumlah_parasit,
    leukosit_dihitung,
    leukosit_per_ul
  )

  valid <- vapply(
    nilai,
    function(x) {
      is.numeric(x) &&
        length(x) == 1L &&
        is.finite(x)
    },
    logical(1)
  )

  if (!all(valid)) {
    stop("Setiap input harus berupa satu angka, tanpa NA atau Inf.")
  }

  if (jumlah_parasit < 0 ||
      jumlah_parasit != floor(jumlah_parasit)) {
    stop("Jumlah parasit harus bilangan bulat nol atau lebih.")
  }

  if (leukosit_dihitung <= 0 ||
      leukosit_dihitung != floor(leukosit_dihitung)) {
    stop("Leukosit yang dihitung harus bilangan bulat lebih dari nol.")
  }

  if (leukosit_per_ul <= 0) {
    stop("Jumlah leukosit per mikroliter harus lebih dari nol.")
  }

  hasil <- (jumlah_parasit / leukosit_dihitung) *
    leukosit_per_ul

  return(hasil)
}
