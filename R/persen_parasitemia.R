#' Menghitung Persentase Parasitemia
#'
#' Menghitung persentase eritrosit terinfeksi pada sediaan darah tipis.
#' Eritrosit dengan lebih dari satu parasit tetap dihitung
#' sebagai satu eritrosit terinfeksi.
#'
#' @param eritrosit_terinfeksi Jumlah eritrosit yang terinfeksi.
#' @param total_eritrosit Total eritrosit yang diperiksa,
#'   termasuk eritrosit terinfeksi dan tidak terinfeksi.
#'
#' @return Persentase eritrosit terinfeksi, pada skala 0 sampai 100.
#' @export
#'
#' @examples
#' persen_parasitemia(25, 1000)
#' persen_parasitemia(0, 1000)
persen_parasitemia <- function(eritrosit_terinfeksi,
                               total_eritrosit) {

  nilai <- list(eritrosit_terinfeksi, total_eritrosit)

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

  if (eritrosit_terinfeksi < 0 ||
      eritrosit_terinfeksi != floor(eritrosit_terinfeksi)) {
    stop("Eritrosit terinfeksi harus bilangan bulat nol atau lebih.")
  }

  if (total_eritrosit <= 0 ||
      total_eritrosit != floor(total_eritrosit)) {
    stop("Total eritrosit harus bilangan bulat lebih dari nol.")
  }

  if (eritrosit_terinfeksi > total_eritrosit) {
    stop("Eritrosit terinfeksi tidak boleh melebihi total eritrosit.")
  }

  hasil <- (eritrosit_terinfeksi / total_eritrosit) * 100

  return(hasil)
}
