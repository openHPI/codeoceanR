#' @title Combine all codeoceanR code into one file
#' @description Concatenate the R source files of a local codeoceanR checkout
#'         into a single script (e.g. `temphelper.R`) that can be uploaded to
#'         CodeOcean exercises. Files not needed there are skipped.
#' @return Invisible: path to the output file
#' @author Berry Boessenkool, \email{berry-b@@gmx.de}, Dec 2026
#' @seealso [rt_update_package()]
#' @keywords file
#' @export
#' @examples
#' # rt_temphelper()
#'
#' @param pkgdir  Path to the local codeoceanR package source folder.
#'                DEFAULT: "../../Rpack/codeoceanR" (relative to the kurs folder)
#' @param outfile Path of the file to be written.
#'                DEFAULT: "R_exercises/temphelper.R"
#' @param exclude Source file names (in `pkgdir/R/`) that are not included.
#'                DEFAULT: files for local scoring and package updating, and this function
#'
rt_temphelper <- function(
pkgdir="../../Rpack/codeoceanR",
outfile="R_exercises/temphelper.R",
exclude=c("py_local_score.R", "unzip_exes.R", "rt_update_package.R",
          "rt_local_score.R", "rt_temphelper.R")
)
{
fi <- dir(file.path(pkgdir, "R"), full.names=TRUE)
fi <- fi[!basename(fi) %in% exclude]
fi <- sort(fi, method="radix")
fd <- read.dcf(file.path(pkgdir, "DESCRIPTION"))
rl <- lapply(fi, readLines)
cat("# codeoceanR content", fd[,c("Version","Date")], file=outfile)
for(i in seq_along(fi))
  cat(paste0("\n\n# ", basename(fi[i]), " ----\n"), rl[[i]], sep="\n",
      file=outfile, append=TRUE)
invisible(outfile)
}
