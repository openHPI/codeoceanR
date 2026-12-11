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
#'                DEFAULT: NULL, then the object `wd_pack`
#'                (defined in the kurs project .Rprofile)
#' @param outdir  Folder in which the output file is written.
#'                DEFAULT: NULL, then `wd_kurs`/R_exercises
#'                (`wd_kurs` is defined in the kurs project .Rprofile)
#' @param outfile Name of the file to be written in `outdir`.
#'                DEFAULT: "temphelper.R"
#' @param exclude Source file names (in `pkgdir/R/`) that are not included.
#'                DEFAULT: files for local scoring and package updating, and this function
#'
rt_temphelper <- function(
pkgdir=NULL,
outdir=NULL,
outfile="temphelper.R",
exclude=c("py_local_score.R", "unzip_exes.R", "rt_update_package.R",
          "rt_local_score.R", "rt_temphelper.R")
)
{
if(is.null(pkgdir))
  {
  pkgdir <- get0("wd_pack", envir=globalenv())
  if(is.null(pkgdir)) stop("pkgdir is NULL and `wd_pack` was not found. ",
                           "Open the kurs project (.Rprofile) or set pkgdir.")
  }
if(is.null(outdir))
  {
  wd_kurs <- get0("wd_kurs", envir=globalenv())
  if(is.null(wd_kurs)) stop("outdir is NULL and `wd_kurs` was not found. ",
                            "Open the kurs project (.Rprofile) or set outdir.")
  outdir <- file.path(wd_kurs, "R_exercises")
  }
outpath <- file.path(outdir, outfile)
fi <- dir(file.path(pkgdir, "R"), full.names=TRUE)
fi <- fi[!basename(fi) %in% exclude]
fi <- sort(fi, method="radix")
fd <- read.dcf(file.path(pkgdir, "DESCRIPTION"))
rl <- lapply(fi, readLines)
cat("# codeoceanR content", fd[,c("Version","Date")], file=outpath)
for(i in seq_along(fi))
  cat(paste0("\n\n# ", basename(fi[i]), " ----\n"), rl[[i]], sep="\n",
      file=outpath, append=TRUE)
message("wrote ",outpath)
invisible(outpath)
}
