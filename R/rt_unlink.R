#' @title delete files, retrying if they are temporarily locked
#' @description [unlink()] fails silently on Windows if another process (e.g. Dropbox
#'              syncing a just-written file) holds a lock on a file.
#'              This repeats the deletion until the files are gone or `tries` is used up.
#'              Mainly for cleaning up in *tests.R scripts for local scoring.
#' @return `TRUE` invisibly if all files are gone, otherwise `FALSE` with a warning.
#' @author Berry Boessenkool, \email{berry-b@@gmx.de}, Dec 2026
#' @seealso [rt_test_exercise]
#' @keywords file
#' @export
#' @examples
#' f <- tempfile(fileext=".txt")
#' writeLines("a", f)
#' rt_unlink(f)
#' file.exists(f)
#'
#' @param x     Character vector of file paths. Missing files are ignored.
#'              To use a pattern, wrap it in [dir()]: `rt_unlink(dir(pattern="tmp.*txt"))`
#' @param tries Maximum number of deletion attempts. Forced to 1 if the
#'              environment variable `CODEOCEAN` is "true" (see [rt_plot1]).
#'              DEFAULT: 10
#' @param wait  Seconds to wait between attempts. DEFAULT: 0.3
#' @param recursive Passed to [unlink()], needed to delete directories. DEFAULT: FALSE
#'
rt_unlink <- function(x, tries=10, wait=0.3, recursive=FALSE)
{
x <- x[file.exists(x)]
# On CodeOcean, try only once to keep scoring fast:
if(Sys.getenv("CODEOCEAN")=="true") tries <- 1
for(i in seq_len(tries))
  {
  if(length(x)==0) return(invisible(TRUE))
  unlink(x, recursive=recursive)
  x <- x[file.exists(x)]
  if(length(x)>0 && i<tries) Sys.sleep(wait)
  }
if(length(x)==0) return(invisible(TRUE))
warning("rt_unlink could not delete after ", tries, " tries: ",
        paste(x, collapse=", "), call.=FALSE)
invisible(FALSE)
}
