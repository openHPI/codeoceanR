#' @title Deprecated: get full file locally
#' @description This function is deprecated and now always stops with an error message.
#' Exercise data files now come in full size with the tasks, so replacing a small
#' CodeOcean sample with a large local version is no longer needed.
#' Remove the call from the script.
#' @return Nothing, always throws an error.
#' @author Berry Boessenkool, \email{berry-b@@gmx.de}, Feb 2022, deprecated Dec 2026
#' @keywords internal
#' @export
#' @param \dots Ignored
#'
rt_full_file <- function(...)
{
msg <- "This function is deprecated, remove the call from the script."
if(rt_env()$lang=="de")
  msg <- paste0(msg, "\nF\u00FCr volle Datens\u00E4tze nutze den aktuellen ",
                "Fundamentals of Programming Kurs unter https://brry.github.io/course/")
stop(msg, call.=FALSE)
}
