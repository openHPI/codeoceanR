#' @title upload exercise to codeOcean
#' @description upload complete exercise, message CO Score results
#' @return [httr::content()] output of response to http request, invisibly.
#'         Or [httr::POST()] response, if `fullout=TRUE`.
#' @author Berry Boessenkool, \email{berry-b@@gmx.de}, Oct 2020 - Oct 2026
#' @seealso [rt_local_score] for teachers, [exercise example](https://github.com/openHPI/codeoceanR/tree/main/inst/extdata) on github
#' @keywords test
#' @importFrom httr POST content_type content status_code http_condition
#' @importFrom rjson toJSON
#' @importFrom utils browseURL str install.packages
#' @importFrom berryFunctions checkFile normalizePathCP
#' @importFrom rstudioapi isAvailable documentSave documentPath
#' @export
#'
#' @param dir Path to exercise folder with ".co" and the R/py scripts.
#'            DEFAULT: NULL (get from currently open document)
#' @param fullout Return full [httr::POST()] output, instead of
#'            [httr::content]`("parsed", "application/json")[[1]]`?
#'            Mainly for development debugging. DEFAULT: FALSE
#'
rt_score <- function(dir=NULL, fullout=FALSE)
{
# Avoid recursive posting, so we can have rt_score() in the exercise script:
if(Sys.getenv("CODEOCEAN")=="true") return("Not running rt_score in browser-CodeOcean.")
de <- rt_default_language=="de"
# check if Rstudio is running (not the case in VScode or terminal)
is_rs <- try(rstudioapi::isAvailable(), silent=TRUE)
if(inherits(is_rs,"try-error")) is_rs <- FALSE
# Get dir of current document:
if(is.null(dir) && is_rs){
rstudioapi::documentSave()
# documentPath() itself errors for untitled documents (Encoding<- on NULL)
docpath <- tryCatch(rstudioapi::documentPath(), error=function(e) NULL)
if(is.null(docpath) || length(docpath)!=1 || is.na(docpath) || !nzchar(docpath))
  stop(if(de) paste0("rt_score() kann nicht ausgef\u00fchrt werden, da das aktive Skript noch nicht gespeichert ist.\n",
                     "Speichere die Datei in den Aufgabenordner (STRG+S) und starte rt_score() erneut.")
       else paste0("rt_score() cannot run because the active script is unsaved (untitled).\n",
                   "Save it into the exercise folder (CTRL+S) and run rt_score() again."),
       call.=FALSE)
dir <- dirname(docpath)
script <- docpath
}
if(!exists("script", inherits=FALSE)) script <- NULL
if(is.null(dir)) dir <- "." # old default, for VScode
# Check directory and file
dir <- berryFunctions::normalizePathCP(dir)
berryFunctions::checkFile(dir)
cofile <- paste0(dir, "/.co")
# run rt_local_score in exercise development folder with *tests.R:
if(!file.exists(cofile) && length(dir(dir, pattern="tests\\.R$"))>0 )
  {
  tfile <- if(is.null(script)) dir(dir, pattern="tests\\.R$", full.names=TRUE)[1] else script
  return(rt_local_score(tfile))
  }
script_name <- if(is.null(script)) NULL else basename(script)
# Error early (before the unsaved-files check) if not an exercise folder:
rt_read_cofile(cofile, script=script_name, checkonly=TRUE)
# Warn if files are changed but not saved:
if(is_rs) rt_check_for_unsaved_files(dirname(dir), warnonly=TRUE)

# get CO token + url + file IDs/names:
co <- rt_read_cofile(cofile, script=script_name)
co_token <- co$token
co_url   <- co$url
co_files <- co$files
co_files$name <-  paste0(dir, "/", co_files$name)
berryFunctions::checkFile(co_files$name)

# Get all file contents:
get_escaped_file_content <- function(fn)
  {
  d <- paste(readLines(fn, warn=FALSE), collapse="\n")
  d <- rjson::toJSON(d)
  d <- gsub("^\"", "", d) # remove leading + trailing quotation marks
  d <- gsub("\"$", "", d)
  d
  }
fileattr <- sapply(1:nrow(co_files), function(i) paste0('"',i-1,'": {"file_id": ',co_files$id[i],
							',"content": "',get_escaped_file_content(co_files$name[i]),'"}'))
fileattr <- paste(fileattr, collapse=", ")

# put into http request body:
body <- paste0('{"remote_evaluation": {"validation_token": "',co_token,
							 '","files_attributes": {',fileattr,'}}}')

# Post to CodeOcean:
# rt_gives to suppress info: Initiating curl with CURL_SSL_BACKEND: openssl
r <- rt_gives_echo(try(httr::POST(url=co_url, body=body, config=httr::content_type("application/json")), silent=TRUE))$value
# catch some errors:
erm <- ifelse(inherits(r, "try-error"), r, httr::http_condition(r, "error")$message)
if(grepl("fatal SSL/TLS alert", erm))
  erm <- paste0(erm,"\nSebastian says: openssl must support TLS 1.3.
-------------
Berry says: run the following two lines in R:
  if(!requireNamespace('usethis', quietly=TRUE)) install.packages('usethis')
  usethis::edit_r_environ()
Then add the following, save the file and restart R (CTRL + SHIFT + F10, CMD + SHIFT + 0):
  CURL_SSL_BACKEND=openssl
-------------
Further info / alternative approaches:
  https://stackoverflow.com/a/64373553/1587132
  https://stackoverflow.com/a/71736921
  update git for windows for the newest openssl, set TLS 1.3 (link below) and restart PC.
  https://answers.microsoft.com/en-us/windows/forum/all/how-to-enable-tls-13-in-windows-10/f9ab4993-4758-4de3-a7f9-54a47b61cc77
")
if(grepl("Timeout was reached", erm) || grepl("Forbidden", erm)) # forbidden reported in the forum
  {
  proxyhelp <- 'httr::set_config(httr::use_proxy(url="your.proxy.ip", port="port", username="user",password="pw"))'
  if(de)
    warning("Bist du \u00fcber ein VPN online? Versuche es nochmal ohne Proxy. Alternativ hilft vielleicht Folgendes:\n",
            proxyhelp, call.=FALSE)
  else
    warning("You might be connected through a VPN. Try again without a proxy. Alternatively, the following might help:\n",
            proxyhelp, call.=FALSE)
  }
# stop for failures:
if(inherits(r, "try-error")) return(warning("httr::POST failed with: ", erm))

if(httr::status_code(r) >= 300)
  {
	w <- httr::http_condition(r, "warning")$message
	w <- paste0(w, "\ncontent message: ", httr::content(r)$message)
	if(httr::status_code(r) == 503)
    if(de)
      w <- paste0(w, "\nVersuche, eine andere Aufgabe zu scoren, dann diese nochmal.")
    else
      w <- paste0(w, "\nTry scoring a different exercise, then score this one again.")
	warning(w, call.=FALSE)
  return(invisible(r))
  }

# Output:
out <- httr::content(r, "parsed", "application/json")[[1]]
# Header with filename, capitalized after number prefix (e.g. p21_strings -> p21_Strings)
fn <- sub("_tests?\\.(py|R)$", "", out$filename)
fn <- sub("^(p?[0-9]+_)?(.)", "\\1\\U\\2", fn, perl=TRUE)
header <- paste0("---------------\nSCORING RESULTS for ", fn, "\n---------------\n")
# print messages + score from codeOcean:
show_result <- function(mout)
  {
  message(header, mout)
  invisible(if(fullout) r else out)
  }
# Python output:
if(grepl("test01", out$stderr)){
errmsg <- unlist(out$error_messages)
# Tracebacks of tests that raised errors (e.g. SyntaxError), not mere assertion FAILs:
blocks <- strsplit(out$stderr, "\r?\n=+\r?\n")[[1]]
blocks <- blocks[grepl("^ERROR: ", blocks)]
# Replace the message of erroring tests, the traceback is appended below:
err_ids <- sub("^ERROR: (test[0-9]+).*$", "\\1", sapply(strsplit(blocks, "\n"), `[`, 1))
for(id in err_ids)
  errmsg[startsWith(errmsg, paste0(id, ":"))] <- paste0(id,
    ": --- Test script failed, Sorry! Please report Traceback + Error below to Berry so it can be fixed. ---")
mout <- paste(errmsg, collapse="\n")
blocks <- sub("^ERROR: ([^\r\n]*)\r?\n-+\r?\n", "\\1\n", blocks)
blocks <- sub("\r?\n-{10,}\r?\n.*$", "", blocks) # drop trailing "Ran n tests" summary (last block)
if(length(blocks)>0) mout <- paste0(mout, if(nzchar(mout)) "\n", "\n--- PLEASE REPORT THIS TO BERRY! ---\n",
                                    paste(trimws(blocks), collapse="\n\n"))
mout <- paste0(mout, if(nzchar(mout)) "\n", "Passed tests: ", out$passed, " out of ", out$count,", Score: ", round(out$score*100), "%")
if(out$status=="timeout")            mout <- paste0(mout, "\nTesting your code took too long (",round(out$container_execution_time,1)," sec).")
if(out$status=="container_depleted") mout <- paste0(mout, "\nCodeOcean has an issue (container_depleted), please report to Berry.")
if(out$status=="out_of_memory")      mout <- paste0(mout, "\nYour code uses too much memory.")
return(show_result(mout))
} # End Python
# R output (rest untill end of function):
mout <- out$stdout # message output
mout <- sub("Rscript.*tests.R\n", "", mout)
mout <- gsub("AssertionError: ", "-", mout, fixed=TRUE)
mout <- gsub("\r\n", "\n", mout) # without this, a trailing \r remains from the original \r\n
mout <- sub("\n$", "", mout)     # since my R 4.2.0 / httr 1.4.2 setup (Apr 2022)
mout <- gsub("\n\\s*\n\\s*", "\n", mout) # see note at end of rt_test_exercise
if(de)
	mout <- sub("(\\d{1,}) examples, (\\d{1,}) passed","\\1 Aufgaben, \\2 gel\u00F6st", mout)
else
  mout <- sub("(\\d{1,}) examples, (\\d{1,}) passed","\\1 tasks, \\2 passed", mout)
mout <- paste0(mout, ", Score: ", round(out$score*100), "%")
if(out$status=="timeout")
  mout <- paste0(if(de) "Das Testen deines Codes hat zulange gedauert (" else
  "Testing your code took too long (", round(out$container_execution_time,1), " sec).\n", mout)
if(out$status=="container_depleted")
  mout <- paste0(mout, "\nCodeOcean has an issue (container_depleted), please report to Berry.")
if(out$status=="failed")
	{
	out2 <- out
	out2$stdout <- NULL
	out2$error_messages <- NULL
	utils::str(out2)
	mout <- paste0(if(de) "Beim Testen deines Codes trat ein Problem auf:\n" else "A problem occurred while testing:\n",
	  out$stderr, if(de) "Bitte informiere Berry.\nFEHLER\n" else "Please report this to Berry.\nERROR\n", mout)
  }
if(out$status=="out_of_memory")
	{                              # happens e.g. with table(airquality)
	mout <- paste0(if(de) "Dein Code verbraucht zuviel Arbeitsspeicher.\n" else "Your code uses too much memory.\n",
								 out$status, ", ", out$stderr, "\n", mout)
  }
if(trimws(out$stderr)!="")
	{
	mout <- paste0(if(de)"Beim Testen deines Codes trat eine Warnung / Ausgabe auf:\n" else "A warning / output occurred while testing:\n",
		out$stderr, mout)
  }
return(show_result(mout))
}
