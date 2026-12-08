get_rstudio_file_path <- function() {
  tryCatch({
    if(interactive() && rstudioapi::isAvailable()) {
      return(rstudioapi::getSourceEditorContext()$path)
    } else {
      return(NULL)
    }
  }, error=function(err) {
    return(NULL)
  })
}

infer_input_path <- function() {
  if(interactive()) {
    return(rstudioapi::getSourceEditorContext()$path)
  } else {
    return(knitr::current_input(TRUE))
  }
}

get_interactive_context <- function() {
  histfile <- tempfile()
  utils::savehistory(histfile)

  return(list(input_path=histfile,
              chunk_code=NULL,
              metadata=list(context="interactive")))
}

#' TRUE when running inside a Jupyter kernel (IRkernel).
#'
#' @return TRUE if the code is running in a Jupyter kernel, FALSE otherwise
is_jupyter <- function() {
  "IRkernel" %in% loadedNamespaces()
}

#' Path of the script being run, or NULL if it cannot be determined.
#'
#' Looks for a file being \code{source()}d first (the innermost one), then for
#' the script given to \code{Rscript} or \code{R -f} on the command line.
#'
#' @param args command-line arguments of the R process
#'
#' @return path to the script as it was given, or NULL
#' @noRd
current_script_path <- function(args=commandArgs(trailingOnly=FALSE)) {
  # source() keeps the path of the file it is evaluating in `ofile`
  for(frame in rev(sys.frames())) {
    ofile <- get0("ofile", envir=frame, inherits=FALSE)
    if(is.character(ofile) && length(ofile) == 1) {
      return(ofile)
    }
  }

  # Rscript script.R is run as R --file=script.R, with spaces written as ~+~
  file_arg <- grep("^--file=", args, value=TRUE)
  if(length(file_arg) > 0) {
    return(gsub("~+~", " ", sub("^--file=", "", file_arg[1]), fixed=TRUE))
  }

  # R -f script.R
  flag <- which(args == "-f")
  if(length(flag) > 0 && flag[1] < length(args)) {
    return(args[flag[1] + 1])
  }

  return(NULL)
}

#' Gets the execution context: input path, chunk code, and other metadata.
#'
#' @returns named list with the execution context.
#' @export
#'
#' @examples
#' get_execution_context()
get_execution_context <- function() {
  if(!is.null(knitr::current_input())) {
    # Running in knitr
    options <- knitr::opts_current$get()
    return(list(input_path=knitr::current_input(),
                chunk_code=paste0(options$code, collapse="\n"),
                metadata=list(context='knitr',
                              knitr_options=options)))
  } else if(is_jupyter()) {
    # Running in a Jupyter kernel (IRkernel). The kernel has no source file
    # and the cell code is not exposed to R; the GoFigr canvas identifies
    # the cell through options(gofigR.metadata), see build_metadata().
    return(list(input_path=NULL,
                chunk_code=NULL,
                metadata=list(context='jupyter')))
  } else if(!interactive()) {
    # Running in a script
    return(list(input_path=current_script_path(),
                chunk_code=NULL,
                metadata=list(context='script')))
  } else if(interactive() && rstudioapi::isAvailable()) {
    # Running interactively in RStudio
    list(input_path=rstudioapi::getSourceEditorContext()$path,
         input_contents=paste0(rstudioapi::getSourceEditorContext()$contents, collapse="\n"),
         chunk_code=NULL,
         metadata=list(context='RStudio'))
  } else if(interactive() && !rstudioapi::isAvailable()) {
    # Running interactive outside of RStudio
    return(get_interactive_context())
  } else {
    warning("GoFigr could not detect the execution context. Please contact support@gofigr.io.")
    return(list())
  }
}
